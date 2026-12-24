//! The log: every value and link event a branch can see, current and
//! superseded alike, filtered by entity, author, key (or link type), kind and
//! time: everything that was done, and when (the newest event per entity and
//! key is the one that set each value now). Read with `after`, it is
//! the change feed: the branch's own events after a sequence ID, oldest first.

use std::collections::HashSet;

use crate::error::Result;
use crate::history::{entries, Entry, LinkQuery, ValueQuery};
use crate::store::{branch_row, Store};
use crate::types::{BranchId, EventRef, Seq, Timestamp, Value};

/// What a log read keeps. Each filter left out keeps everything.
#[derive(Clone, Debug, Default)]
pub struct LogFilter {
    /// Only events on these entities: for links, either end.
    pub entities: Option<Vec<String>>,
    /// Only events by these authors.
    pub authors: Option<Vec<String>>,
    /// Only these value keys, or these link types.
    pub keys: Option<Vec<String>>,
    /// Only events at or after this time.
    pub since: Option<Timestamp>,
    /// Only events before this time.
    pub until: Option<Timestamp>,
    /// At most this many: the newest kept, or with `after` the oldest.
    pub limit: Option<usize>,
    /// Only value events, or only link events; both when left out.
    pub kind: Option<LogKind>,
    /// Only clears (a value set to null) and link removals.
    pub removed: bool,
    /// Only the branch's own events after this sequence ID, oldest first: the
    /// change feed. Events the branch sees through its parents are left out.
    pub after: Option<Seq>,
}

/// Which events a log read keeps.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LogKind {
    Values,
    Links,
}

/// One value event: `value` is null for a clear.
#[derive(Clone, Debug, PartialEq)]
pub struct ValueChange {
    pub entity: String,
    pub key: String,
    pub value: Value,
    pub event: EventRef,
}

/// One link event: `sort` is `None` for a removal.
#[derive(Clone, Debug, PartialEq)]
pub struct LinkChange {
    pub source: String,
    pub destination: String,
    pub link_type: String,
    pub sort: Option<f64>,
    pub event: EventRef,
}

/// One event in the log.
#[derive(Clone, Debug, PartialEq)]
pub enum Change {
    Value(ValueChange),
    Link(LinkChange),
}

impl Change {
    pub fn event(&self) -> &EventRef {
        match self {
            Change::Value(c) => &c.event,
            Change::Link(c) => &c.event,
        }
    }
}

/// A log read: the events, and the sequence ID to read `after` next time.
/// Without `after`, `head` is the branch's head. With it, it is the last
/// event's when `limit` cut the answer short (so nothing is skipped), else the
/// head. `reset` says the cursor is past the head: it came from another store
/// (or the store was replaced), so what a client holds must be read again.
#[derive(Clone, Debug, PartialEq)]
pub struct Log {
    pub events: Vec<Change>,
    pub head: Seq,
    pub reset: bool,
}

/// An event as read, before its entities are named.
enum Raw {
    Value(i64, String, Value, EventRef),
    Link(i64, i64, String, Option<f64>, EventRef),
}

impl Store {
    /// Every event the branch sees that `filter` keeps: the newest first (by
    /// time, then by layer and seq), or with `after` the branch's own events
    /// after it, oldest first.
    pub fn log(&self, branch: BranchId, filter: &LogFilter) -> Result<Log> {
        let row = branch_row(&self.conn, branch)?;
        let head = row.head;
        if filter.after.is_some_and(|a| a > head) {
            return Ok(Log { events: Vec::new(), head, reset: true });
        }
        let eids = match &filter.entities {
            Some(ids) => {
                let refs: Vec<&str> = ids.iter().map(String::as_str).collect();
                let eids: Vec<i64> = self.lookup(&refs)?.into_keys().collect();
                if eids.is_empty() {
                    return Ok(Log { events: Vec::new(), head, reset: false });
                }
                Some(eids)
            }
            None => None,
        };
        // The change feed reads only the branch's own events after the cursor.
        let es: Vec<Entry> = entries(&self.branch_view(branch)?)
            .into_iter()
            .filter(|e| filter.after.is_none() || e.bid == row.bid)
            .map(|e| Entry { lo: filter.after.map_or(e.lo, |a| e.lo.max(a + 1)), ..e })
            .filter(|e| e.lo <= e.hi)
            .collect();
        let in_time = |ts: Timestamp| filter.since.is_none_or(|s| ts >= s) && filter.until.is_none_or(|u| ts < u);
        let mut raw: Vec<(usize, Raw)> = Vec::new();
        if filter.kind != Some(LogKind::Links) {
            let q = ValueQuery { entities: eids.clone(), keys: filter.keys.clone(), authors: filter.authors.clone(), ..Default::default() };
            for e in self.value_events(&es, &q, None)? {
                if !in_time(e.order.ts) || (filter.removed && e.value != Value::Null) {
                    continue;
                }
                let event = EventRef { branch: e.order.branch, seq: e.order.seq, timestamp: e.order.ts, author: e.author };
                raw.push((e.order.layer, Raw::Value(e.eid, e.key, e.value, event)));
            }
        }
        if filter.kind != Some(LogKind::Values) {
            // Either end: sources, then destinations; an event found twice is kept once.
            let ends = match &eids {
                Some(v) => vec![
                    LinkQuery { sources: Some(v.clone()), ..Default::default() },
                    LinkQuery { destinations: Some(v.clone()), ..Default::default() },
                ],
                None => vec![LinkQuery::default()],
            };
            let mut seen = HashSet::new();
            for mut q in ends {
                q.link_types = filter.keys.clone();
                q.authors = filter.authors.clone();
                for e in self.link_events(&es, &q, None)? {
                    if !in_time(e.order.ts) || (filter.removed && e.sort.is_some()) || !seen.insert((e.entry, e.order.seq)) {
                        continue;
                    }
                    let event = EventRef { branch: e.order.branch, seq: e.order.seq, timestamp: e.order.ts, author: e.author };
                    raw.push((e.order.layer, Raw::Link(e.source, e.destination, e.link_type, e.sort, event)));
                }
            }
        }
        // Ordered, and cut, before naming the entities: only what is kept is looked up.
        let key = |r: &Raw| match r {
            Raw::Value(.., e) | Raw::Link(.., e) => (e.timestamp, e.seq),
        };
        let cut = filter.limit.is_some_and(|n| raw.len() > n);
        let kept = match filter.after {
            Some(_) => {
                raw.sort_by_key(|(_, r)| key(r).1);
                let mut out: Vec<Raw> = raw.into_iter().map(|(_, r)| r).collect();
                if let Some(n) = filter.limit {
                    out.truncate(n);
                }
                out
            }
            None => newest(raw, filter.limit, key),
        };
        let names = self.names(kept.iter().flat_map(|r| match r {
            Raw::Value(e, ..) => vec![*e],
            Raw::Link(s, d, ..) => vec![*s, *d],
        }))?;
        let events: Vec<Change> = kept
            .into_iter()
            .map(|r| match r {
                Raw::Value(eid, key, value, event) => Change::Value(ValueChange { entity: names[&eid].clone(), key, value, event }),
                Raw::Link(s, d, link_type, sort, event) => Change::Link(LinkChange {
                    source: names[&s].clone(),
                    destination: names[&d].clone(),
                    link_type,
                    sort,
                    event,
                }),
            })
            .collect();
        let head = match (filter.after, cut, events.last()) {
            (Some(_), true, Some(last)) => last.event().seq,
            _ => head,
        };
        Ok(Log { events, head, reset: false })
    }
}

/// Newest first: by time, then the higher layer, then the higher seq; cut to `limit`.
fn newest<T>(mut rows: Vec<(usize, T)>, limit: Option<usize>, key: impl Fn(&T) -> (Timestamp, i64)) -> Vec<T> {
    rows.sort_by(|(la, a), (lb, b)| {
        let (ta, sa) = key(a);
        let (tb, sb) = key(b);
        (tb, lb, sb).cmp(&(ta, la, sa))
    });
    let mut out: Vec<T> = rows.into_iter().map(|(_, t)| t).collect();
    if let Some(n) = limit {
        out.truncate(n);
    }
    out
}
