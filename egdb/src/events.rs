//! The two entry points to the stored events: value events and link events.
//! Every read goes through them; writes, undo and branch bookkeeping are the
//! only other code that touches the tables.
//!
//! A read covers a list of ranges, each one branch and one inclusive range of
//! its sequence IDs, at a layer of the roll-up (later wins). A branch may
//! appear more than once, because a view built by forks and merges can read
//! several separate ranges of one branch.

use std::collections::HashMap;

use rusqlite::types::Value as SqlValue;

use crate::codec::{decode_value, encode_value};
use crate::error::{Error, Result};
use crate::store::{branch_row, lookup_entity, Store};
use crate::types::{BranchId, EventRef, Seq, Timestamp, Value};
use crate::view::{Order, View, OPEN};

/// One range of one branch in a read. `None` bounds are open.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Range {
    pub branch: BranchId,
    pub min: Option<Seq>,
    pub max: Option<Seq>,
}

/// What a read covers: a branch as it is now, or as it was at a time; or an
/// explicit list of ranges.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Scope {
    Branch { branch: BranchId, at: Option<Timestamp> },
    Ranges(Vec<Range>),
}

impl Scope {
    pub fn branch(branch: BranchId) -> Self {
        Scope::Branch { branch, at: None }
    }
}

/// Which value events to read. A filter left out keeps everything. With
/// `latest`, each range gives only the newest event per `(entity, key)` in it.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct ValueFilter {
    pub entities: Option<Vec<String>>,
    pub keys: Option<Vec<String>>,
    pub values: Option<Vec<Value>>,
    pub authors: Option<Vec<String>>,
    pub latest: bool,
}

/// Which link events to read, as [`ValueFilter`]. With `latest`, each range
/// gives only the newest event per link in it.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct LinkFilter {
    pub sources: Option<Vec<String>>,
    pub destinations: Option<Vec<String>>,
    pub link_types: Option<Vec<String>>,
    pub authors: Option<Vec<String>>,
    pub latest: bool,
}

/// The order of a read. `Seq`: by range, then sequence ID (`SeqDesc` is the
/// reverse). `Entity`: by entity (the order the store first saw them; for
/// links, the source), then range and sequence ID, a page holding whole
/// entities.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Default)]
pub enum EventOrder {
    #[default]
    Seq,
    SeqDesc,
    Entity,
}

/// Where a page ends: pass it back as `after` for the next one.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Cursor {
    Seq { range: usize, seq: Seq },
    Entity(String),
}

#[derive(Clone, Debug, PartialEq)]
pub struct Page<T> {
    pub events: Vec<T>,
    pub next: Option<Cursor>,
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

// --- Internal form: interned keys --------------------------------------------

#[derive(Clone, Debug)]
pub(crate) struct Entry {
    pub layer: usize,
    pub bid: i64,
    pub id: BranchId,
    pub lo: Seq,
    pub hi: Seq,
    /// Only events at or before this time: `latest` is then ignored.
    pub until: Option<Timestamp>,
}

pub(crate) fn entries(view: &View, until: Option<Timestamp>) -> Vec<Entry> {
    view.sources
        .iter()
        .flat_map(|s| {
            s.intervals.iter().map(move |&(lo, hi)| Entry { layer: s.layer, bid: s.bid, id: s.id, lo, hi, until })
        })
        .collect()
}

#[derive(Clone, Debug, Default)]
pub(crate) struct ValueQuery {
    pub entities: Option<Vec<i64>>,
    pub keys: Option<Vec<String>>,
    pub values: Option<Vec<SqlValue>>,
    pub authors: Option<Vec<String>>,
    pub latest: bool,
}

#[derive(Clone, Debug, Default)]
pub(crate) struct LinkQuery {
    pub sources: Option<Vec<i64>>,
    pub destinations: Option<Vec<i64>>,
    pub link_types: Option<Vec<String>>,
    pub authors: Option<Vec<String>>,
    pub latest: bool,
}

#[derive(Clone, Debug)]
pub(crate) struct ValueEvent {
    pub entry: usize,
    pub eid: i64,
    pub key: String,
    pub value: Value,
    pub order: Order,
    pub author: String,
}

#[derive(Clone, Debug)]
pub(crate) struct LinkEvent {
    pub entry: usize,
    pub source: i64,
    pub destination: i64,
    pub source_id: String,
    pub destination_id: String,
    pub link_type: String,
    pub sort: Option<f64>,
    pub order: Order,
    pub author: String,
}

/// Where an internal page starts.
#[derive(Clone, Copy, Debug)]
pub(crate) enum After {
    Start,
    Seq(usize, Seq),
    Entity(i64),
}

#[derive(Default)]
pub(crate) struct Sql {
    pub params: Vec<SqlValue>,
}

impl Sql {
    fn bind(&mut self, v: SqlValue) -> String {
        self.params.push(v);
        format!("?{}", self.params.len())
    }

    fn list<T: Clone + Into<serde_json::Value>>(&mut self, col: &str, items: &[T]) -> String {
        let json = serde_json::Value::from(items.to_vec()).to_string();
        format!("{col} IN (SELECT value FROM json_each({}))", self.bind(SqlValue::Text(json)))
    }
}

/// How one part (one table of one entry) is read.
#[derive(Clone, Copy)]
pub(crate) struct Part {
    pub current: bool,
    pub order: EventOrder,
    pub after: After,
    pub limit: Option<usize>,
}

/// Reads one part of one entry: one row list per index range it walks.
type PartReader<'a, T> = dyn Fn(&Entry, usize, Part) -> Result<Vec<Vec<T>>> + 'a;

fn latest(e: &Entry, latest: bool) -> bool {
    latest && e.until.is_none()
}

/// Which tables of an entry a read needs: the newest events of a head are all
/// in the current table.
fn tables(e: &Entry, q_latest: bool) -> &'static [bool] {
    if latest(e, q_latest) && e.hi == OPEN {
        &[true]
    } else {
        &[true, false]
    }
}

/// The SQL of one part. `t` is the event table's alias; `col` is the entity
/// column that entity order follows.
#[allow(clippy::too_many_arguments)]
fn part_sql(
    e: &Entry,
    p: Part,
    q_latest: bool,
    from: &str,
    t: &str,
    select: &str,
    col: &str,
    filter: &mut dyn FnMut(&mut Sql) -> String,
) -> (String, Sql) {
    let mut sql = Sql::default();
    let mut w = format!("{t}.bid = {}", sql.bind(SqlValue::Integer(e.bid)));
    // `+seq` keeps a current-table read on its target index, not `(bid, seq)`.
    let seq = if p.current { format!("+{t}.seq") } else { format!("{t}.seq") };
    let lo = sql.bind(SqlValue::Integer(e.lo));
    let hi = sql.bind(SqlValue::Integer(e.hi));
    w += &format!(" AND {seq} BETWEEN {lo} AND {hi}");
    if !p.current && latest(e, q_latest) {
        w += &format!(" AND {t}.superseded_by > {hi}");
    }
    if let Some(until) = e.until {
        w += &format!(" AND {t}.ts <= {}", sql.bind(SqlValue::Integer(until)));
    }
    w += &filter(&mut sql);
    match p.after {
        After::Start => {}
        After::Seq(_, s) => {
            let op = if p.order == EventOrder::SeqDesc { "<" } else { ">" };
            w += &format!(" AND {t}.seq {op} {}", sql.bind(SqlValue::Integer(s)));
        }
        After::Entity(eid) => w += &format!(" AND {col} > {}", sql.bind(SqlValue::Integer(eid))),
    }
    let order = match (p.limit, p.order) {
        (None, _) => String::new(),
        (Some(_), EventOrder::Seq) => format!(" ORDER BY {t}.seq"),
        (Some(_), EventOrder::SeqDesc) => format!(" ORDER BY {t}.seq DESC"),
        (Some(_), EventOrder::Entity) => format!(" ORDER BY {col}"),
    };
    let limit = p.limit.map_or(String::new(), |n| format!(" LIMIT {n}"));
    (format!("SELECT {select} FROM {from} WHERE {w}{order}{limit}"), sql)
}

const VALUE_SELECT: &str = "v.eid, v.key, v.seq, v.ts, v.author, v.vtype, v.value";
const LINK_SELECT: &str =
    "l.source, l.destination, s.ext_id, d.ext_id, l.link_type, l.seq, l.ts, l.author, l.sort";

/// One value part, for one exact value (or none). An exact match on one key
/// reads the value index, which also holds its rows by entity.
pub(crate) fn value_sql(e: &Entry, q: &ValueQuery, value: Option<&SqlValue>, p: Part) -> (String, Sql) {
    let one_key = matches!(q.keys.as_deref(), Some([_]));
    let table = match (p.current, q.entities.is_some(), one_key && value.is_some(), p.order) {
        (true, true, _, _) => "value_current v",
        (false, true, _, _) => "value_history v INDEXED BY value_history_target",
        (true, false, true, _) => "value_current v INDEXED BY value_current_value",
        (false, false, true, _) => "value_history v INDEXED BY value_history_value",
        (true, false, false, EventOrder::Entity) => "value_current v NOT INDEXED",
        (false, false, false, EventOrder::Entity) => "value_history v INDEXED BY value_history_target",
        (true, false, false, _) if q.keys.is_some() => "value_current v INDEXED BY value_current_value",
        (false, false, false, _) if q.keys.is_some() => "value_history v INDEXED BY value_history_value",
        (true, ..) => "value_current v",
        (false, ..) => "value_history v",
    };
    part_sql(e, p, q.latest, table, "v", VALUE_SELECT, "v.eid", &mut |sql| {
        let mut w = String::new();
        if let Some(v) = &q.entities {
            w += &format!(" AND {}", sql.list("v.eid", v));
        }
        match q.keys.as_deref() {
            Some([k]) => w += &format!(" AND v.key = {}", sql.bind(SqlValue::Text(k.clone()))),
            Some(v) => w += &format!(" AND {}", sql.list("v.key", v)),
            None => {}
        }
        match (value, &q.values) {
            (Some(v), _) => w += &format!(" AND v.value = {}", sql.bind(v.clone())),
            (None, Some(vs)) => {
                let binds: Vec<String> = vs.iter().map(|v| sql.bind(v.clone())).collect();
                w += &format!(" AND v.value IN ({})", binds.join(", "));
            }
            (None, None) => {}
        }
        if let Some(v) = &q.authors {
            w += &format!(" AND {}", sql.list("v.author", v));
        }
        w
    })
}

/// One link part. Entity order follows the source.
pub(crate) fn link_sql(e: &Entry, q: &LinkQuery, p: Part) -> (String, Sql) {
    let table = match (p.current, q.sources.is_none() && q.destinations.is_some(), p.order) {
        (true, true, _) => "link_current l INDEXED BY link_current_in",
        (false, true, _) => "link_history l INDEXED BY link_history_in",
        (true, false, EventOrder::Entity) => "link_current l NOT INDEXED",
        (false, false, _) if q.sources.is_some() || p.order == EventOrder::Entity => {
            "link_history l INDEXED BY link_history_target"
        }
        (true, false, _) => "link_current l",
        (false, false, _) => "link_history l",
    };
    let from = format!("{table} JOIN entities s ON s.eid = l.source JOIN entities d ON d.eid = l.destination");
    part_sql(e, p, q.latest, &from, "l", LINK_SELECT, "l.source", &mut |sql| {
        let mut w = String::new();
        if let Some(v) = &q.sources {
            w += &format!(" AND {}", sql.list("l.source", v));
        }
        if let Some(v) = &q.destinations {
            w += &format!(" AND {}", sql.list("l.destination", v));
        }
        if let Some(v) = &q.link_types {
            w += &format!(" AND {}", sql.list("l.link_type", v));
        }
        if let Some(v) = &q.authors {
            w += &format!(" AND {}", sql.list("l.author", v));
        }
        w
    })
}

fn value_row(i: usize, e: &Entry, r: &rusqlite::Row) -> Result<ValueEvent> {
    Ok(ValueEvent {
        entry: i,
        eid: r.get(0)?,
        key: r.get(1)?,
        value: decode_value(r.get(5)?, r.get_ref(6)?)?,
        order: Order { layer: e.layer, seq: r.get(2)?, branch: e.id, ts: r.get(3)? },
        author: r.get(4)?,
    })
}

fn link_row(i: usize, e: &Entry, r: &rusqlite::Row) -> Result<LinkEvent> {
    Ok(LinkEvent {
        entry: i,
        source: r.get(0)?,
        destination: r.get(1)?,
        source_id: r.get(2)?,
        destination_id: r.get(3)?,
        link_type: r.get(4)?,
        sort: r.get(8)?,
        order: Order { layer: e.layer, seq: r.get(5)?, branch: e.id, ts: r.get(6)? },
        author: r.get(7)?,
    })
}

trait Event {
    fn entry(&self) -> usize;
    fn seq(&self) -> Seq;
    fn eid(&self) -> i64;
}

impl Event for ValueEvent {
    fn entry(&self) -> usize {
        self.entry
    }
    fn seq(&self) -> Seq {
        self.order.seq
    }
    fn eid(&self) -> i64 {
        self.eid
    }
}

impl Event for LinkEvent {
    fn entry(&self) -> usize {
        self.entry
    }
    fn seq(&self) -> Seq {
        self.order.seq
    }
    fn eid(&self) -> i64 {
        self.source
    }
}

impl Store {
    /// The value events of `es` that `q` keeps, in `order` after `after`, at
    /// most `limit` (whole entities in entity order); with the next start.
    /// Without a limit, every event, unordered.
    pub(crate) fn value_events(
        &self,
        es: &[Entry],
        q: &ValueQuery,
        order: EventOrder,
        after: After,
        limit: Option<usize>,
    ) -> Result<(Vec<ValueEvent>, Option<After>)> {
        if [q.entities.as_ref().map(Vec::len), q.keys.as_ref().map(Vec::len), q.values.as_ref().map(Vec::len)].contains(&Some(0)) {
            return Ok((Vec::new(), None));
        }
        let values: Vec<Option<&SqlValue>> = match (&q.values, q.keys.as_deref()) {
            (Some(vs), Some([_])) => vs.iter().map(Some).collect(),
            _ => vec![None],
        };
        self.paged(es, q.latest, order, after, limit, &|e, i, p| {
            let mut parts = Vec::new();
            for v in &values {
                let (text, sql) = value_sql(e, q, *v, p);
                parts.push(self.rows(&text, &sql, |r| value_row(i, e, r))?);
            }
            Ok(parts)
        })
    }

    /// The link events of `es` that `q` keeps, as [`Store::value_events`].
    pub(crate) fn link_events(
        &self,
        es: &[Entry],
        q: &LinkQuery,
        order: EventOrder,
        after: After,
        limit: Option<usize>,
    ) -> Result<(Vec<LinkEvent>, Option<After>)> {
        let empty = |v: &Option<Vec<i64>>| v.as_ref().is_some_and(Vec::is_empty);
        if empty(&q.sources) || empty(&q.destinations) || q.link_types.as_ref().is_some_and(Vec::is_empty) {
            return Ok((Vec::new(), None));
        }
        self.paged(es, q.latest, order, after, limit, &|e, i, p| {
            let (text, sql) = link_sql(e, q, p);
            Ok(vec![self.rows(&text, &sql, |r| link_row(i, e, r))?])
        })
    }

    fn paged<T: Event>(
        &self,
        es: &[Entry],
        q_latest: bool,
        order: EventOrder,
        after: After,
        limit: Option<usize>,
        read: &PartReader<T>,
    ) -> Result<(Vec<T>, Option<After>)> {
        let Some(limit) = limit else {
            let mut out = Vec::new();
            for (i, e) in es.iter().enumerate() {
                for &current in tables(e, q_latest) {
                    out.extend(read(e, i, Part { current, order, after: After::Start, limit: None })?.into_iter().flatten());
                }
            }
            return Ok((out, None));
        };
        if order == EventOrder::Entity {
            let after = match after {
                After::Entity(e) => After::Entity(e),
                _ => After::Start,
            };
            return entity_page(limit, |n| {
                let mut parts = Vec::new();
                for (i, e) in es.iter().enumerate() {
                    for &current in tables(e, q_latest) {
                        parts.extend(read(e, i, Part { current, order, after, limit: Some(n) })?);
                    }
                }
                Ok(parts)
            });
        }
        let mut idx: Vec<usize> = (0..es.len()).collect();
        if order == EventOrder::SeqDesc {
            idx.reverse();
        }
        let (start, from) = match after {
            After::Seq(i, s) => (i, Some(s)),
            _ => (idx.first().copied().unwrap_or(0), None),
        };
        let mut out: Vec<T> = Vec::new();
        for i in idx.into_iter().skip_while(|&i| i != start) {
            let after = match from {
                Some(s) if i == start => After::Seq(i, s),
                _ => After::Start,
            };
            let left = limit - out.len();
            let mut got = Vec::new();
            for &current in tables(&es[i], q_latest) {
                got.extend(read(&es[i], i, Part { current, order, after, limit: Some(left) })?.into_iter().flatten());
            }
            got.sort_by_key(|e| e.seq());
            if order == EventOrder::SeqDesc {
                got.reverse();
            }
            got.truncate(left);
            out.extend(got);
            if let Some(last) = out.last().filter(|_| out.len() == limit) {
                let next = After::Seq(last.entry(), last.seq());
                return Ok((out, Some(next)));
            }
        }
        Ok((out, None))
    }

    fn rows<T>(&self, text: &str, sql: &Sql, map: impl Fn(&rusqlite::Row) -> Result<T>) -> Result<Vec<T>> {
        let mut stmt = self.conn.prepare_cached(text)?;
        let mut rows = stmt.query(rusqlite::params_from_iter(sql.params.iter()))?;
        let mut out = Vec::new();
        while let Some(r) = rows.next()? {
            out.push(map(r)?);
        }
        Ok(out)
    }

    // --- Public form ----------------------------------------------------------

    /// The entries of a scope.
    pub(crate) fn scope_entries(&self, scope: &Scope) -> Result<Vec<Entry>> {
        match scope {
            Scope::Branch { branch, at } => Ok(entries(&self.view(branch_row(&self.conn, *branch)?.bid)?, *at)),
            Scope::Ranges(ranges) => {
                if ranges.is_empty() {
                    return Err(Error::Invalid("at least one range is needed".into()));
                }
                ranges
                    .iter()
                    .enumerate()
                    .map(|(layer, r)| {
                        let row = branch_row(&self.conn, r.branch)?;
                        Ok(Entry {
                            layer,
                            bid: row.bid,
                            id: r.branch,
                            lo: r.min.unwrap_or(1).max(1),
                            hi: r.max.unwrap_or(OPEN),
                            until: None,
                        })
                    })
                    .collect()
            }
        }
    }

    pub(crate) fn after(&self, after: Option<&Cursor>) -> Result<After> {
        Ok(match after {
            None => After::Start,
            Some(Cursor::Seq { range, seq }) => After::Seq(*range, *seq),
            Some(Cursor::Entity(id)) => After::Entity(
                lookup_entity(&self.conn, id)?.ok_or_else(|| Error::Invalid(format!("unknown cursor entity {id:?}")))?,
            ),
        })
    }

    fn cursor(&self, next: Option<After>) -> Result<Option<Cursor>> {
        Ok(match next {
            None | Some(After::Start) => None,
            Some(After::Seq(range, seq)) => Some(Cursor::Seq { range, seq }),
            Some(After::Entity(eid)) => Some(Cursor::Entity(self.entity_name(eid)?)),
        })
    }

    /// A page of value events.
    pub fn value_events_page(
        &self,
        scope: &Scope,
        filter: &ValueFilter,
        order: EventOrder,
        after: Option<&Cursor>,
        limit: usize,
    ) -> Result<Page<ValueChange>> {
        check_limit(limit)?;
        let es = self.scope_entries(scope)?;
        let q = ValueQuery {
            entities: self.eids_of(&filter.entities)?,
            keys: filter.keys.clone(),
            values: filter.values.as_ref().map(|vs| vs.iter().map(|v| encode_value(v).1).collect()),
            authors: filter.authors.clone(),
            latest: filter.latest,
        };
        let (rows, next) = self.value_events(&es, &q, order, self.after(after)?, Some(limit))?;
        let names = self.names(rows.iter().map(|r| r.eid))?;
        // The SQL matches the stored value without its type (`true` and `1` are
        // both 1), so the exact values are checked again here.
        let events = rows
            .into_iter()
            .filter(|r| filter.values.as_ref().is_none_or(|vs| vs.contains(&r.value)))
            .map(|r| ValueChange {
                entity: names[&r.eid].clone(),
                key: r.key,
                value: r.value,
                event: EventRef { branch: r.order.branch, seq: r.order.seq, timestamp: r.order.ts, author: r.author },
            })
            .collect();
        Ok(Page { events, next: self.cursor(next)? })
    }

    /// A page of link events.
    pub fn link_events_page(
        &self,
        scope: &Scope,
        filter: &LinkFilter,
        order: EventOrder,
        after: Option<&Cursor>,
        limit: usize,
    ) -> Result<Page<LinkChange>> {
        check_limit(limit)?;
        let es = self.scope_entries(scope)?;
        let q = LinkQuery {
            sources: self.eids_of(&filter.sources)?,
            destinations: self.eids_of(&filter.destinations)?,
            link_types: filter.link_types.clone(),
            authors: filter.authors.clone(),
            latest: filter.latest,
        };
        let (rows, next) = self.link_events(&es, &q, order, self.after(after)?, Some(limit))?;
        let events = rows
            .into_iter()
            .map(|r| LinkChange {
                source: r.source_id,
                destination: r.destination_id,
                link_type: r.link_type,
                sort: r.sort,
                event: EventRef { branch: r.order.branch, seq: r.order.seq, timestamp: r.order.ts, author: r.author },
            })
            .collect();
        Ok(Page { events, next: self.cursor(next)? })
    }

    /// The interned keys of `ids`, or `None` for no filter. Unknown IDs drop out.
    pub(crate) fn eids_of(&self, ids: &Option<Vec<String>>) -> Result<Option<Vec<i64>>> {
        Ok(match ids {
            None => None,
            Some(ids) => {
                let refs: Vec<&str> = ids.iter().map(String::as_str).collect();
                Some(self.lookup(&refs)?.into_keys().collect())
            }
        })
    }

    /// The interned keys of the IDs that the store knows.
    pub(crate) fn lookup(&self, entities: &[&str]) -> Result<HashMap<i64, String>> {
        let json = serde_json::to_string(entities).expect("strings serialise");
        let mut stmt = self
            .conn
            .prepare_cached("SELECT eid, ext_id FROM entities WHERE ext_id IN (SELECT value FROM json_each(?1))")?;
        let rows = stmt.query_map([json], |r| Ok((r.get(0)?, r.get(1)?)))?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    /// External IDs of interned keys.
    pub(crate) fn names(&self, eids: impl Iterator<Item = i64>) -> Result<HashMap<i64, String>> {
        let mut eids: Vec<i64> = eids.collect();
        eids.sort_unstable();
        eids.dedup();
        if eids.is_empty() {
            return Ok(HashMap::new());
        }
        let json = serde_json::to_string(&eids).expect("ints serialise");
        let mut stmt = self
            .conn
            .prepare_cached("SELECT eid, ext_id FROM entities WHERE eid IN (SELECT value FROM json_each(?1))")?;
        let rows = stmt.query_map([json], |r| Ok((r.get(0)?, r.get(1)?)))?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    fn entity_name(&self, eid: i64) -> Result<String> {
        self.names(std::iter::once(eid))?
            .remove(&eid)
            .ok_or_else(|| Error::Corrupt(format!("no entity {eid}")))
    }
}

pub(crate) fn check_limit(limit: usize) -> Result<()> {
    if limit == 0 {
        return Err(Error::Invalid("limit must be at least 1".into()));
    }
    Ok(())
}

/// Merges parts read in entity order into one page of whole entities. Each
/// part is read with one row more than `n`: when that row is there, the part
/// was cut, and only the entities before that row's are known to be whole, so
/// the page stops before the first such entity; when that leaves nothing, the
/// parts are read again with twice the rows.
fn entity_page<T: Event>(mut n: usize, read: impl Fn(usize) -> Result<Vec<Vec<T>>>) -> Result<(Vec<T>, Option<After>)> {
    loop {
        let parts = read(n + 1)?;
        let frontier = parts.iter().filter_map(|p| p.get(n)).map(Event::eid).min();
        let mut out: Vec<T> = parts.into_iter().flatten().filter(|r| frontier.is_none_or(|f| r.eid() < f)).collect();
        if out.is_empty() && frontier.is_some() {
            n *= 2;
            continue;
        }
        out.sort_by_key(|r| (r.eid(), r.entry(), r.seq()));
        let next = frontier.and(out.last()).map(|r| After::Entity(r.eid()));
        return Ok((out, next));
    }
}
