//! The two entry points to the stored events: value history and link history.
//! Every read of the store goes through them: `values`, `links`, `exists`,
//! `walk`, `prove`, `find` and `log` load events here and roll them up
//! themselves. Only writes, undo and branch bookkeeping touch the tables
//! directly.
//!
//! A query reads a list of entries, each one branch and one inclusive range of
//! its sequence IDs. A branch may appear more than once. Events come in entry
//! order, then by sequence ID, and the roll-up order of an event is its
//! entry's layer, then its sequence ID.
//!
//! With `latest`, an entry gives only the newest event per target inside its
//! range: the current table, plus history rows that were still the newest at
//! the range's end. The roll-up of the result is the same as without it; it
//! only reads less.

use rusqlite::types::Value as SqlValue;

use crate::codec::{decode_value, encode_value};
use crate::error::{Error, Result};
use crate::log::{LinkChange, ValueChange};
use crate::store::{branch_row, Store};
use crate::types::{BranchId, Direction, EventRef, ParentRef, Seq, Value};
use crate::view::{Order, View, OPEN};

/// One branch and one inclusive range of its sequence IDs, at a layer of the
/// roll-up (higher wins).
#[derive(Clone, Debug)]
pub(crate) struct Entry {
    pub layer: usize,
    pub bid: i64,
    pub id: BranchId,
    pub lo: Seq,
    pub hi: Seq,
}

/// The entries of a view: one per interval of each source.
pub(crate) fn entries(view: &View) -> Vec<Entry> {
    view.sources
        .iter()
        .flat_map(|s| {
            s.intervals.iter().map(|&(lo, hi)| Entry {
                layer: s.layer,
                bid: s.bid,
                id: s.id,
                lo,
                hi,
            })
        })
        .collect()
}

/// A condition on the stored `value` column that every matching event meets.
#[derive(Clone, Debug)]
pub(crate) enum Cond {
    Eq(SqlValue),
    In(Vec<SqlValue>),
    /// Lower and upper bound, each `(value, inclusive)`.
    Range(Option<(SqlValue, bool)>, Option<(SqlValue, bool)>),
    /// Text that contains the string (`true`: ASCII-folded).
    Instr(String, bool),
    NotNull,
}

/// Which value events to read. A filter left out keeps everything.
#[derive(Clone, Debug, Default)]
pub(crate) struct ValueQuery {
    pub entities: Option<Vec<i64>>,
    pub keys: Option<Vec<String>>,
    pub value: Option<Cond>,
    pub authors: Option<Vec<String>>,
    pub latest: bool,
}

/// Which link events to read. A filter left out keeps everything.
#[derive(Clone, Debug, Default)]
pub(crate) struct LinkQuery {
    pub sources: Option<Vec<i64>>,
    pub destinations: Option<Vec<i64>>,
    pub link_types: Option<Vec<String>>,
    pub authors: Option<Vec<String>>,
    pub latest: bool,
}

/// Where a page of history starts: after this sequence ID of this entry.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct HistoryCursor {
    pub entry: usize,
    pub seq: Seq,
}

/// A page: at most `limit` events, after `after`.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Page {
    pub limit: usize,
    pub after: Option<HistoryCursor>,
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

/// SQL text with numbered parameters.
#[derive(Default)]
pub(crate) struct Sql {
    pub params: Vec<SqlValue>,
}

impl Sql {
    pub fn bind(&mut self, v: SqlValue) -> String {
        self.params.push(v);
        format!("?{}", self.params.len())
    }

    fn list<T: Clone + Into<serde_json::Value>>(&mut self, col: &str, items: &[T]) -> String {
        let json = serde_json::Value::from(items.to_vec()).to_string();
        format!(
            "{col} IN (SELECT value FROM json_each({}))",
            self.bind(SqlValue::Text(json))
        )
    }

    pub fn cond(&mut self, c: &Cond) -> String {
        match c {
            Cond::Eq(v) => format!("value = {}", self.bind(v.clone())),
            Cond::In(vs) => {
                let list: Vec<String> = vs.iter().map(|v| self.bind(v.clone())).collect();
                format!("value IN ({})", list.join(", "))
            }
            Cond::Range(lo, hi) => {
                let mut parts = vec!["value IS NOT NULL".to_owned()];
                if let Some((v, incl)) = lo {
                    let op = if *incl { ">=" } else { ">" };
                    parts.push(format!("value {op} {}", self.bind(v.clone())));
                }
                if let Some((v, incl)) = hi {
                    let op = if *incl { "<=" } else { "<" };
                    parts.push(format!("value {op} {}", self.bind(v.clone())));
                }
                parts.join(" AND ")
            }
            Cond::Instr(s, fold) => {
                let p = self.bind(SqlValue::Text(s.clone()));
                format!("value >= '' AND egdb_contains(value, {p}, {})", *fold as i32)
            }
            Cond::NotNull => "value IS NOT NULL".into(),
        }
    }
}

/// One part of an entry's rows: its current table (`current`) or its history
/// table. With `latest`, history keeps only rows still the newest at the
/// range's end. `where_` builds the rest of the filter.
#[allow(clippy::too_many_arguments)]
fn part_sql(
    sql: &mut Sql,
    e: &Entry,
    latest: bool,
    after: Option<Seq>,
    current: bool,
    table: &str,
    select: &str,
    where_: &mut impl FnMut(&mut Sql) -> String,
) -> String {
    let lo = after.map_or(e.lo, |a| e.lo.max(a + 1));
    let bid = sql.bind(SqlValue::Integer(e.bid));
    let lo = sql.bind(SqlValue::Integer(lo));
    let hi = sql.bind(SqlValue::Integer(e.hi));
    if current {
        // `+seq` keeps a current-table read on its target index, not `(bid, seq)`.
        format!("SELECT {select} FROM {table} WHERE bid = {bid} AND +seq BETWEEN {lo} AND {hi}{}", where_(sql))
    } else {
        let newest = if latest { format!(" AND superseded_by > {hi}") } else { String::new() };
        format!("SELECT {select} FROM {table} WHERE bid = {bid} AND seq BETWEEN {lo} AND {hi}{}{newest}", where_(sql))
    }
}

/// Whether an entry reads its history table: not for the newest events of a
/// branch's head, which are all in the current table.
fn reads_history(e: &Entry, latest: bool) -> bool {
    !(latest && e.hi == OPEN)
}

/// One entry's rows: the current table and, as needed, history.
fn entry_sql(
    sql: &mut Sql,
    e: &Entry,
    latest: bool,
    after: Option<Seq>,
    tables: (&str, &str),
    select: &str,
    mut where_: impl FnMut(&mut Sql) -> String,
) -> String {
    let current = part_sql(sql, e, latest, after, true, tables.0, select, &mut where_);
    if !reads_history(e, latest) {
        return current;
    }
    let history = part_sql(sql, e, latest, after, false, tables.1, select, &mut where_);
    format!("{current} UNION ALL {history}")
}

const VALUE_SELECT: &str = "eid, key, seq, ts, author, vtype, value";
const LINK_SELECT: &str =
    "l.source, l.destination, s.ext_id AS sx, d.ext_id AS dx, l.link_type, l.seq, l.ts, l.author, l.sort";

/// The filter of a value query. One key is bound as `key = ?`, so an index
/// on the key can give its rows in order.
fn value_where(sql: &mut Sql, q: &ValueQuery) -> String {
    let mut w = String::new();
    if let Some(v) = &q.entities {
        w += &format!(" AND {}", sql.list("eid", v));
    }
    match q.keys.as_deref() {
        Some([k]) => w += &format!(" AND key = {}", sql.bind(SqlValue::Text(k.clone()))),
        Some(v) => w += &format!(" AND {}", sql.list("key", v)),
        None => {}
    }
    if let Some(c) = &q.value {
        w += &format!(" AND {}", sql.cond(c));
    }
    if let Some(v) = &q.authors {
        w += &format!(" AND {}", sql.list("author", v));
    }
    w
}

/// The filter of a link query.
fn link_where(sql: &mut Sql, q: &LinkQuery) -> String {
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
}

/// A link table joined to the IDs of both ends.
fn named(table: &str) -> String {
    format!("{table} JOIN entities s ON s.eid = l.source JOIN entities d ON d.eid = l.destination")
}

/// Link SQL with the shared columns qualified by the link table's alias.
fn link_columns(text: &str) -> String {
    text.replace("WHERE bid", "WHERE l.bid")
        .replace("+seq", "+l.seq")
        .replace("AND seq BETWEEN", "AND l.seq BETWEEN")
        .replace("AND superseded_by", "AND l.superseded_by")
}

/// One part of an entry's value query in entity order: the rows of entities
/// after `after`, by entity, at most `n`. An exact match on one key reads the
/// value index, which holds its rows by entity; anything else walks the
/// entities in order and checks each row.
pub(crate) fn value_entity_sql(e: &Entry, q: &ValueQuery, current: bool, after: Option<i64>, n: usize) -> (String, Sql) {
    let exact = matches!((q.keys.as_deref(), &q.value), (Some([_]), Some(Cond::Eq(_))));
    let table = match (current, exact) {
        (true, true) => "value_current INDEXED BY value_current_value",
        (true, false) => "value_current NOT INDEXED",
        (false, true) => "value_history INDEXED BY value_history_value",
        (false, false) => "value_history INDEXED BY value_history_target",
    };
    let mut sql = Sql::default();
    let text = part_sql(&mut sql, e, q.latest, None, current, table, VALUE_SELECT, &mut |sql| {
        let mut w = value_where(sql, q);
        if let Some(a) = after {
            w += &format!(" AND eid > {}", sql.bind(SqlValue::Integer(a)));
        }
        w
    });
    (format!("{text} ORDER BY eid LIMIT {n}"), sql)
}

/// One part of an entry's link query in entity order, by source (`Outbound`)
/// or by destination (`Inbound`): as [`value_entity_sql`].
pub(crate) fn link_entity_sql(
    e: &Entry,
    q: &LinkQuery,
    by: Direction,
    current: bool,
    after: Option<i64>,
    n: usize,
) -> (String, Sql) {
    let (table, col) = match (by, current) {
        (Direction::Outbound, true) => ("link_current l NOT INDEXED", "l.source"),
        (Direction::Outbound, false) => ("link_history l INDEXED BY link_history_target", "l.source"),
        (Direction::Inbound, true) => ("link_current l INDEXED BY link_current_in", "l.destination"),
        (Direction::Inbound, false) => ("link_history l INDEXED BY link_history_in", "l.destination"),
    };
    let mut sql = Sql::default();
    let text = part_sql(&mut sql, e, q.latest, None, current, &named(table), LINK_SELECT, &mut |sql| {
        let mut w = link_where(sql, q);
        if let Some(a) = after {
            w += &format!(" AND {col} > {}", sql.bind(SqlValue::Integer(a)));
        }
        w
    });
    (format!("{} ORDER BY {col} LIMIT {n}", link_columns(&text)), sql)
}

/// One entry's value query: its SQL and parameters. The index is chosen by
/// the most selective filter given: entities, then keys. With `limit`, the
/// rows come by sequence ID, at most that many.
pub(crate) fn value_sql(e: &Entry, q: &ValueQuery, after: Option<Seq>, limit: Option<usize>) -> (String, Sql) {
    let (current, history) = if q.entities.is_some() {
        ("value_current", "value_history INDEXED BY value_history_target")
    } else if q.keys.is_some() {
        (
            "value_current INDEXED BY value_current_value",
            "value_history INDEXED BY value_history_value",
        )
    } else {
        ("value_current", "value_history")
    };
    let mut sql = Sql::default();
    let text = entry_sql(
        &mut sql,
        e,
        q.latest,
        after,
        (current, history),
        VALUE_SELECT,
        |sql| value_where(sql, q),
    );
    match limit {
        Some(n) => (format!("SELECT * FROM ({text}) ORDER BY seq LIMIT {n}"), sql),
        None => (text, sql),
    }
}

/// One entry's link query, both ends named: its SQL and parameters. The
/// index is chosen by the ends given. With `limit`, the rows come by
/// sequence ID, at most that many.
pub(crate) fn link_sql(e: &Entry, q: &LinkQuery, after: Option<Seq>, limit: Option<usize>) -> (String, Sql) {
    let (current, history) = if q.sources.is_none() && q.destinations.is_some() {
        (
            "link_current l INDEXED BY link_current_in",
            "link_history l INDEXED BY link_history_in",
        )
    } else if q.sources.is_some() {
        ("link_current l", "link_history l INDEXED BY link_history_target")
    } else {
        ("link_current l", "link_history l")
    };
    let mut sql = Sql::default();
    let (current_t, history_t) = (named(current), named(history));
    let text = entry_sql(
        &mut sql,
        e,
        q.latest,
        after,
        (&current_t, &history_t),
        LINK_SELECT,
        |sql| link_where(sql, q),
    );
    let text = link_columns(&text);
    match limit {
        Some(n) => (format!("SELECT * FROM ({text}) ORDER BY 6 LIMIT {n}"), sql),
        None => (text, sql),
    }
}

impl Store {
    /// The value events of `entries` that `q` keeps, in entry order then by
    /// sequence ID when paged (unordered otherwise).
    pub(crate) fn value_events(
        &self,
        entries: &[Entry],
        q: &ValueQuery,
        page: Option<Page>,
    ) -> Result<Vec<ValueEvent>> {
        if q.entities.as_ref().is_some_and(Vec::is_empty) || q.keys.as_ref().is_some_and(Vec::is_empty) {
            return Ok(Vec::new());
        }
        let mut out = Vec::new();
        let start = page.and_then(|p| p.after).map_or(0, |a| a.entry);
        for (i, e) in entries.iter().enumerate().skip(start) {
            let after = page.and_then(|p| p.after).filter(|a| a.entry == i).map(|a| a.seq);
            let left = page.map(|p| p.limit.saturating_sub(out.len()));
            if left == Some(0) {
                break;
            }
            let (text, sql) = value_sql(e, q, after, left);
            self.note_sql(1);
            let mut stmt = self.conn.prepare_cached(&text)?;
            let mut rows = stmt.query(rusqlite::params_from_iter(sql.params.iter()))?;
            while let Some(r) = rows.next()? {
                out.push(value_row(i, e, r)?);
            }
        }
        Ok(out)
    }

    /// The link events of `entries` that `q` keeps, with both ends named. In
    /// entry order then by sequence ID when paged (unordered otherwise).
    pub(crate) fn link_events(
        &self,
        entries: &[Entry],
        q: &LinkQuery,
        page: Option<Page>,
    ) -> Result<Vec<LinkEvent>> {
        let empty = |v: &Option<Vec<i64>>| v.as_ref().is_some_and(Vec::is_empty);
        if empty(&q.sources) || empty(&q.destinations) || q.link_types.as_ref().is_some_and(Vec::is_empty) {
            return Ok(Vec::new());
        }
        let mut out = Vec::new();
        let start = page.and_then(|p| p.after).map_or(0, |a| a.entry);
        for (i, e) in entries.iter().enumerate().skip(start) {
            let after = page.and_then(|p| p.after).filter(|a| a.entry == i).map(|a| a.seq);
            let left = page.map(|p| p.limit.saturating_sub(out.len()));
            if left == Some(0) {
                break;
            }
            let (text, sql) = link_sql(e, q, after, left);
            self.note_sql(1);
            let mut stmt = self.conn.prepare_cached(&text)?;
            let mut rows = stmt.query(rusqlite::params_from_iter(sql.params.iter()))?;
            while let Some(r) = rows.next()? {
                out.push(link_row(i, e, r)?);
            }
        }
        Ok(out)
    }

    /// The value events of `entries` that `q` keeps, in entity order: by
    /// entity, then entry and sequence ID. A page holds every event of the
    /// entities it covers, from the first after `after`; `next` is the
    /// `after` of the next page (`None`: nothing is left). `n` bounds the
    /// rows read from each table of each entry.
    pub(crate) fn value_events_by_entity(
        &self,
        entries: &[Entry],
        q: &ValueQuery,
        after: Option<i64>,
        n: usize,
    ) -> Result<(Vec<ValueEvent>, Option<i64>)> {
        if q.entities.as_ref().is_some_and(Vec::is_empty) || q.keys.as_ref().is_some_and(Vec::is_empty) {
            return Ok((Vec::new(), None));
        }
        entity_page(
            n,
            |n| {
                let mut parts = Vec::new();
                for (i, e) in entries.iter().enumerate() {
                    for current in [true, false] {
                        if current || reads_history(e, q.latest) {
                            let (text, sql) = value_entity_sql(e, q, current, after, n);
                            parts.push(self.rows(&text, &sql, |r| value_row(i, e, r))?);
                        }
                    }
                }
                Ok(parts)
            },
            |r| (r.eid, r.entry, r.order.seq),
        )
    }

    /// The link events of `entries` that `q` keeps, in the order of their
    /// sources (`Outbound`) or destinations (`Inbound`): as
    /// [`Store::value_events_by_entity`].
    pub(crate) fn link_events_by_entity(
        &self,
        entries: &[Entry],
        q: &LinkQuery,
        by: Direction,
        after: Option<i64>,
        n: usize,
    ) -> Result<(Vec<LinkEvent>, Option<i64>)> {
        let empty = |v: &Option<Vec<i64>>| v.as_ref().is_some_and(Vec::is_empty);
        if empty(&q.sources) || empty(&q.destinations) || q.link_types.as_ref().is_some_and(Vec::is_empty) {
            return Ok((Vec::new(), None));
        }
        let end = |r: &LinkEvent| match by {
            Direction::Outbound => r.source,
            Direction::Inbound => r.destination,
        };
        entity_page(
            n,
            |n| {
                let mut parts = Vec::new();
                for (i, e) in entries.iter().enumerate() {
                    for current in [true, false] {
                        if current || reads_history(e, q.latest) {
                            let (text, sql) = link_entity_sql(e, q, by, current, after, n);
                            parts.push(self.rows(&text, &sql, |r| link_row(i, e, r))?);
                        }
                    }
                }
                Ok(parts)
            },
            |r| (end(r), r.entry, r.order.seq),
        )
    }

    fn rows<T>(&self, text: &str, sql: &Sql, map: impl Fn(&rusqlite::Row) -> Result<T>) -> Result<Vec<T>> {
        self.note_sql(1);
        let mut stmt = self.conn.prepare_cached(text)?;
        let mut rows = stmt.query(rusqlite::params_from_iter(sql.params.iter()))?;
        let mut out = Vec::new();
        while let Some(r) = rows.next()? {
            out.push(map(r)?);
        }
        Ok(out)
    }

    /// Public entries: one per item, at its position in the list.
    fn public_entries(&self, entries: &[ParentRef]) -> Result<Vec<Entry>> {
        entries
            .iter()
            .enumerate()
            .map(|(layer, p)| {
                let row = branch_row(&self.conn, p.branch)?;
                Ok(Entry {
                    layer,
                    bid: row.bid,
                    id: p.branch,
                    lo: p.range.start.max(1),
                    hi: p.range.end.unwrap_or(OPEN),
                })
            })
            .collect()
    }

    /// The interned keys of `ids`, or `None` for no filter. Unknown IDs drop out.
    fn eids_of(&self, ids: &Option<Vec<String>>) -> Result<Option<Vec<i64>>> {
        Ok(match ids {
            None => None,
            Some(ids) => {
                let refs: Vec<&str> = ids.iter().map(String::as_str).collect();
                Some(self.lookup(&refs)?.into_keys().collect())
            }
        })
    }

    /// A page of the value events of `entries` (branches and ranges; a branch
    /// may appear more than once): in entry order, then by sequence ID. `next`
    /// is where the next page starts, `None` when nothing is left.
    pub fn value_history(
        &self,
        entries: &[ParentRef],
        filter: &ValueHistoryFilter,
        limit: usize,
        after: Option<HistoryCursor>,
    ) -> Result<History<ValueChange>> {
        check_page(entries, limit)?;
        let es = self.public_entries(entries)?;
        let q = ValueQuery {
            entities: self.eids_of(&filter.entities)?,
            keys: filter.keys.clone(),
            value: filter
                .values
                .as_ref()
                .map(|vs| Cond::In(vs.iter().map(|v| encode_value(v).1).collect())),
            authors: filter.authors.clone(),
            latest: filter.latest,
        };
        let rows = self.value_events(&es, &q, Some(Page { limit, after }))?;
        let next = (rows.len() == limit).then(|| rows.last().map(|r| HistoryCursor { entry: r.entry, seq: r.order.seq })).flatten();
        let names = self.names(rows.iter().map(|r| r.eid))?;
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
        Ok(History { events, next })
    }

    /// A page of the link events of `entries`, as [`Store::value_history`].
    pub fn link_history(
        &self,
        entries: &[ParentRef],
        filter: &LinkHistoryFilter,
        limit: usize,
        after: Option<HistoryCursor>,
    ) -> Result<History<LinkChange>> {
        check_page(entries, limit)?;
        let es = self.public_entries(entries)?;
        let q = LinkQuery {
            sources: self.eids_of(&filter.sources)?,
            destinations: self.eids_of(&filter.destinations)?,
            link_types: filter.link_types.clone(),
            authors: filter.authors.clone(),
            latest: filter.latest,
        };
        let rows = self.link_events(&es, &q, Some(Page { limit, after }))?;
        let next = (rows.len() == limit).then(|| rows.last().map(|r| HistoryCursor { entry: r.entry, seq: r.order.seq })).flatten();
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
        Ok(History { events, next })
    }

    /// External IDs of interned keys.
    pub(crate) fn names(&self, eids: impl Iterator<Item = i64>) -> Result<std::collections::HashMap<i64, String>> {
        let mut eids: Vec<i64> = eids.collect();
        eids.sort_unstable();
        eids.dedup();
        if eids.is_empty() {
            return Ok(Default::default());
        }
        let json = serde_json::to_string(&eids).expect("ints serialise");
        let mut stmt = self
            .conn
            .prepare_cached("SELECT eid, ext_id FROM entities WHERE eid IN (SELECT value FROM json_each(?1))")?;
        let rows = stmt.query_map([json], |r| Ok((r.get(0)?, r.get(1)?)))?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }
}

fn check_page(entries: &[ParentRef], limit: usize) -> Result<()> {
    if entries.is_empty() {
        return Err(Error::Invalid("at least one entry is needed".into()));
    }
    if limit == 0 {
        return Err(Error::Invalid("limit must be at least 1".into()));
    }
    Ok(())
}

/// Which value events [`Store::value_history`] returns. A filter left out
/// keeps everything. `values` are exact matches. With `latest`, each entry
/// gives only the newest event per `(entity, key)` in its range.
#[derive(Clone, Debug, Default)]
pub struct ValueHistoryFilter {
    pub entities: Option<Vec<String>>,
    pub keys: Option<Vec<String>>,
    pub values: Option<Vec<Value>>,
    pub authors: Option<Vec<String>>,
    pub latest: bool,
}

/// Which link events [`Store::link_history`] returns. A filter left out keeps
/// everything. With `latest`, each entry gives only the newest event per link
/// in its range.
#[derive(Clone, Debug, Default)]
pub struct LinkHistoryFilter {
    pub sources: Option<Vec<String>>,
    pub destinations: Option<Vec<String>>,
    pub link_types: Option<Vec<String>>,
    pub authors: Option<Vec<String>>,
    pub latest: bool,
}

/// A page of history.
#[derive(Clone, Debug, PartialEq)]
pub struct History<T> {
    pub events: Vec<T>,
    pub next: Option<HistoryCursor>,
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

/// Merges parts read in entity order, each cut at `n` rows, into one page of
/// whole entities. A part that was cut may hold more of the entity it ended
/// on, so the page stops before the first such entity; when that leaves
/// nothing, the parts are read again with twice the rows.
fn entity_page<T>(
    mut n: usize,
    read: impl Fn(usize) -> Result<Vec<Vec<T>>>,
    order: impl Fn(&T) -> (i64, usize, Seq),
) -> Result<(Vec<T>, Option<i64>)> {
    loop {
        let parts = read(n)?;
        let frontier = parts.iter().filter(|p| p.len() >= n).filter_map(|p| p.last()).map(|r| order(r).0).min();
        let mut out: Vec<T> = parts.into_iter().flatten().filter(|r| frontier.is_none_or(|f| order(r).0 < f)).collect();
        if out.is_empty() && frontier.is_some() {
            n *= 2;
            continue;
        }
        out.sort_by_key(|r| order(r));
        return Ok((out, frontier.map(|f| f - 1)));
    }
}
