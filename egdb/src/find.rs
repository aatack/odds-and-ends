//! `find`: a paginated, flat list of the entities of a branch whose values
//! match a filter.
//!
//! The result is defined as: roll up every entity of the view, apply the
//! filter to its final values, sort, and cut a page. The code gets there
//! faster in two steps:
//!
//! 1. **Candidates.** One SQL query per chunk returns the next entities, in
//!    page order, that *may* match. It reads the value indexes of every layer
//!    of the view (current, plus history for bounded ranges). A candidate set
//!    is always a superset: the winning event of a matching entity is an
//!    event of the view that matches the indexed term.
//! 2. **Check.** The candidates' values are rolled up with the shared
//!    roll-up and the whole filter is applied to the final values. An old
//!    value that a higher layer overrode, or that null cleared, drops out here.
//!
//! The page order is total and the cursor is the last entity ID of the page,
//! so paging is stateless and stable.

use std::cmp::Ordering;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::fmt;
use std::sync::Arc;

use rusqlite::types::Value as SqlValue;

use crate::codec::encode_value;
use crate::error::{Error, Result};
use crate::history::{entries, Cond, Entry, LinkQuery, ValueQuery};
use crate::store::Store;
use crate::types::{BranchId, Direction, Value};
use crate::view::View;

/// A Rust predicate on an entity's final values: `(entity ID, values)`.
/// Runs after the SQL step, like the predicates of `walk`.
pub type Predicate = Arc<dyn Fn(&str, &BTreeMap<String, Value>) -> bool + Send + Sync>;

/// A filter on an entity's final (rolled-up) values.
///
/// Semantics (two-valued: every filter is true or false for each entity):
/// - A key that was never set, or that was cleared with null, is *absent*.
/// - `Eq(k, v)`: the value of `k` is `v`, with the same type. `Int(1)` does
///   not equal `Float(1.0)` or `Bool(true)`. `Eq(k, Null)` is `IsNull(k)`.
/// - `Ne(k, v)` is `Not(Eq(k, v))`; it is true for an absent key.
/// - `Lt`/`Le`/`Gt`/`Ge(k, bound)`: a number bound (`Int` or `Float`)
///   compares numerically, exactly, with `Int` and `Float` values only; a
///   `Text` bound compares with `Text` values only, by byte (code point)
///   order. Other values and absent keys do not match. Other bound types are
///   an error.
/// - `Contains(k, s)`, `Prefix(k, s)`: `Text` values only, case-sensitive.
///   `ContainsIgnoreCase(k, s)` folds ASCII letters only (`A`-`Z`).
/// - `In(k, vs)`: `Eq(k, v)` for some `v`.
/// - `IsNull(k)`: the key is absent. `NotNull(k)`: it has a value.
/// - `And([])` is true, `Or([])` is false.
/// - `HasLink(t, d)`: the entity has at least one live link of type `t` in
///   direction `d`: a link that [`Store::links`] returns. Only `find` reads links; `walk` and `prove` take filters on
///   values only.
/// - `Custom(f)`: `f(entity ID, final values)`.
#[derive(Clone)]
pub enum Filter {
    Eq(String, Value),
    Ne(String, Value),
    Lt(String, Value),
    Le(String, Value),
    Gt(String, Value),
    Ge(String, Value),
    Contains(String, String),
    ContainsIgnoreCase(String, String),
    Prefix(String, String),
    In(String, Vec<Value>),
    IsNull(String),
    NotNull(String),
    And(Vec<Filter>),
    Or(Vec<Filter>),
    Not(Box<Filter>),
    HasLink(String, Direction),
    Custom(Predicate),
}

impl fmt::Debug for Filter {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Filter::Eq(k, v) => write!(f, "Eq({k:?}, {v:?})"),
            Filter::Ne(k, v) => write!(f, "Ne({k:?}, {v:?})"),
            Filter::Lt(k, v) => write!(f, "Lt({k:?}, {v:?})"),
            Filter::Le(k, v) => write!(f, "Le({k:?}, {v:?})"),
            Filter::Gt(k, v) => write!(f, "Gt({k:?}, {v:?})"),
            Filter::Ge(k, v) => write!(f, "Ge({k:?}, {v:?})"),
            Filter::Contains(k, s) => write!(f, "Contains({k:?}, {s:?})"),
            Filter::ContainsIgnoreCase(k, s) => write!(f, "ContainsIgnoreCase({k:?}, {s:?})"),
            Filter::Prefix(k, s) => write!(f, "Prefix({k:?}, {s:?})"),
            Filter::In(k, vs) => write!(f, "In({k:?}, {vs:?})"),
            Filter::IsNull(k) => write!(f, "IsNull({k:?})"),
            Filter::NotNull(k) => write!(f, "NotNull({k:?})"),
            Filter::And(v) => f.debug_tuple("And").field(v).finish(),
            Filter::Or(v) => f.debug_tuple("Or").field(v).finish(),
            Filter::Not(x) => f.debug_tuple("Not").field(x).finish(),
            Filter::HasLink(t, d) => write!(f, "HasLink({t:?}, {d:?})"),
            Filter::Custom(_) => write!(f, "Custom(..)"),
        }
    }
}

impl Filter {
    pub fn eq(key: impl Into<String>, value: impl Into<Value>) -> Self {
        Filter::Eq(key.into(), value.into())
    }
    pub fn has_link(link_type: impl Into<String>, direction: Direction) -> Self {
        Filter::HasLink(link_type.into(), direction)
    }
    /// Whether the filter reads links (has a [`Filter::HasLink`]).
    pub fn reads_links(&self) -> bool {
        let mut pairs = BTreeSet::new();
        link_pairs(self, &mut pairs);
        !pairs.is_empty()
    }
    pub fn custom(
        f: impl Fn(&str, &BTreeMap<String, Value>) -> bool + Send + Sync + 'static,
    ) -> Self {
        Filter::Custom(Arc::new(f))
    }
}

/// The order of a find.
#[derive(Clone, Debug, PartialEq, Eq, Default)]
pub enum FindOrder {
    /// By entity ID, ascending, by byte order (the default). Each page sorts
    /// every candidate, so paging through a common filter costs more.
    #[default]
    EntityId,
    /// By the order in which the store first saw each entity ID. Stable, but
    /// it has no meaning for the caller. Pages read history in entity order,
    /// so a page costs about the same however many entities match.
    Insertion,
    /// By the final value of a key, ascending; ties in insertion order.
    /// Numbers (`Int`, `Float`, and `Bool` as 0 and 1) compare by value and
    /// come before text (`Text`, and `Json` as its text), which compares by
    /// bytes. Only entities with a value for the key are returned: the order
    /// adds `NotNull(key)` to the filter. The cursor is opaque.
    ValueAsc(String),
    /// [`FindOrder::ValueAsc`], descending (ties in reverse insertion order).
    ValueDesc(String),
}

#[derive(Clone, Debug)]
pub struct FindOptions {
    /// The most rows on one page (default 1000).
    pub limit: usize,
    /// Go on after this entity ID: the `next` of the previous page.
    pub cursor: Option<String>,
    pub order: FindOrder,
    /// Return the values of each row (default true). Off: IDs only.
    pub values: bool,
    /// Stop after checking this many candidates, even with fewer than
    /// `limit` rows, and return a cursor (like the step limit of `walk`).
    pub scan_limit: usize,
}

impl Default for FindOptions {
    fn default() -> Self {
        Self {
            limit: 1000,
            cursor: None,
            order: FindOrder::EntityId,
            values: true,
            scan_limit: usize::MAX,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct FindRow {
    pub id: String,
    /// The final values, nulls left out (empty when `values` is off).
    pub values: BTreeMap<String, Value>,
}

/// One page of a find.
#[derive(Clone, Debug, PartialEq)]
pub struct Find {
    pub rows: Vec<FindRow>,
    /// Pass as `cursor` to get the next page. `None`: this was the last page.
    pub next: Option<String>,
    /// Candidates that were rolled up and checked (a cost measure).
    pub scanned: usize,
}

// --- Semantics ------------------------------------------------------------

/// Exact comparison of an `i64` with a finite `f64`.
fn cmp_int_float(a: i64, b: f64) -> Ordering {
    const TWO_63: f64 = 9_223_372_036_854_775_808.0;
    if b >= TWO_63 {
        return Ordering::Less;
    }
    if b < -TWO_63 {
        return Ordering::Greater;
    }
    let t = b.trunc();
    match a.cmp(&(t as i64)) {
        Ordering::Equal => 0.0f64.partial_cmp(&(b - t)).unwrap_or(Ordering::Equal),
        o => o,
    }
}

/// How a stored value compares with a range bound, if they are comparable.
fn compare(v: &Value, bound: &Value) -> Option<Ordering> {
    match (v, bound) {
        (Value::Int(a), Value::Int(b)) => Some(a.cmp(b)),
        (Value::Float(a), Value::Float(b)) => a.partial_cmp(b),
        (Value::Int(a), Value::Float(b)) => Some(cmp_int_float(*a, *b)),
        (Value::Float(a), Value::Int(b)) => Some(cmp_int_float(*b, *a).reverse()),
        (Value::Text(a), Value::Text(b)) => Some(a.as_bytes().cmp(b.as_bytes())),
        _ => None,
    }
}

fn check_bound(bound: &Value) -> Result<()> {
    match bound {
        Value::Int(_) | Value::Text(_) => Ok(()),
        Value::Float(f) if f.is_finite() => Ok(()),
        other => Err(Error::Invalid(format!(
            "a range bound must be a number or text, not {other:?}"
        ))),
    }
}

fn validate(f: &Filter) -> Result<()> {
    match f {
        Filter::Lt(_, b) | Filter::Le(_, b) | Filter::Gt(_, b) | Filter::Ge(_, b) => check_bound(b),
        Filter::And(v) | Filter::Or(v) => v.iter().try_for_each(validate),
        Filter::Not(x) => validate(x),
        _ => Ok(()),
    }
}

/// Whether the final values of entity `id` match. [`Filter::HasLink`] is
/// false here: see [`matches_linked`].
#[cfg(any(test, feature = "server"))]
pub(crate) fn matches(f: &Filter, id: &str, vals: &BTreeMap<String, Value>) -> bool {
    matches_linked(f, id, vals, &|_, _| false)
}

/// Whether entity `id` matches, given its final values and whether it has a
/// live link of each `(link type, direction)`.
pub(crate) fn matches_linked(
    f: &Filter,
    id: &str,
    vals: &BTreeMap<String, Value>,
    links: &dyn Fn(&str, Direction) -> bool,
) -> bool {
    let matches =
        |f: &Filter, id: &str, vals: &BTreeMap<String, Value>| matches_linked(f, id, vals, links);
    let text = |k: &str| match vals.get(k) {
        Some(Value::Text(t)) => Some(t.as_str()),
        _ => None,
    };
    let range = |k: &str, b: &Value, ok: fn(Ordering) -> bool| {
        vals.get(k).and_then(|v| compare(v, b)).is_some_and(ok)
    };
    match f {
        Filter::Eq(k, v) if v.is_null() => !vals.contains_key(k),
        Filter::Eq(k, v) => vals.get(k) == Some(v),
        Filter::Ne(k, v) => !matches(&Filter::Eq(k.clone(), v.clone()), id, vals),
        Filter::Lt(k, b) => range(k, b, |o| o == Ordering::Less),
        Filter::Le(k, b) => range(k, b, |o| o != Ordering::Greater),
        Filter::Gt(k, b) => range(k, b, |o| o == Ordering::Greater),
        Filter::Ge(k, b) => range(k, b, |o| o != Ordering::Less),
        Filter::Contains(k, s) => text(k).is_some_and(|t| t.contains(s.as_str())),
        Filter::ContainsIgnoreCase(k, s) => {
            text(k).is_some_and(|t| t.to_ascii_lowercase().contains(&s.to_ascii_lowercase()))
        }
        Filter::Prefix(k, s) => text(k).is_some_and(|t| t.starts_with(s.as_str())),
        Filter::In(k, vs) => vs
            .iter()
            .any(|v| matches(&Filter::Eq(k.clone(), v.clone()), id, vals)),
        Filter::IsNull(k) => !vals.contains_key(k),
        Filter::NotNull(k) => vals.contains_key(k),
        Filter::And(v) => v.iter().all(|x| matches(x, id, vals)),
        Filter::Or(v) => v.iter().any(|x| matches(x, id, vals)),
        Filter::Not(x) => !matches(x, id, vals),
        Filter::HasLink(t, d) => links(t, *d),
        Filter::Custom(p) => p(id, vals),
    }
}

/// The `(link type, direction)` pairs that the filter reads.
pub(crate) fn link_pairs(f: &Filter, out: &mut BTreeSet<(String, Direction)>) {
    match f {
        Filter::HasLink(t, d) => {
            out.insert((t.clone(), *d));
        }
        Filter::And(v) | Filter::Or(v) => v.iter().for_each(|x| link_pairs(x, out)),
        Filter::Not(x) => link_pairs(x, out),
        _ => {}
    }
}

/// Which entities of a batch have a live link of each pair:
/// `(entity, link type, direction)`.
pub(crate) type LinkFacts = HashSet<(i64, String, Direction)>;

impl Store {
    fn link_facts(&self, view: &View, eids: &[i64], pairs: &BTreeSet<(String, Direction)>) -> Result<LinkFacts> {
        let mut out = LinkFacts::new();
        if eids.is_empty() {
            return Ok(out);
        }
        for dir in [Direction::Outbound, Direction::Inbound] {
            let types: Vec<&str> = pairs.iter().filter(|p| p.1 == dir).map(|p| p.0.as_str()).collect();
            if types.is_empty() {
                continue;
            }
            for ((eid, ty, _), c) in self.resolve_links(view, eids, dir, &types)? {
                if c.data.1.is_some() {
                    out.insert((eid, ty, dir));
                }
            }
        }
        Ok(out)
    }
}

/// The keys that the filter reads; `None` when it can read any key.
fn keys_of(f: &Filter, out: &mut BTreeSet<String>) -> bool {
    match f {
        Filter::Eq(k, _)
        | Filter::Ne(k, _)
        | Filter::Lt(k, _)
        | Filter::Le(k, _)
        | Filter::Gt(k, _)
        | Filter::Ge(k, _)
        | Filter::Contains(k, _)
        | Filter::ContainsIgnoreCase(k, _)
        | Filter::Prefix(k, _)
        | Filter::In(k, _)
        | Filter::IsNull(k)
        | Filter::NotNull(k) => {
            out.insert(k.clone());
            true
        }
        Filter::And(v) | Filter::Or(v) => v.iter().all(|x| keys_of(x, out)),
        Filter::Not(x) => keys_of(x, out),
        Filter::HasLink(..) => true,
        Filter::Custom(_) => false,
    }
}

// --- Candidates -------------------------------------------------------------

/// How to produce the candidates: a superset of the matches, read from value
/// and link history. The winning event of a matching entity is an event of
/// the view that meets each term.
#[derive(Clone, Debug)]
enum Plan {
    /// Entities with an event of `key` whose value meets the condition.
    Term(String, Cond),
    /// Entities that are candidates of every part.
    All(Vec<Plan>),
    /// Entities that are candidates of some part.
    Any(Vec<Plan>),
    /// Entities with a link event of this type in this direction that does
    /// not remove the link.
    Link(String, Direction),
}

pub(crate) fn sql_value(v: &Value) -> SqlValue {
    encode_value(v).1
}

/// The smallest string above every string that starts with `s`, if any.
fn prefix_upper(s: &str) -> Option<String> {
    let mut chars: Vec<char> = s.chars().collect();
    while let Some(c) = chars.pop() {
        let mut n = c as u32 + 1;
        if (0xD800..=0xDFFF).contains(&n) {
            n = 0xE000;
        }
        if let Some(next) = char::from_u32(n) {
            chars.push(next);
            return Some(chars.into_iter().collect());
        }
    }
    None
}

fn text_floor() -> Option<(SqlValue, bool)> {
    Some((SqlValue::Text(String::new()), true))
}

/// The index plan for one filter, or `None` when no index term can bound it.
fn plan_of(f: &Filter) -> Option<Plan> {
    let term = |k: &str, c: Cond| Some(Plan::Term(k.to_owned(), c));
    let range = |k: &str, b: &Value, lower: bool, incl: bool| {
        let bound = Some((sql_value(b), incl));
        // Numbers sort below text in SQLite; text below blobs (none stored).
        let c = match (b, lower) {
            (Value::Text(_), true) => Cond::Range(bound, None),
            (Value::Text(_), false) => Cond::Range(text_floor(), bound),
            (_, true) => Cond::Range(bound, Some((SqlValue::Text(String::new()), false))),
            (_, false) => Cond::Range(None, bound),
        };
        term(k, c)
    };
    match f {
        Filter::Eq(_, v) if v.is_null() => None,
        Filter::Eq(k, v) => term(k, Cond::Eq(sql_value(v))),
        Filter::In(k, vs) if vs.iter().any(Value::is_null) => None,
        Filter::In(_, vs) if vs.is_empty() => Some(Plan::Any(vec![])),
        Filter::In(k, vs) => term(k, Cond::In(vs.iter().map(sql_value).collect())),
        Filter::Gt(k, b) => range(k, b, true, false),
        Filter::Ge(k, b) => range(k, b, true, true),
        Filter::Lt(k, b) => range(k, b, false, false),
        Filter::Le(k, b) => range(k, b, false, true),
        Filter::Prefix(k, s) => term(
            k,
            Cond::Range(
                Some((SqlValue::Text(s.clone()), true)),
                prefix_upper(s).map(|u| (SqlValue::Text(u), false)),
            ),
        ),
        Filter::Contains(k, s) => term(k, Cond::Instr(s.clone(), false)),
        Filter::ContainsIgnoreCase(k, s) => term(k, Cond::Instr(s.to_ascii_lowercase(), true)),
        Filter::NotNull(k) => term(k, Cond::NotNull),
        Filter::HasLink(t, d) => Some(Plan::Link(t.clone(), *d)),
        Filter::And(v) => {
            let mut parts: Vec<Plan> = v.iter().filter_map(plan_of).collect();
            match parts.len() {
                0 => None,
                1 => parts.pop(),
                _ => Some(Plan::All(parts)),
            }
        }
        Filter::Or(v) => v
            .iter()
            .map(plan_of)
            .collect::<Option<Vec<_>>>()
            .map(Plan::Any),
        _ => None,
    }
}

impl Store {
    /// The candidates of a plan, from value and link history.
    fn plan_eids(&self, es: &[Entry], plan: &Plan) -> Result<HashSet<i64>> {
        Ok(match plan {
            Plan::Term(key, cond) => {
                let q = ValueQuery {
                    keys: Some(vec![key.clone()]),
                    value: Some(cond.clone()),
                    latest: true,
                    ..Default::default()
                };
                self.value_events(es, &q, None)?.into_iter().map(|e| e.eid).collect()
            }
            Plan::All(parts) => {
                let mut out: Option<HashSet<i64>> = None;
                for p in parts {
                    let got = self.plan_eids(es, p)?;
                    out = Some(match out {
                        None => got,
                        Some(o) => o.intersection(&got).copied().collect(),
                    });
                }
                out.unwrap_or_default()
            }
            Plan::Any(parts) => {
                let mut out = HashSet::new();
                for p in parts {
                    out.extend(self.plan_eids(es, p)?);
                }
                out
            }
            Plan::Link(link_type, direction) => {
                let q = LinkQuery {
                    link_types: Some(vec![link_type.clone()]),
                    latest: true,
                    ..Default::default()
                };
                self.link_events(es, &q, None)?
                    .into_iter()
                    .filter(|e| e.sort.is_some())
                    .map(|e| match direction {
                        Direction::Outbound => e.source,
                        Direction::Inbound => e.destination,
                    })
                    .collect()
            }
        })
    }

    /// Every entity of the store dictionary: `(interned key, ID)`.
    fn dictionary(&self) -> Result<Vec<(i64, String)>> {
        let mut stmt = self.conn.prepare_cached("SELECT eid, ext_id FROM entities")?;
        let rows = stmt.query_map([], |r| Ok((r.get(0)?, r.get(1)?)))?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    /// A page of the entities of `branch` whose final values match `filter`.
    /// See [`Filter`] for the semantics and [`FindOptions`] for paging.
    ///
    /// Candidates come from value and link history (every entity of the
    /// dictionary when the filter has no term to read them by). They are put
    /// in page order, those up to the cursor are skipped, and the rest are
    /// rolled up and checked a chunk at a time until the page is full.
    pub fn find(&self, branch: BranchId, filter: &Filter, options: FindOptions) -> Result<Find> {
        validate(filter)?;
        if options.limit == 0 {
            return Err(Error::Invalid("limit must be at least 1".into()));
        }
        let view = self.branch_view(branch)?;
        let es = entries(&view);
        let by_value = match &options.order {
            FindOrder::ValueAsc(k) => Some((k.clone(), false)),
            FindOrder::ValueDesc(k) => Some((k.clone(), true)),
            _ => None,
        };
        let full = match &by_value {
            Some((k, _)) => Filter::And(vec![Filter::NotNull(k.clone()), filter.clone()]),
            None => filter.clone(),
        };
        let plan = plan_of(&full);
        if by_value.is_none() && options.order == FindOrder::Insertion {
            let after = match &options.cursor {
                None => None,
                Some(c) => Some(
                    crate::store::lookup_entity(&self.conn, c)?
                        .ok_or_else(|| Error::Invalid(format!("unknown cursor entity {c:?}")))?,
                ),
            };
            let source = Source::Paged { after, done: false };
            return self.check(&view, &es, &full, plan.as_ref(), source, &options, &|_, id| id.to_owned());
        }
        let mut cands: Vec<(i64, String)> = match &plan {
            Some(p) => self.names(self.plan_eids(&es, p)?.into_iter())?.into_iter().collect(),
            None => self.dictionary()?,
        };

        // Page order, and each candidate's place in it.
        let mut pos: HashMap<i64, SqlValue> = HashMap::new();
        let before = |a: &(SqlValue, i64), b: &(SqlValue, i64), desc: bool| {
            let o = cmp_sql(&a.0, &b.0).then(a.1.cmp(&b.1));
            if desc {
                o.reverse()
            } else {
                o
            }
        };
        match &by_value {
            None if options.order == FindOrder::EntityId => cands.sort_by(|a, b| a.1.cmp(&b.1)),
            None => cands.sort_by_key(|c| c.0),
            Some((key, desc)) => {
                for batch in cands.chunks(2048) {
                    let eids: Vec<i64> = batch.iter().map(|c| c.0).collect();
                    for ((eid, _), c) in self.resolve_values(&view, &eids, Some(&[key.as_str()]))? {
                        if !c.data.is_null() {
                            pos.insert(eid, sql_value(&c.data));
                        }
                    }
                }
                cands.retain(|c| pos.contains_key(&c.0));
                cands.sort_by(|a, b| before(&(pos[&a.0].clone(), a.0), &(pos[&b.0].clone(), b.0), *desc));
            }
        }
        let start = match (&options.cursor, &by_value) {
            (None, _) => 0,
            (Some(c), Some((_, desc))) => {
                let (v, id) = parse_value_cursor(c)?;
                let eid = crate::store::lookup_entity(&self.conn, &id)?
                    .ok_or_else(|| Error::Invalid(format!("unknown cursor entity {id:?}")))?;
                let at = (v, eid);
                cands.partition_point(|x| before(&(pos[&x.0].clone(), x.0), &at, *desc).is_le())
            }
            (Some(c), None) if options.order == FindOrder::EntityId => cands.partition_point(|x| x.1.as_str() <= c.as_str()),
            (Some(c), None) => {
                let eid = crate::store::lookup_entity(&self.conn, c)?
                    .ok_or_else(|| Error::Invalid(format!("unknown cursor entity {c:?}")))?;
                cands.partition_point(|x| x.0 <= eid)
            }
        };
        let cursor_of = |eid: i64, id: &str| match &by_value {
            Some(_) => value_cursor(&pos[&eid], id),
            None => id.to_owned(),
        };
        cands.drain(..start);
        self.check(&view, &es, &full, plan.as_ref(), Source::Sorted(cands.into()), &options, &cursor_of)
    }

    /// The next candidates of a source, in page order: empty when none is left.
    fn next_candidates(&self, es: &[Entry], plan: Option<&Plan>, source: &mut Source, want: usize) -> Result<Vec<(i64, String)>> {
        match source {
            Source::Sorted(rest) => Ok(rest.drain(..want.min(rest.len())).collect()),
            Source::Paged { after, done } => loop {
                if *done {
                    return Ok(Vec::new());
                }
                let (eids, next) = match plan {
                    Some(p) => self.plan_page(es, p, *after, want)?,
                    None => self.dictionary_page(*after, want)?,
                };
                *done = next.is_none();
                *after = next;
                if !eids.is_empty() {
                    let names = self.names(eids.iter().copied())?;
                    return Ok(eids.into_iter().map(|e| (e, names[&e].clone())).collect());
                }
            },
        }
    }

    /// The candidates of a plan for the entities after `after`, by interned
    /// key, from value and link history in entity order; and where the next
    /// page starts (`None`: nothing is left). `And` reads only its most
    /// selective-looking part: the check applies the rest.
    fn plan_page(&self, es: &[Entry], plan: &Plan, after: Option<i64>, n: usize) -> Result<(Vec<i64>, Option<i64>)> {
        let (mut eids, next): (Vec<i64>, Option<i64>) = match plan {
            Plan::Term(key, cond) => {
                let q = ValueQuery {
                    keys: Some(vec![key.clone()]),
                    value: Some(cond.clone()),
                    latest: true,
                    ..Default::default()
                };
                let (events, next) = self.value_events_by_entity(es, &q, after, n)?;
                (events.into_iter().map(|e| e.eid).collect(), next)
            }
            Plan::Link(link_type, direction) => {
                let q = LinkQuery {
                    link_types: Some(vec![link_type.clone()]),
                    latest: true,
                    ..Default::default()
                };
                let (events, next) = self.link_events_by_entity(es, &q, *direction, after, n)?;
                let end = |e: &crate::history::LinkEvent| match direction {
                    Direction::Outbound => e.source,
                    Direction::Inbound => e.destination,
                };
                (events.iter().filter(|e| e.sort.is_some()).map(end).collect(), next)
            }
            Plan::All(parts) => match parts.iter().min_by_key(|p| p.rank()) {
                Some(p) => return self.plan_page(es, p, after, n),
                None => (Vec::new(), None),
            },
            Plan::Any(parts) => {
                let mut pages = Vec::new();
                for p in parts {
                    pages.push(self.plan_page(es, p, after, n)?);
                }
                let frontier = pages.iter().filter_map(|p| p.1).min();
                let eids = pages
                    .into_iter()
                    .flat_map(|p| p.0)
                    .filter(|e| frontier.is_none_or(|f| *e <= f))
                    .collect();
                (eids, frontier)
            }
        };
        eids.sort_unstable();
        eids.dedup();
        Ok((eids, next))
    }

    /// The entities of the store dictionary after `after`, by interned key.
    fn dictionary_page(&self, after: Option<i64>, n: usize) -> Result<(Vec<i64>, Option<i64>)> {
        let mut stmt = self
            .conn
            .prepare_cached("SELECT eid FROM entities WHERE eid > ?1 ORDER BY eid LIMIT ?2")?;
        let rows = stmt.query_map(rusqlite::params![after.unwrap_or(i64::MIN), n as i64], |r| r.get(0))?;
        let eids: Vec<i64> = rows.collect::<rusqlite::Result<_>>()?;
        let next = (eids.len() == n).then(|| eids.last().copied()).flatten();
        Ok((eids, next))
    }

    /// Rolls up and checks candidates a chunk at a time until the page is full.
    #[allow(clippy::too_many_arguments)]
    fn check(
        &self,
        view: &View,
        es: &[Entry],
        full: &Filter,
        plan: Option<&Plan>,
        mut source: Source,
        options: &FindOptions,
        cursor_of: &dyn Fn(i64, &str) -> String,
    ) -> Result<Find> {
        // Which links and keys the check needs.
        let mut pairs = BTreeSet::new();
        link_pairs(full, &mut pairs);
        let mut keys = BTreeSet::new();
        let all_keys = options.values || !keys_of(full, &mut keys);
        let keys: Vec<&str> = keys.iter().map(String::as_str).collect();

        let mut rows = Vec::new();
        let mut scanned = 0usize;
        loop {
            let want = (options.limit - rows.len()).clamp(64, 2048);
            let want = want.min(options.scan_limit.saturating_sub(scanned).max(1));
            let batch = self.next_candidates(es, plan, &mut source, want)?;
            if batch.is_empty() {
                return Ok(Find { rows, next: None, scanned });
            }
            scanned += batch.len();
            let eids: Vec<i64> = batch.iter().map(|c| c.0).collect();
            let rolled = self.resolve_values(view, &eids, (!all_keys).then_some(keys.as_slice()))?;
            let mut seen: HashSet<i64> = HashSet::new();
            let mut vals: HashMap<i64, BTreeMap<String, Value>> = HashMap::new();
            for ((eid, k), c) in rolled {
                seen.insert(eid);
                if !c.data.is_null() {
                    vals.entry(eid).or_default().insert(k, c.data);
                }
            }
            // With the whole dictionary as candidates, an entity must exist in
            // the view; an entity with values in the view does.
            let exists: HashSet<i64> = if plan.is_none() {
                let missing: Vec<i64> = eids.iter().copied().filter(|e| !all_keys || !seen.contains(e)).collect();
                let mut found = self.any_event(view, &missing)?;
                found.extend(seen);
                found
            } else {
                eids.iter().copied().collect()
            };
            let facts = if pairs.is_empty() {
                LinkFacts::new()
            } else {
                self.link_facts(view, &eids, &pairs)?
            };
            let empty = BTreeMap::new();
            for (eid, id) in &batch {
                if !exists.contains(eid) {
                    continue;
                }
                let v = vals.get(eid).unwrap_or(&empty);
                let linked = |t: &str, d: Direction| facts.contains(&(*eid, t.to_owned(), d));
                if !matches_linked(full, id, v, &linked) {
                    continue;
                }
                rows.push(FindRow {
                    id: id.clone(),
                    values: if options.values { v.clone() } else { BTreeMap::new() },
                });
                if rows.len() == options.limit {
                    return Ok(Find { rows, next: Some(cursor_of(*eid, id)), scanned });
                }
            }
            if source.exhausted() {
                return Ok(Find { rows, next: None, scanned });
            }
            if scanned >= options.scan_limit {
                let (eid, id) = batch.last().expect("not empty");
                return Ok(Find { rows, next: Some(cursor_of(*eid, id)), scanned });
            }
        }
    }
}

/// Where `find` gets its candidates: all of them, sorted in page order up
/// front; or a page at a time from history in entity order (insertion order).
enum Source {
    Sorted(std::collections::VecDeque<(i64, String)>),
    Paged { after: Option<i64>, done: bool },
}

impl Source {
    fn exhausted(&self) -> bool {
        match self {
            Source::Sorted(rest) => rest.is_empty(),
            Source::Paged { done, .. } => *done,
        }
    }
}

impl Plan {
    /// Which part of an `And` drives a paged find: exact matches first, then
    /// links, then the rest (which are checked row by row).
    fn rank(&self) -> u8 {
        match self {
            Plan::Term(_, Cond::Eq(_) | Cond::In(_)) => 0,
            Plan::Link(..) => 1,
            Plan::Any(_) => 2,
            Plan::Term(..) => 3,
            Plan::All(parts) => parts.iter().map(Plan::rank).min().unwrap_or(0),
        }
    }
}

/// `egdb_contains(text, needle, fold)`: 1 when `needle` is a byte substring
/// of `text`; with `fold`, ASCII letters of `text` are folded to lower case
/// first (`needle` must be lower case). The same result as
/// `instr(text, needle) > 0` and `instr(lower(text), needle) > 0`.
pub(crate) fn register_functions(conn: &rusqlite::Connection) -> rusqlite::Result<()> {
    use rusqlite::functions::FunctionFlags;
    use rusqlite::types::ValueRef;
    conn.create_scalar_function(
        "egdb_contains",
        3,
        FunctionFlags::SQLITE_UTF8
            | FunctionFlags::SQLITE_DETERMINISTIC
            | FunctionFlags::SQLITE_INNOCUOUS,
        |ctx| {
            let h = match ctx.get_raw(0) {
                ValueRef::Text(t) => t,
                _ => return Ok(false),
            };
            let n = match ctx.get_raw(1) {
                ValueRef::Text(t) => t,
                _ => return Ok(false),
            };
            let fold = matches!(ctx.get_raw(2), ValueRef::Integer(1));
            Ok(contains_bytes(h, n, fold))
        },
    )
}

fn contains_bytes(h: &[u8], n: &[u8], fold: bool) -> bool {
    let Some((&first, rest)) = n.split_first() else {
        return true;
    };
    if n.len() > h.len() {
        return false;
    }
    let last = h.len() - n.len();
    let mut i = 0;
    while i <= last {
        let c = if fold {
            h[i].to_ascii_lowercase()
        } else {
            h[i]
        };
        if c == first {
            let tail = &h[i + 1..i + n.len()];
            let ok = if fold {
                tail.iter()
                    .zip(rest)
                    .all(|(a, b)| a.to_ascii_lowercase() == *b)
            } else {
                tail == rest
            };
            if ok {
                return true;
            }
        }
        i += 1;
    }
    false
}

/// SQLite's order of stored values: numbers (by value) before text (by bytes).
pub(crate) fn cmp_sql(a: &SqlValue, b: &SqlValue) -> Ordering {
    use SqlValue::{Integer, Real, Text};
    let class = |v: &SqlValue| match v {
        SqlValue::Null => 0,
        Integer(_) | Real(_) => 1,
        Text(_) => 2,
        SqlValue::Blob(_) => 3,
    };
    match (a, b) {
        (Integer(x), Integer(y)) => x.cmp(y),
        (Real(x), Real(y)) => x.total_cmp(y),
        (Integer(x), Real(y)) => cmp_int_float(*x, *y),
        (Real(x), Integer(y)) => cmp_int_float(*y, *x).reverse(),
        (Text(x), Text(y)) => x.as_bytes().cmp(y.as_bytes()),
        _ => class(a).cmp(&class(b)),
    }
}

/// The opaque cursor of a value order: `[tag, value, id]`.
fn value_cursor(v: &SqlValue, id: &str) -> String {
    let (tag, val) = match v {
        SqlValue::Integer(i) => ("i", serde_json::Value::from(*i)),
        SqlValue::Real(f) => (
            "f",
            serde_json::Value::from(format!("{:016x}", f.to_bits())),
        ),
        SqlValue::Text(t) => ("t", serde_json::Value::from(t.as_str())),
        _ => ("n", serde_json::Value::Null),
    };
    serde_json::json!([tag, val, id]).to_string()
}

fn parse_value_cursor(c: &str) -> Result<(SqlValue, String)> {
    let bad = || Error::Invalid(format!("bad value-order cursor {c:?}"));
    let j: serde_json::Value = serde_json::from_str(c).map_err(|_| bad())?;
    let a = j.as_array().filter(|a| a.len() == 3).ok_or_else(bad)?;
    let id = a[2].as_str().ok_or_else(bad)?.to_owned();
    let v = match a[0].as_str().ok_or_else(bad)? {
        "i" => SqlValue::Integer(a[1].as_i64().ok_or_else(bad)?),
        "f" => SqlValue::Real(f64::from_bits(
            u64::from_str_radix(a[1].as_str().ok_or_else(bad)?, 16).map_err(|_| bad())?,
        )),
        "t" => SqlValue::Text(a[1].as_str().ok_or_else(bad)?.to_owned()),
        _ => return Err(bad()),
    };
    Ok((v, id))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn int_float_comparison_is_exact() {
        assert_eq!(cmp_int_float(1, 1.0), Ordering::Equal);
        assert_eq!(cmp_int_float(1, 1.5), Ordering::Less);
        assert_eq!(cmp_int_float(-1, -1.5), Ordering::Greater);
        assert_eq!(
            cmp_int_float(i64::MAX, 9.223372036854776e18),
            Ordering::Less
        );
        assert_eq!(
            cmp_int_float((1 << 53) + 1, (1u64 << 53) as f64),
            Ordering::Greater
        );
        assert_eq!(
            cmp_int_float(i64::MIN, -9.223372036854776e18),
            Ordering::Equal
        );
    }

    #[test]
    fn prefix_upper_bounds_every_extension() {
        assert_eq!(prefix_upper("ab").as_deref(), Some("ac"));
        assert_eq!(prefix_upper(""), None);
        assert_eq!(prefix_upper("a\u{10FFFF}").as_deref(), Some("b"));
        assert_eq!(prefix_upper("\u{D7FF}").as_deref(), Some("\u{E000}"));
    }
}
