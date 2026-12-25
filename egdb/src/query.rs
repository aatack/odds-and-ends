//! The reads built on value events and link events: state (`values`,
//! `links`), `find`, `walk` and `prove`. Each takes a [`Scope`], so it runs on
//! any branch at any time.

use std::collections::{BTreeMap, HashMap, HashSet};

use crate::codec::encode_value;
use crate::error::Result;
use crate::events::{After, Entry, EventOrder, LinkQuery, Scope, ValueQuery};
use crate::store::Store;
use crate::types::{Direction, EventRef, Link, Value, TYPE_KEY};
use crate::view::{roll_up, Cand};

/// The links of one entity, by link type.
pub type LinksByType = BTreeMap<String, Vec<Link>>;

/// Which links to follow out of an entity, by its type: `(link type,
/// direction)` pairs. Rules under [`WILDCARD`] apply to every entity, typed
/// or not.
pub type Rules = BTreeMap<String, Vec<(String, Direction)>>;

pub const WILDCARD: &str = "*";

/// What `find` looks for: entities with an event setting one of the keys to
/// one of its options (any value when the options are empty).
#[derive(Clone, Debug, Default, PartialEq)]
pub struct FindQuery {
    pub values: BTreeMap<String, Vec<Value>>,
    pub authors: Option<Vec<String>>,
    /// Keep only entities whose current value of every key is one of its
    /// options (not null, when the options are empty).
    pub confirm: bool,
}

#[derive(Clone, Debug, PartialEq)]
pub struct FindPage {
    pub ids: Vec<String>,
    /// Pass back as `after` for the next page. `None`: nothing is left.
    pub next: Option<String>,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct WalkQuery {
    /// The first frontier, in order: unknown entities are left out.
    pub start: Vec<String>,
    pub links: Rules,
    /// The most entities expanded in one round.
    pub width: usize,
    /// The most rounds.
    pub depth: usize,
    /// Entities that are reached but not expanded.
    pub collapse: Vec<String>,
    /// The values returned for each reached entity: every key when `None`.
    pub keys: Option<Vec<String>>,
}

/// What a walk reached: the values of every reached entity (the start too),
/// and the links of every expanded entity for the types its rules follow.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct WalkResult {
    pub values: HashMap<String, BTreeMap<String, Value>>,
    pub links: HashMap<String, BTreeMap<(String, Direction), Vec<Link>>>,
}

fn rules_of<'a>(rules: &'a Rules, ty: Option<&Value>) -> impl Iterator<Item = &'a (String, Direction)> {
    let own = match ty {
        Some(Value::Text(t)) => rules.get(t.as_str()),
        _ => None,
    };
    own.into_iter().chain(rules.get(WILDCARD)).flatten()
}

impl Store {
    pub(crate) fn resolve_values(
        &self,
        es: &[Entry],
        eids: &[i64],
        keys: Option<&[String]>,
    ) -> Result<HashMap<(i64, String), Cand<Value>>> {
        if eids.is_empty() {
            return Ok(HashMap::new());
        }
        let q = ValueQuery { entities: Some(eids.to_vec()), keys: keys.map(<[String]>::to_vec), latest: true, ..Default::default() };
        let (events, _) = self.value_events(es, &q, EventOrder::Seq, After::Start, None)?;
        Ok(roll_up(
            events.into_iter().map(|e| ((e.eid, e.key), Cand { order: e.order, author: e.author, data: e.value })),
        ))
    }

    /// The live links of `eids` in one direction, of the given types: by
    /// asked-for entity, then link type, sorted by sort key then other ID.
    fn resolve_links(
        &self,
        es: &[Entry],
        eids: &[i64],
        direction: Direction,
        types: Option<&[String]>,
    ) -> Result<HashMap<i64, LinksByType>> {
        if eids.is_empty() {
            return Ok(HashMap::new());
        }
        let mut q = LinkQuery { link_types: types.map(<[String]>::to_vec), latest: true, ..Default::default() };
        match direction {
            Direction::Outbound => q.sources = Some(eids.to_vec()),
            Direction::Inbound => q.destinations = Some(eids.to_vec()),
        }
        let (events, _) = self.link_events(es, &q, EventOrder::Seq, After::Start, None)?;
        let rolled = roll_up(events.into_iter().map(|e| {
            let key = (e.source, e.destination, e.link_type.clone());
            (key, Cand { order: e.order, author: e.author.clone(), data: e })
        }));
        let mut out: HashMap<i64, LinksByType> = HashMap::new();
        for c in rolled.into_values() {
            let e = c.data;
            let Some(sort) = e.sort else { continue };
            let me = match direction {
                Direction::Outbound => e.source,
                Direction::Inbound => e.destination,
            };
            out.entry(me).or_default().entry(e.link_type.clone()).or_default().push(Link {
                source: e.source_id,
                destination: e.destination_id,
                link_type: e.link_type,
                sort,
                event: EventRef { branch: c.order.branch, seq: c.order.seq, timestamp: c.order.ts, author: c.author },
            });
        }
        for groups in out.values_mut() {
            for links in groups.values_mut() {
                links.sort_by(|a, b| {
                    a.sort.total_cmp(&b.sort).then_with(|| match direction {
                        Direction::Outbound => a.destination.cmp(&b.destination),
                        Direction::Inbound => a.source.cmp(&b.source),
                    })
                });
            }
        }
        Ok(out)
    }

    fn values_by_eid(&self, es: &[Entry], eids: &[i64], keys: Option<&[String]>) -> Result<HashMap<i64, BTreeMap<String, Value>>> {
        let mut out: HashMap<i64, BTreeMap<String, Value>> = HashMap::new();
        for ((eid, key), c) in self.resolve_values(es, eids, keys)? {
            if !c.data.is_null() {
                out.entry(eid).or_default().insert(key, c.data);
            }
        }
        Ok(out)
    }

    /// The current values of each entity (of `keys`, or all), nulls left out.
    /// Every asked-for ID is a key of the result.
    pub fn values(
        &self,
        scope: &Scope,
        entities: &[&str],
        keys: Option<&[String]>,
    ) -> Result<HashMap<String, BTreeMap<String, Value>>> {
        let es = self.scope_entries(scope)?;
        let names = self.lookup(entities)?;
        let eids: Vec<i64> = names.keys().copied().collect();
        let mut found = self.values_by_eid(&es, &eids, keys)?;
        Ok(entities
            .iter()
            .map(|e| {
                let vals = names.iter().find(|(_, n)| n == e).and_then(|(eid, _)| found.remove(eid));
                ((*e).to_owned(), vals.unwrap_or_default())
            })
            .collect())
    }

    /// One value of one entity: a thin helper over [`Store::values`].
    pub fn value(&self, scope: &Scope, entity: &str, key: &str) -> Result<Option<Value>> {
        Ok(self.values(scope, &[entity], Some(&[key.to_owned()]))?.remove(entity).and_then(|mut v| v.remove(key)))
    }

    /// The live links of each entity in one direction (of `link_types`, or
    /// all), by link type. Every asked-for ID is a key of the result.
    pub fn links(
        &self,
        scope: &Scope,
        entities: &[&str],
        direction: Direction,
        link_types: Option<&[String]>,
    ) -> Result<HashMap<String, LinksByType>> {
        let es = self.scope_entries(scope)?;
        let names = self.lookup(entities)?;
        let eids: Vec<i64> = names.keys().copied().collect();
        let mut found = self.resolve_links(&es, &eids, direction, link_types)?;
        Ok(entities
            .iter()
            .map(|e| {
                let links = names.iter().find(|(_, n)| n == e).and_then(|(eid, _)| found.remove(eid));
                ((*e).to_owned(), links.unwrap_or_default())
            })
            .collect())
    }

    /// A page of the entities that may match `query`, in entity order: those
    /// with an event (the newest of each range) setting one of the keys to one
    /// of its options. With `confirm`, only current matches of every key.
    pub fn find(&self, scope: &Scope, query: &FindQuery, after: Option<&str>, limit: usize) -> Result<FindPage> {
        let es = self.scope_entries(scope)?;
        let any_value = query.values.values().any(Vec::is_empty);
        let q = ValueQuery {
            keys: (!query.values.is_empty()).then(|| query.values.keys().cloned().collect()),
            values: (!query.values.is_empty() && !any_value)
                .then(|| query.values.values().flatten().map(|v| encode_value(v).1).collect()),
            authors: query.authors.clone(),
            latest: true,
            ..Default::default()
        };
        let after = match after {
            None => After::Start,
            Some(id) => match crate::store::lookup_entity(&self.conn, id)? {
                Some(eid) => After::Entity(eid),
                None => return Err(crate::Error::Invalid(format!("unknown cursor entity {id:?}"))),
            },
        };
        if limit == 0 {
            return Err(crate::Error::Invalid("limit must be at least 1".into()));
        }
        let (events, next) = self.value_events(&es, &q, EventOrder::Entity, after, Some(limit))?;
        let mut eids: Vec<i64> = events.iter().map(|e| e.eid).collect();
        eids.dedup();
        if query.confirm {
            let keys: Vec<String> = query.values.keys().cloned().collect();
            let vals = self.values_by_eid(&es, &eids, Some(&keys))?;
            eids.retain(|eid| {
                query.values.iter().all(|(k, options)| match vals.get(eid).and_then(|v| v.get(k)) {
                    Some(v) => options.is_empty() || options.contains(v),
                    None => false,
                })
            });
        }
        let names = self.names(eids.iter().copied().chain(match next {
            Some(After::Entity(e)) => Some(e),
            _ => None,
        }))?;
        Ok(FindPage {
            ids: eids.iter().map(|e| names[e].clone()).collect(),
            next: match next {
                Some(After::Entity(e)) => Some(names[&e].clone()),
                _ => None,
            },
        })
    }

    /// Follows `query.links` from the start, a level at a time, for at most
    /// `depth` levels, expanding at most `width` entities a level (in frontier
    /// order, then link order). Collapsed and already expanded entities are
    /// reached but not expanded.
    pub fn walk(&self, scope: &Scope, query: &WalkQuery) -> Result<WalkResult> {
        let es = self.scope_entries(scope)?;
        let refs: Vec<&str> = query.start.iter().map(String::as_str).collect();
        let by_name: HashMap<String, i64> = self.lookup(&refs)?.into_iter().map(|(k, v)| (v, k)).collect();
        let collapse: HashSet<i64> = self.eids_of(&Some(query.collapse.clone()))?.unwrap_or_default().into_iter().collect();
        let mut reached = Vec::new();
        let mut seen = HashSet::new();
        for id in &query.start {
            if let Some(&eid) = by_name.get(id) {
                if seen.insert(eid) {
                    reached.push(eid);
                }
            }
        }
        let mut frontier: Vec<i64> = reached.iter().copied().filter(|e| !collapse.contains(e)).take(query.width).collect();
        let type_key = [TYPE_KEY.to_owned()];
        let mut types = self.values_by_eid(&es, &frontier, Some(&type_key))?;
        let mut links: HashMap<i64, BTreeMap<(String, Direction), Vec<Link>>> = HashMap::new();
        for _ in 0..query.depth {
            let rules: Vec<(i64, Vec<(String, Direction)>)> = frontier
                .iter()
                .map(|&e| (e, rules_of(&query.links, types.get(&e).and_then(|v| v.get(TYPE_KEY))).cloned().collect::<Vec<_>>()))
                .filter(|(_, r)| !r.is_empty())
                .collect();
            if rules.is_empty() {
                break;
            }
            let mut read: HashMap<Direction, HashMap<i64, LinksByType>> = HashMap::new();
            for d in [Direction::Outbound, Direction::Inbound] {
                let eids: Vec<i64> = rules.iter().filter(|(_, r)| r.iter().any(|x| x.1 == d)).map(|x| x.0).collect();
                let mut ts: Vec<String> = rules.iter().flat_map(|(_, r)| r.iter().filter(|x| x.1 == d).map(|x| x.0.clone())).collect();
                ts.sort();
                ts.dedup();
                read.insert(d, self.resolve_links(&es, &eids, d, Some(&ts))?);
            }
            let mut next_ids: Vec<String> = Vec::new();
            for (e, r) in &rules {
                for (t, d) in r {
                    let group = read[d].get(e).and_then(|g| g.get(t)).cloned().unwrap_or_default();
                    for l in &group {
                        next_ids.push(match d {
                            Direction::Outbound => l.destination.clone(),
                            Direction::Inbound => l.source.clone(),
                        });
                    }
                    links.entry(*e).or_default().insert((t.clone(), *d), group);
                }
            }
            let refs: Vec<&str> = next_ids.iter().map(String::as_str).collect();
            let by_name: HashMap<String, i64> = self.lookup(&refs)?.into_iter().map(|(k, v)| (v, k)).collect();
            let mut fresh = Vec::new();
            for id in &next_ids {
                let eid = by_name[id];
                if seen.insert(eid) {
                    reached.push(eid);
                    if !collapse.contains(&eid) {
                        fresh.push(eid);
                    }
                }
            }
            frontier = fresh.into_iter().take(query.width).collect();
            types.extend(self.values_by_eid(&es, &frontier, Some(&type_key))?);
        }
        let mut vals = self.values_by_eid(&es, &reached, query.keys.as_deref())?;
        let names = self.names(reached.iter().copied())?;
        Ok(WalkResult {
            values: reached.iter().map(|e| (names[e].clone(), vals.remove(e).unwrap_or_default())).collect(),
            links: links.into_iter().map(|(e, g)| (names[&e].clone(), g)).collect(),
        })
    }

    /// A path from `start` to `target` that a walk with these rules (and no
    /// width limit) would follow, of at most `max_depth` links: searched from
    /// the target backwards, a level at a time.
    pub fn prove(&self, scope: &Scope, start: &str, target: &str, rules: &Rules, max_depth: usize) -> Result<Option<Vec<String>>> {
        if start == target {
            return Ok(Some(vec![start.to_owned()]));
        }
        let es = self.scope_entries(scope)?;
        let found = self.lookup(&[start, target])?;
        let by_name: HashMap<&str, i64> = found.iter().map(|(k, v)| (v.as_str(), *k)).collect();
        let (Some(&s), Some(&t)) = (by_name.get(start), by_name.get(target)) else {
            return Ok(None);
        };
        let pairs: Vec<&(String, Direction)> = rules.values().flatten().collect();
        let type_key = [TYPE_KEY.to_owned()];
        let mut toward: HashMap<i64, i64> = HashMap::new();
        let mut frontier = vec![t];
        for _ in 0..max_depth {
            // A step parent -> child along (link type, d) is a link the parent
            // follows; seen from the child it runs the other way.
            let mut cands: Vec<(i64, i64, String, Direction)> = Vec::new();
            let mut named: Vec<(i64, String, String, Direction)> = Vec::new();
            for d in [Direction::Outbound, Direction::Inbound] {
                let mut ts: Vec<String> = pairs.iter().filter(|p| p.1 == d).map(|p| p.0.clone()).collect();
                ts.sort();
                ts.dedup();
                if ts.is_empty() {
                    continue;
                }
                let back = match d {
                    Direction::Outbound => Direction::Inbound,
                    Direction::Inbound => Direction::Outbound,
                };
                for (child, groups) in self.resolve_links(&es, &frontier, back, Some(&ts))? {
                    for (ty, ls) in groups {
                        for l in ls {
                            let parent = match d {
                                Direction::Outbound => l.source,
                                Direction::Inbound => l.destination,
                            };
                            named.push((child, parent, ty.clone(), d));
                        }
                    }
                }
            }
            let refs: Vec<&str> = named.iter().map(|c| c.1.as_str()).collect();
            let ids: HashMap<String, i64> = self.lookup(&refs)?.into_iter().map(|(k, v)| (v, k)).collect();
            cands.extend(named.into_iter().map(|(c, p, ty, d)| (c, ids[&p], ty, d)));
            let parents: Vec<i64> = cands.iter().map(|c| c.1).filter(|p| *p != t && !toward.contains_key(p)).collect();
            let types = self.values_by_eid(&es, &parents, Some(&type_key))?;
            let mut next = Vec::new();
            for (child, parent, ty, d) in cands {
                if parent == t || toward.contains_key(&parent) {
                    continue;
                }
                if rules_of(rules, types.get(&parent).and_then(|v| v.get(TYPE_KEY))).any(|r| r.0 == ty && r.1 == d) {
                    toward.insert(parent, child);
                    next.push(parent);
                }
            }
            if toward.contains_key(&s) {
                let mut path = vec![s];
                while let Some(&c) = toward.get(path.last().expect("not empty")) {
                    path.push(c);
                }
                let names = self.names(path.iter().copied())?;
                return Ok(Some(path.iter().map(|e| names[e].clone()).collect()));
            }
            if next.is_empty() {
                break;
            }
            frontier = next;
        }
        Ok(None)
    }
}
