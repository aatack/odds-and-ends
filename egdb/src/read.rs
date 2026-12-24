//! The reads built on the two history functions (`history.rs`): each takes a
//! batch of entity IDs, resolves the branch's view once, loads the events of
//! the whole batch from value or link history, and rolls them up
//! (`view::roll_up`).

use std::collections::{BTreeMap, HashMap, HashSet};

use crate::error::Result;
use crate::history::{entries, LinkQuery, ValueQuery};
use crate::store::{branch_row, Store};
use crate::types::{BranchId, Direction, EventRef, Link, Value, TYPE_KEY};
use crate::view::{roll_up, Cand, View};

/// Links of one entity, grouped by the asked-for `(link type, direction)`.
pub type LinkGroups = BTreeMap<(String, Direction), Vec<Link>>;

impl Store {
    /// All values of each entity. Null (cleared) values are left out. Every
    /// asked-for ID is a key of the result; an unknown ID maps to no values.
    pub fn values(
        &self,
        branch: BranchId,
        entities: &[&str],
    ) -> Result<HashMap<String, BTreeMap<String, Value>>> {
        self.values_in(&self.branch_view(branch)?, entities)
    }

    /// [`Store::values`] on a view that the caller resolved.
    pub(crate) fn values_in(
        &self,
        view: &View,
        entities: &[&str],
    ) -> Result<HashMap<String, BTreeMap<String, Value>>> {
        let eids = self.lookup(entities)?;
        self.values_with(view, entities, &eids)
    }

    /// [`Store::values_in`] with the interned keys already looked up.
    pub(crate) fn values_with(
        &self,
        view: &View,
        entities: &[&str],
        eids: &HashMap<i64, String>,
    ) -> Result<HashMap<String, BTreeMap<String, Value>>> {
        let mut out: HashMap<String, BTreeMap<String, Value>> = entities
            .iter()
            .map(|e| ((*e).to_owned(), BTreeMap::new()))
            .collect();
        let keys: Vec<i64> = eids.keys().copied().collect();
        for ((eid, key), c) in self.resolve_values(view, &keys, None)? {
            if !c.data.is_null() {
                out.get_mut(&eids[&eid])
                    .expect("asked for")
                    .insert(key, c.data);
            }
        }
        Ok(out)
    }

    /// The non-null `type` value of each of `eids` on a resolved view, keyed
    /// by interned key. Entities with no type (or a null type) are absent.
    /// Counts its SQL for [`Store::prove`] stats.
    pub(crate) fn resolve_types(&self, view: &View, eids: &[i64]) -> Result<HashMap<i64, Value>> {
        if eids.is_empty() {
            return Ok(HashMap::new());
        }
        Ok(self
            .resolve_values(view, eids, Some(&[TYPE_KEY]))?
            .into_iter()
            .filter(|(_, c)| !c.data.is_null())
            .map(|((eid, _), c)| (eid, c.data))
            .collect())
    }

    /// One value of one entity: a thin helper. `None` when the key was never
    /// set or was cleared with null.
    pub fn value(&self, branch: BranchId, entity: &str, key: &str) -> Result<Option<Value>> {
        let (view, eids) = self.prepare(branch, &[entity])?;
        let keys: Vec<i64> = eids.keys().copied().collect();
        Ok(self
            .resolve_values(&view, &keys, Some(&[key]))?
            .into_values()
            .next()
            .map(|c| c.data)
            .filter(|v| !v.is_null()))
    }

    /// Live links of each entity, grouped by the asked-for
    /// `(link type, direction)` pairs. Every asked-for ID and pair is a key.
    ///
    /// The last event per `(source, destination, type)` wins. Removed links
    /// (NULL sort) are left out. Each group is sorted ascending by the stored
    /// sort key; ties sort by the other entity's ID.
    pub fn links(
        &self,
        branch: BranchId,
        entities: &[&str],
        groups: &[(&str, Direction)],
    ) -> Result<HashMap<String, LinkGroups>> {
        self.links_in(&self.branch_view(branch)?, entities, groups)
    }

    /// [`Store::links`] on a view that the caller resolved.
    pub(crate) fn links_in(
        &self,
        view: &View,
        entities: &[&str],
        groups: &[(&str, Direction)],
    ) -> Result<HashMap<String, LinkGroups>> {
        let eids = self.lookup(entities)?;
        self.links_with(view, entities, &eids, groups, None)
    }

    /// [`Store::links_in`] with the interned keys already looked up. `learn`
    /// collects the interned key of every other entity that the read saw.
    pub(crate) fn links_with(
        &self,
        view: &View,
        entities: &[&str],
        eids: &HashMap<i64, String>,
        groups: &[(&str, Direction)],
        mut learn: Option<&mut HashMap<String, i64>>,
    ) -> Result<HashMap<String, LinkGroups>> {
        let empty: LinkGroups = groups
            .iter()
            .map(|&(t, d)| ((t.to_owned(), d), Vec::new()))
            .collect();
        let mut out: HashMap<String, LinkGroups> = entities
            .iter()
            .map(|e| ((*e).to_owned(), empty.clone()))
            .collect();
        let keys: Vec<i64> = eids.keys().copied().collect();
        let mut found = Vec::new();
        for direction in [Direction::Outbound, Direction::Inbound] {
            let types: Vec<&str> = groups
                .iter()
                .filter(|g| g.1 == direction)
                .map(|g| g.0)
                .collect();
            if types.is_empty() || keys.is_empty() {
                continue;
            }
            for ((eid, ty, other_eid), c) in self.resolve_links(view, &keys, direction, &types)?
            {
                if let Some(l) = learn.as_deref_mut() {
                    l.insert(c.data.0.clone(), other_eid);
                }
                if c.data.1.is_some() {
                    found.push((direction, eid, ty, other_eid, c));
                }
            }
        }
        for (direction, eid, link_type, _, cand) in found {
            let me = eids[&eid].clone();
            let (other, sort) = cand.data;
            let sort = sort.expect("removed links filtered above");
            let (source, destination) = match direction {
                Direction::Outbound => (me.clone(), other),
                Direction::Inbound => (other, me.clone()),
            };
            out.get_mut(&me)
                .expect("asked for")
                .get_mut(&(link_type.clone(), direction))
                .expect("asked for")
                .push(Link {
                    source,
                    destination,
                    link_type,
                    sort,
                    event: EventRef {
                        branch: cand.order.branch,
                        seq: cand.order.seq,
                        timestamp: cand.order.ts,
                        author: cand.author,
                    },
                });
        }
        for groups in out.values_mut() {
            for ((_, direction), links) in groups.iter_mut() {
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

    /// Whether each entity exists on the branch: the view has any event that
    /// names it (a value, or a link at either end, in any state).
    pub fn exists(&self, branch: BranchId, entities: &[&str]) -> Result<HashMap<String, bool>> {
        let (view, eids) = self.prepare(branch, entities)?;
        let keys: Vec<i64> = eids.keys().copied().collect();
        let found = self.any_event(&view, &keys)?;
        Ok(entities
            .iter()
            .map(|e| {
                let hit = eids.iter().any(|(k, v)| v == e && found.contains(k));
                ((*e).to_owned(), hit)
            })
            .collect())
    }

    /// The view of a branch (resolved once per call) and the interned keys of
    /// the asked-for IDs. IDs never written anywhere in the store are absent.
    fn prepare(&self, branch: BranchId, entities: &[&str]) -> Result<(View, HashMap<i64, String>)> {
        Ok((self.branch_view(branch)?, self.lookup(entities)?))
    }

    /// The flattened view of a branch, resolved once (and cached).
    pub(crate) fn branch_view(&self, branch: BranchId) -> Result<View> {
        self.view(branch_row(&self.conn, branch)?.bid)
    }

    /// The interned keys of the IDs that the store knows.
    pub(crate) fn lookup(&self, entities: &[&str]) -> Result<HashMap<i64, String>> {
        let json = serde_json::to_string(entities).expect("strings serialise");
        let mut stmt = self.conn.prepare_cached(
            "SELECT eid, ext_id FROM entities WHERE ext_id IN (SELECT value FROM json_each(?1))",
        )?;
        let eids = stmt
            .query_map([json], |r| Ok((r.get(0)?, r.get(1)?)))?
            .collect::<rusqlite::Result<_>>()?;
        Ok(eids)
    }
}

/// `(asked-for entity, link type, other entity)`.
type LinkKey = (i64, String, i64);
/// The other entity's ID and the stored sort key (`None` = removed).
type LinkCand = Cand<(String, Option<f64>)>;

impl Store {
    /// The newest visible event per `(entity, key)` for a batch of entities:
    /// all keys, or only `keys`. Value history, rolled up.
    pub(crate) fn resolve_values(
        &self,
        view: &View,
        eids: &[i64],
        keys: Option<&[&str]>,
    ) -> Result<HashMap<(i64, String), Cand<Value>>> {
        if eids.is_empty() {
            return Ok(HashMap::new());
        }
        let q = ValueQuery {
            entities: Some(eids.to_vec()),
            keys: keys.map(|k| k.iter().map(|k| (*k).to_owned()).collect()),
            latest: true,
            ..Default::default()
        };
        let events = self.value_events(&entries(view), &q, None)?;
        Ok(roll_up(events.into_iter().map(|e| {
            ((e.eid, e.key), Cand { order: e.order, author: e.author, data: e.value })
        })))
    }

    /// The newest visible link event per `(entity, type, other entity)` for a
    /// batch of entities, in one direction. Link history, rolled up.
    pub(crate) fn resolve_links(
        &self,
        view: &View,
        eids: &[i64],
        direction: Direction,
        types: &[&str],
    ) -> Result<HashMap<LinkKey, LinkCand>> {
        let mut q = LinkQuery {
            link_types: Some(types.iter().map(|t| (*t).to_owned()).collect()),
            latest: true,
            ..Default::default()
        };
        match direction {
            Direction::Outbound => q.sources = Some(eids.to_vec()),
            Direction::Inbound => q.destinations = Some(eids.to_vec()),
        }
        let events = self.link_events(&entries(view), &q, None)?;
        Ok(roll_up(events.into_iter().map(|e| {
            let (me, other, other_id) = match direction {
                Direction::Outbound => (e.source, e.destination, e.destination_id),
                Direction::Inbound => (e.destination, e.source, e.source_id),
            };
            ((me, e.link_type, other), Cand { order: e.order, author: e.author, data: (other_id, e.sort) })
        })))
    }

    /// The entities of the batch that some event of the view names: a value,
    /// or a link at either end.
    pub(crate) fn any_event(&self, view: &View, eids: &[i64]) -> Result<HashSet<i64>> {
        let mut found = HashSet::new();
        if eids.is_empty() {
            return Ok(found);
        }
        let es = entries(view);
        let values = ValueQuery { entities: Some(eids.to_vec()), latest: true, ..Default::default() };
        found.extend(self.value_events(&es, &values, None)?.into_iter().map(|e| e.eid));
        for outbound in [true, false] {
            let missing: Vec<i64> = eids.iter().copied().filter(|e| !found.contains(e)).collect();
            if missing.is_empty() {
                break;
            }
            let q = if outbound {
                LinkQuery { sources: Some(missing), latest: true, ..Default::default() }
            } else {
                LinkQuery { destinations: Some(missing), latest: true, ..Default::default() }
            };
            for e in self.link_events(&es, &q, None)? {
                found.insert(if outbound { e.source } else { e.destination });
            }
        }
        Ok(found)
    }
}
