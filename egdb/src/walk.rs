//! `walk`: a depth-first reading of the graph from a starting path, one page
//! at a time: the next path is the first child, else the next sibling of the
//! deepest ancestor that has one; a page stops after a number of steps and
//! returns the path to resume from.
//!
//! A cache miss loads the missing entities plus a few layers of the entities
//! they link to, in batches, into a cache that lives for one walk.

use std::collections::{BTreeMap, HashMap, HashSet};

use crate::error::{Error, Result};
use crate::read::LinkGroups;
use crate::store::Store;
use crate::types::{BranchId, Direction, Link, Value, TYPE_KEY};
use crate::view::View;

/// Which links to follow out of an entity, keyed by that entity's `type`
/// value (the parent type). See [`Store::walk`] for the order of children. An
/// entity whose type has no entry (or that has no type) is visited, but
/// nothing is followed.
///
/// The key [`WILDCARD`] (`"*"`) holds rules for every typed entity: they
/// apply after the rules of the entity's own type (an entity of type `"*"`
/// gets them once).
///
/// For example, "from a system, follow outbound `contains` links to
/// requirements, then outbound `verified by` links to tests":
///
/// ```
/// # use std::collections::HashMap;
/// # use egdb::{Direction, Follow, FollowRule};
/// let follow: Follow = HashMap::from([(
///     "system".to_owned(),
///     vec![
///         FollowRule::new("contains", Direction::Outbound, "requirement"),
///         FollowRule::new("verified by", Direction::Outbound, "test"),
///     ],
/// )]);
/// ```
pub type Follow = HashMap<String, Vec<FollowRule>>;

/// One relationship that a walk follows out of an entity: links of
/// `link_type` in `direction`, to entities whose `type` value is
/// `child_type`. Linked entities of any other type are not reached by it.
/// A `child_type` of `None` is the wildcard: a child of any type.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct FollowRule {
    pub link_type: String,
    pub direction: Direction,
    pub child_type: Option<String>,
}

impl FollowRule {
    /// Follow links of `link_type` in `direction` to entities of `child_type`.
    pub fn new(
        link_type: impl Into<String>,
        direction: Direction,
        child_type: impl Into<String>,
    ) -> Self {
        Self {
            link_type: link_type.into(),
            direction,
            child_type: Some(child_type.into()),
        }
    }

    /// Follow links of `link_type` in `direction` to entities of any type.
    pub fn any(link_type: impl Into<String>, direction: Direction) -> Self {
        Self {
            link_type: link_type.into(),
            direction,
            child_type: None,
        }
    }

    /// Whether the rule accepts a child whose `type` text is `child`.
    pub fn accepts(&self, child: Option<&str>) -> bool {
        match &self.child_type {
            None => true,
            Some(c) => child == Some(c.as_str()),
        }
    }
}

/// The rules of a [`Walker`]: per parent type, `(link type, direction, child
/// type)`, where `None` accepts a child of any type.
pub(crate) type Rules = HashMap<String, Vec<(String, Direction, Option<String>)>>;

/// The follow key whose rules apply to every typed entity, after the rules
/// of its own type.
pub const WILDCARD: &str = "*";

/// The rules that an entity follows, by its `type` value: its own type's,
/// then the [`WILDCARD`] ones. `None` (an untyped entity) follows nothing; a
/// non-text type follows only the wildcard rules.
pub(crate) fn follow_rules<'a>(
    follow: &'a Follow,
    ty: Option<&Value>,
) -> impl Iterator<Item = &'a FollowRule> {
    let (own, wild) = match ty {
        None | Some(Value::Null) => (None, None),
        Some(Value::Text(t)) if t == WILDCARD => (None, follow.get(WILDCARD)),
        Some(Value::Text(t)) => (follow.get(t.as_str()), follow.get(WILDCARD)),
        Some(_) => (None, follow.get(WILDCARD)),
    };
    own.into_iter().flatten().chain(wild.into_iter().flatten())
}

/// A follow map as [`Walker`] rules, with the [`WILDCARD`] rules appended
/// to every type's own (and kept under [`WILDCARD`] for types with no
/// entry).
fn rules_of_follow(follow: &Follow) -> Rules {
    let convert = |rules: &[FollowRule]| -> Vec<(String, Direction, Option<String>)> {
        rules
            .iter()
            .map(|r| (r.link_type.clone(), r.direction, r.child_type.clone()))
            .collect()
    };
    let wild = follow.get(WILDCARD).map(|w| convert(w)).unwrap_or_default();
    follow
        .iter()
        .map(|(parent, rules)| {
            let mut rules = convert(rules);
            if parent != WILDCARD {
                rules.extend(wild.iter().cloned());
            }
            (parent.clone(), rules)
        })
        .collect()
}

/// What a walk knows of one entity: its ID and all its (non-null) values.
#[derive(Clone, Debug, PartialEq)]
pub struct WalkNode {
    pub id: String,
    pub values: BTreeMap<String, Value>,
}

/// The data of the entities on a walk's returned paths: the values of each,
/// and the links of the `(link type, direction)` pairs that its type follows.
/// Entities that the walk loaded but that are on no returned path (skipped by
/// `include`, or loaded by read-ahead) are left out.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct WalkCache {
    pub nodes: HashMap<String, WalkNode>,
    /// Links per entity, grouped by the followed `(link type, direction)`
    /// pairs, with the same filter and order as [`Store::links`]: every live
    /// link of the group, whatever the child's type, so that a group means
    /// the same as one from [`Store::links`]. An entity whose type follows
    /// nothing has no entry.
    pub links: HashMap<String, LinkGroups>,
}

/// Options of [`Store::walk`].
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct WalkOptions {
    /// Most nodes to visit on this page. Default 1000.
    pub steps: usize,
    pub read_ahead: ReadAhead,
    /// `Some(set)` turns on the global visited-set dedupe: an entity in the
    /// set is not visited again through any path. Pass back
    /// [`Walk::visited`] with [`Walk::next`] to resume. Default `None`.
    /// Only a forward walk can use it.
    pub visited: Option<HashSet<String>>,
    /// Which way the walk reads the tree. Default [`WalkDirection::Forward`].
    pub direction: WalkDirection,
    /// Also emit a node that `include` refuses when a node below it on the
    /// walk passes `include`, so that each match comes with the path to it
    /// (a tree search). [`Walk::matched`] tells the two apart. Default
    /// `false`.
    pub include_ancestors: bool,
}

/// The order in which [`Store::walk`] visits nodes.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum WalkDirection {
    /// Depth-first: a node, then its children, then its next sibling.
    #[default]
    Forward,
    /// The forward order read in reverse: the previous sibling's last
    /// descendant, else the parent. A backward walk from the path of a row
    /// gives the rows above it, nearest first.
    Backward,
}

impl Default for WalkOptions {
    fn default() -> Self {
        Self {
            steps: 1000,
            read_ahead: ReadAhead::default(),
            visited: None,
            direction: WalkDirection::Forward,
            include_ancestors: false,
        }
    }
}

/// One page of a walk.
#[derive(Clone, Debug, PartialEq)]
pub struct Walk {
    /// The paths of the nodes that `include` accepted, in visiting order.
    /// Each runs from the walk's first starting entity to the node; it is the
    /// row's identity, because one entity can be reached by many paths.
    pub paths: Vec<Vec<String>>,
    /// Per entry of [`Walk::paths`]: whether `include` accepted the node
    /// (`false`: it is there only as an ancestor of a match, with
    /// [`WalkOptions::include_ancestors`]).
    pub matched: Vec<bool>,
    /// The path of the next node to visit. Pass it back as the starting path
    /// to resume exactly here. `None` when the walk is exhausted.
    pub next: Option<Vec<String>>,
    /// The nodes visited on this page, emitted or not.
    pub steps: usize,
    /// Database load rounds on this page: one per read-ahead layer.
    pub loads: usize,
    /// The values and links of every entity on [`Walk::paths`].
    pub cache: WalkCache,
    /// The updated visited set, when [`WalkOptions::visited`] is set.
    pub visited: Option<HashSet<String>>,
}

/// How far a cache miss reads ahead.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ReadAhead {
    /// Layers of followed links to load below the missed entities.
    /// 0 loads only what was asked for.
    pub depth: usize,
    /// Most entities to load per read-ahead layer. Also capped by the steps
    /// left on the page.
    pub width: usize,
}

impl Default for ReadAhead {
    /// Two layers of 32 entities.
    fn default() -> Self {
        Self {
            depth: 2,
            width: 32,
        }
    }
}

/// The loading engine of a walk, shared with [`Store::prove`]'s forward
/// phase: the per-call cache of values and followed links, the child-type
/// checks, and the batched read-ahead ([`Walker::ensure`]/`load`). `prove`
/// reads [`Walker::nodes`], [`Walker::links`] and [`Walker::targets_of`]
/// after an [`Walker::ensure`], and runs its own traversal.
pub(crate) struct Walker<'a, D, I> {
    store: &'a Store,
    view: View,
    follow: Rules,
    read_ahead: ReadAhead,
    /// Read ahead from the end of each child list, not its start: a backward
    /// walk goes to the last children first.
    backward: bool,
    descend: D,
    include: I,
    /// Values of each loaded entity (its `type` included).
    pub(crate) nodes: HashMap<String, WalkNode>,
    /// Followed links of each loaded entity, grouped by `(link type, dir)`.
    pub(crate) links: HashMap<String, LinkGroups>,
    visited: Option<HashSet<String>>,
    /// Followed link targets per entity, in order, before path filtering.
    targets: HashMap<String, Vec<String>>,
    /// The `type` text of link targets that are not loaded, read to check a
    /// rule's child type (`None`: no text type).
    types: HashMap<String, Option<String>>,
    /// Children of each prefix of the current path, so that each predicate
    /// runs once per path. A stack, not a map: memory stays O(depth).
    stack_ids: Vec<String>,
    stack_kids: Vec<Option<Vec<String>>>,
    /// Database load rounds so far: one per read-ahead layer.
    pub(crate) loads: usize,
    /// Interned keys that this walk has seen, by entity ID.
    eid_of: HashMap<String, i64>,
}

impl<D, I> Walker<'_, D, I>
where
    D: FnMut(&[String], &WalkNode) -> bool,
    I: FnMut(&[String], &WalkNode) -> bool,
{
    /// Make sure `ids` are cached. A miss loads them, then up to
    /// `read_ahead.depth` layers of their followed targets.
    pub(crate) fn ensure(&mut self, ids: &[String], remaining: usize) -> Result<()> {
        let mut layer: Vec<String> = ids
            .iter()
            .filter(|id| !self.nodes.contains_key(*id))
            .cloned()
            .collect::<HashSet<_>>()
            .into_iter()
            .collect();
        layer.sort();
        let cap = self.read_ahead.width.min(remaining.max(1));
        for depth in 0..=self.read_ahead.depth {
            if layer.is_empty() {
                break;
            }
            self.load(&layer)?;
            if depth == self.read_ahead.depth {
                break;
            }
            let mut next = Vec::new();
            let mut seen = HashSet::new();
            'outer: for id in &layer {
                let targets = &self.targets[id];
                let ordered: Box<dyn Iterator<Item = &String>> = if self.backward {
                    Box::new(targets.iter().rev())
                } else {
                    Box::new(targets.iter())
                };
                for t in ordered {
                    if next.len() >= cap {
                        break 'outer;
                    }
                    if !self.nodes.contains_key(t) && seen.insert(t.clone()) {
                        next.push(t.clone());
                    }
                }
            }
            layer = next;
        }
        Ok(())
    }

    /// The followed targets of a loaded entity, in order, before path
    /// filtering (cycles, `descend`). Empty for an entity that is not loaded.
    pub(crate) fn targets_of(&self, id: &str) -> &[String] {
        self.targets.get(id).map_or(&[], Vec::as_slice)
    }

    /// One load round: values of `ids`, then their followed links, grouped by
    /// type so that each type reads only its own link pairs.
    fn load(&mut self, ids: &[String]) -> Result<()> {
        self.loads += 1;
        let refs: Vec<&str> = ids.iter().map(String::as_str).collect();
        // Interned keys: reuse the ones that earlier link reads showed; look
        // up only the rest, once for the whole batch.
        let mut eids: HashMap<i64, String> = HashMap::with_capacity(refs.len());
        let mut unknown: Vec<&str> = Vec::new();
        for id in &refs {
            match self.eid_of.get(*id) {
                Some(eid) => {
                    eids.insert(*eid, (*id).to_owned());
                }
                None => unknown.push(id),
            }
        }
        if !unknown.is_empty() {
            for (eid, ext) in self.store.lookup(&unknown)? {
                self.eid_of.insert(ext.clone(), eid);
                eids.insert(eid, ext);
            }
        }
        let mut values = self.store.values_with(&self.view, &refs, &eids)?;
        // Group by the followed pairs, not by type: types that follow the
        // same pairs share one batch read.
        let mut by_pairs: HashMap<Vec<(String, Direction)>, Vec<&str>> = HashMap::new();
        for id in &refs {
            let values = values.remove(*id).unwrap_or_default();
            if let Some(rules) = self.rules_of(&values) {
                let mut pairs: Vec<(String, Direction)> = Vec::new();
                for (t, d, _) in rules {
                    if !pairs.iter().any(|(pt, pd)| pt == t && pd == d) {
                        pairs.push((t.clone(), *d));
                    }
                }
                by_pairs.entry(pairs).or_default().push(id);
            }
            self.targets.insert((*id).to_owned(), Vec::new());
            self.nodes.insert(
                (*id).to_owned(),
                WalkNode {
                    id: (*id).to_owned(),
                    values,
                },
            );
        }
        let mut read: Vec<&str> = Vec::new();
        for (pairs, members) in by_pairs {
            let groups: Vec<(&str, Direction)> =
                pairs.iter().map(|(t, d)| (t.as_str(), *d)).collect();
            let mine: HashMap<i64, String> = eids
                .iter()
                .filter(|(_, ext)| members.contains(&ext.as_str()))
                .map(|(k, v)| (*k, v.clone()))
                .collect();
            let links = self.store.links_with(
                &self.view,
                &members,
                &mine,
                &groups,
                true,
                Some(&mut self.eid_of),
            )?;
            for id in members {
                self.links.insert(id.to_owned(), links[id].clone());
                read.push(id);
            }
        }
        self.read_child_types(&read)?;
        for id in read {
            let targets = self.followed(id);
            self.targets.insert(id.to_owned(), targets);
        }
        Ok(())
    }

    /// The rules that an entity with these values follows, by its type.
    fn rules_of(
        &self,
        values: &BTreeMap<String, Value>,
    ) -> Option<&Vec<(String, Direction, Option<String>)>> {
        match values.get(TYPE_KEY) {
            None | Some(Value::Null) => None,
            Some(Value::Text(t)) => self.follow.get(t).or_else(|| self.follow.get(WILDCARD)),
            Some(_) => self.follow.get(WILDCARD),
        }
    }

    /// The `type` text of an entity, from its loaded values or from
    /// [`Walker::read_child_types`].
    fn type_of(&self, id: &str) -> Option<&str> {
        match self.nodes.get(id) {
            Some(node) => match node.values.get(TYPE_KEY) {
                Some(Value::Text(t)) => Some(t),
                _ => None,
            },
            None => self.types.get(id).and_then(|t| t.as_deref()),
        }
    }

    /// Read, in one batch, the types of the link targets of `ids` that a rule
    /// with a child type needs and that are not known yet.
    fn read_child_types(&mut self, ids: &[&str]) -> Result<()> {
        let mut unknown: Vec<String> = Vec::new();
        for id in ids {
            let Some(rules) = self.rules_of(&self.nodes[*id].values) else {
                continue;
            };
            let groups = &self.links[*id];
            for (t, d, child) in rules {
                if child.is_none() {
                    continue;
                }
                for link in &groups[&(t.clone(), *d)] {
                    let other = other_end(link, *d);
                    if !self.nodes.contains_key(other) && !self.types.contains_key(other) {
                        unknown.push(other.clone());
                    }
                }
            }
        }
        if unknown.is_empty() {
            return Ok(());
        }
        unknown.sort();
        unknown.dedup();
        let mut eids: HashMap<i64, String> = HashMap::new();
        let mut lookup: Vec<&str> = Vec::new();
        for id in &unknown {
            match self.eid_of.get(id) {
                Some(eid) => {
                    eids.insert(*eid, id.clone());
                }
                None => lookup.push(id),
            }
        }
        if !lookup.is_empty() {
            for (eid, ext) in self.store.lookup(&lookup)? {
                self.eid_of.insert(ext.clone(), eid);
                eids.insert(eid, ext);
            }
        }
        let keys: Vec<i64> = eids.keys().copied().collect();
        let found = self.store.resolve_types(&self.view, &keys)?;
        for id in unknown {
            self.types.insert(id, None);
        }
        for (eid, value) in found {
            if let Value::Text(t) = value {
                self.types.insert(eids[&eid].clone(), Some(t));
            }
        }
        Ok(())
    }

    /// The targets of `id`'s rules: link group by link group, in the order
    /// that the rules first name each `(link type, direction)`, and in link
    /// order within a group. A link is followed when some rule of its group
    /// accepts the child's type. A target reached twice is kept once, at its
    /// first place.
    fn followed(&self, id: &str) -> Vec<String> {
        let mut out = Vec::new();
        let mut seen = HashSet::new();
        let Some(rules) = self.rules_of(&self.nodes[id].values) else {
            return out;
        };
        let groups = &self.links[id];
        let mut done: Vec<(&String, Direction)> = Vec::new();
        for (t, d, _) in rules {
            if done.contains(&(t, *d)) {
                continue;
            }
            done.push((t, *d));
            for link in &groups[&(t.clone(), *d)] {
                let other = other_end(link, *d);
                let accepted = rules.iter().any(|(rt, rd, child)| {
                    rt == t
                        && rd == d
                        && child
                            .as_deref()
                            .is_none_or(|c| self.type_of(other) == Some(c))
                });
                if accepted && seen.insert(other.clone()) {
                    out.push(other.clone());
                }
            }
        }
        out
    }

    /// The children of the node at the end of `path`: none when `descend`
    /// says no; never an entity already on the path (cycles).
    fn children_of(&mut self, path: &[String], remaining: usize) -> Result<Vec<String>> {
        let common = self
            .stack_ids
            .iter()
            .zip(path)
            .take_while(|(a, b)| a == b)
            .count();
        self.stack_ids.truncate(common);
        self.stack_kids.truncate(common);
        self.stack_ids.extend_from_slice(&path[common..]);
        self.stack_kids.resize(path.len(), None);
        if let Some(c) = &self.stack_kids[path.len() - 1] {
            return Ok(c.clone());
        }
        let id = path.last().expect("paths are not empty").clone();
        self.ensure(std::slice::from_ref(&id), remaining)?;
        let node = &self.nodes[&id];
        let kids = if (self.descend)(path, node) {
            self.targets[&id]
                .iter()
                .filter(|t| !path.contains(t))
                .cloned()
                .collect()
        } else {
            Vec::new()
        };
        // Load the new frontier as one batch, capped by
        // the steps left, so that each child is not a miss of its own.
        let take = kids.len().min(self.read_ahead.width.min(remaining.max(1)));
        if self.read_ahead.depth > 0 {
            let batch = if self.backward {
                &kids[kids.len() - take..]
            } else {
                &kids[..take]
            };
            self.ensure(batch, remaining)?;
        }
        self.stack_kids[path.len() - 1] = Some(kids.clone());
        Ok(kids)
    }

    /// Whether the visited-set dedupe skips this entity.
    fn seen(&self, id: &str) -> bool {
        self.visited.as_ref().is_some_and(|v| v.contains(id))
    }

    /// Whether a node below `path` on the walk passes `include`: the walk's
    /// own steps from `path` (cycles, `descend`, the visited set as the walk
    /// would grow it), until they leave `path`'s subtree. Subtrees found to
    /// hold no match go in `barren`, so that no later call scans them again.
    fn has_match_below(
        &mut self,
        path: &[String],
        remaining: usize,
        barren: &mut HashSet<Vec<String>>,
    ) -> Result<bool> {
        let saved = self.visited.clone();
        let mut at = path.to_vec();
        let found = loop {
            let next = self.step(&at, remaining)?;
            // The nodes on `at` that `next` leaves have no match below them.
            let common = next
                .as_ref()
                .map_or(0, |n| at.iter().zip(n).take_while(|(a, b)| a == b).count());
            for len in (common.max(path.len()) + 1..=at.len()).rev() {
                barren.insert(at[..len].to_vec());
            }
            match next {
                Some(n) if n.len() > path.len() && n.starts_with(path) => {
                    let id = n.last().expect("not empty");
                    if let Some(v) = &mut self.visited {
                        v.insert(id.clone());
                    }
                    self.ensure(std::slice::from_ref(id), remaining)?;
                    if (self.include)(&n, &self.nodes[id]) {
                        break true;
                    }
                    at = n;
                }
                _ => break false,
            }
        };
        if !found {
            barren.insert(path.to_vec());
        }
        self.visited = saved;
        Ok(found)
    }

    /// The next path in a depth-first reading, or `None`. Never climbs above
    /// `path[0]`.
    fn step(&mut self, path: &[String], remaining: usize) -> Result<Option<Vec<String>>> {
        let below = self.children_of(path, remaining)?;
        if let Some(first) = below.iter().find(|c| !self.seen(c)) {
            let mut next = path.to_vec();
            next.push(first.clone());
            return Ok(Some(next));
        }
        for i in (1..path.len()).rev() {
            let parent = &path[..i];
            let siblings = self.children_of(parent, remaining)?;
            if let Some(at) = siblings.iter().position(|s| *s == path[i]) {
                if let Some(sibling) = siblings[at + 1..].iter().find(|c| !self.seen(c)) {
                    let mut next = parent.to_vec();
                    next.push(sibling.clone());
                    return Ok(Some(next));
                }
            }
        }
        Ok(None)
    }

    /// The previous path in a depth-first reading, or `None` at `path[0]`:
    /// the last descendant of the previous sibling, else the parent. A path
    /// whose last ID is no longer a child of its parent goes to the parent.
    fn step_back(&mut self, path: &[String], remaining: usize) -> Result<Option<Vec<String>>> {
        let Some((last, parent)) = path.split_last() else {
            return Ok(None);
        };
        if parent.is_empty() {
            return Ok(None);
        }
        let siblings = self.children_of(parent, remaining)?;
        let previous = match siblings.iter().position(|s| s == last) {
            Some(at) if at > 0 => siblings[at - 1].clone(),
            _ => return Ok(Some(parent.to_vec())),
        };
        let mut at = parent.to_vec();
        at.push(previous);
        loop {
            let below = self.children_of(&at, remaining)?;
            match below.last() {
                Some(child) => at.push(child.clone()),
                None => return Ok(Some(at)),
            }
        }
    }
}

impl Store {
    /// Walk the graph depth-first from `start`, for at most `options.steps`
    /// nodes.
    ///
    /// - `start` is a path: its last ID is the first node to visit, and the
    ///   earlier IDs are its ancestors. A path of one ID walks that entity's
    ///   subtree. A longer path (for example a returned `next`) resumes in the
    ///   middle of the tree; the walk then goes on to the later siblings of
    ///   the start and of its ancestors, but never above `start[0]`.
    /// - `follow` maps the visited entity's `type` value to the rules to
    ///   follow: each is a link type, a direction and the child type. A rule
    ///   reaches only the linked entities whose `type` value is its child
    ///   type. Children come link group by link group, in the order that the
    ///   rules first name each `(link type, direction)`, and keep the group's
    ///   sort order: two rules on one group with different child types give
    ///   one list of children, in link order. A child reached twice is kept
    ///   once, at its first place. The rules under [`WILDCARD`] (`"*"`) apply
    ///   to every typed entity, after those of its own type.
    /// - Each visited node is a step, the start node too. `include` decides if
    ///   the node is emitted; a node that is not emitted still costs a step.
    ///   `descend` decides if the walk goes below the node. Both get the path
    ///   and the node's values (not its links), and run once per path. A
    ///   resumed walk also runs `descend` on the start's ancestors, to find
    ///   their later children.
    /// - With [`WalkOptions::include_ancestors`], a node that `include`
    ///   refuses is still emitted when a node below it on the walk passes
    ///   `include` ([`Walk::matched`] is `false` for it). The walk finds out
    ///   by reading ahead through the node's subtree, so a page may read past
    ///   its steps, and the predicates may run more than once for a path.
    ///   Each path is still emitted at most once; a resumed walk does not emit
    ///   the start's ancestors.
    /// - Links follow the archived filter of [`Store::links`]: entities with a
    ///   null type, or no type, are not reached through links.
    /// - An entity already on the current path is not visited again (cycles).
    ///   With [`WalkOptions::visited`], an entity visited before (on any path,
    ///   on this page or an earlier one) is skipped: it is not visited, not a
    ///   step, not emitted and not expanded. The start node is never skipped.
    ///
    /// Returns the paths of the emitted nodes, the [`WalkCache`] of the
    /// entities on them, and `next`: the path of the next node to
    /// visit, to pass back as `start` (with the returned `visited` set, if
    /// used). `None` when the walk is exhausted. With `steps == 0`, nothing
    /// is visited and `next` is `start`.
    ///
    /// With [`WalkDirection::Backward`], the walk visits the same nodes in the
    /// reverse order: from `start`, it goes to the last descendant of the
    /// previous sibling, else to the parent, and it ends after `start[0]`.
    /// The paths are in visiting order (nearest first). A backward walk cannot
    /// use a visited set (`Error::Invalid`).
    pub fn walk(
        &self,
        branch: BranchId,
        start: &[&str],
        follow: &Follow,
        descend: impl FnMut(&[String], &WalkNode) -> bool,
        include: impl FnMut(&[String], &WalkNode) -> bool,
        options: WalkOptions,
    ) -> Result<Walk> {
        let steps = options.steps;
        let backward = options.direction == WalkDirection::Backward;
        if backward && options.visited.is_some() {
            return Err(Error::Invalid(
                "a backward walk cannot use a visited set".into(),
            ));
        }
        let mut w = Walker {
            store: self,
            view: self.branch_view(branch)?,
            follow: rules_of_follow(follow),
            read_ahead: options.read_ahead,
            backward,
            descend,
            include,
            nodes: HashMap::new(),
            links: HashMap::new(),
            visited: options.visited,
            targets: HashMap::new(),
            types: HashMap::new(),
            stack_ids: Vec::new(),
            stack_kids: Vec::new(),
            loads: 0,
            eid_of: HashMap::new(),
        };
        let include_ancestors = options.include_ancestors;
        let mut paths = Vec::new();
        let mut matched = Vec::new();
        // With `include_ancestors`: paths known to have no match below them.
        let mut barren: HashSet<Vec<String>> = HashSet::new();
        let mut visited = 0;
        let mut path: Option<Vec<String>> = if start.is_empty() {
            None
        } else {
            Some(start.iter().map(|s| (*s).to_owned()).collect())
        };
        while let Some(p) = path {
            if visited == steps {
                path = Some(p);
                break;
            }
            let remaining = steps - visited;
            // The ancestors are needed to find later siblings.
            w.ensure(&p, remaining)?;
            visited += 1;
            let id = p.last().expect("not empty");
            if let Some(v) = &mut w.visited {
                v.insert(id.clone());
            }
            let hit = (w.include)(&p, &w.nodes[id]);
            let emit = hit
                || (include_ancestors
                    && !(1..=p.len()).any(|len| barren.contains(&p[..len]))
                    && w.has_match_below(&p, remaining - 1, &mut barren)?);
            path = if backward {
                w.step_back(&p, remaining - 1)?
            } else {
                w.step(&p, remaining - 1)?
            };
            if emit {
                paths.push(p);
                matched.push(hit);
            }
        }
        // Keep only the entities on the returned paths.
        let on_paths: HashSet<&String> = paths.iter().flatten().collect();
        let mut cache = WalkCache::default();
        for id in on_paths {
            if let Some(node) = w.nodes.remove(id) {
                cache.nodes.insert(id.clone(), node);
            }
            if let Some(links) = w.links.remove(id) {
                cache.links.insert(id.clone(), links);
            }
        }
        Ok(Walk {
            paths,
            matched,
            next: path,
            steps: visited,
            loads: w.loads,
            cache,
            visited: w.visited,
        })
    }

    /// A bare [`Walker`] for [`Store::prove`]: the walk's cache, read-ahead
    /// and child-type checks over `follow`, with no descend/include predicate
    /// and no visited set. `prove` calls [`Walker::ensure`] and reads
    /// [`Walker::nodes`], [`Walker::links`] and [`Walker::targets_of`], and
    /// runs the predicates in its own depth-first search.
    #[allow(clippy::type_complexity)]
    pub(crate) fn walk_loader<'a>(
        &'a self,
        view: View,
        follow: &Follow,
        read_ahead: ReadAhead,
    ) -> Walker<
        'a,
        impl FnMut(&[String], &WalkNode) -> bool,
        impl FnMut(&[String], &WalkNode) -> bool,
    > {
        Walker {
            store: self,
            view,
            follow: rules_of_follow(follow),
            read_ahead,
            backward: false,
            descend: |_: &[String], _: &WalkNode| true,
            include: |_: &[String], _: &WalkNode| true,
            nodes: HashMap::new(),
            links: HashMap::new(),
            visited: None,
            targets: HashMap::new(),
            types: HashMap::new(),
            stack_ids: Vec::new(),
            stack_kids: Vec::new(),
            loads: 0,
            eid_of: HashMap::new(),
        }
    }
}

/// The entity at the other end of `link`, seen from `direction`.
fn other_end(link: &Link, direction: Direction) -> &String {
    match direction {
        Direction::Outbound => &link.destination,
        Direction::Inbound => &link.source,
    }
}
