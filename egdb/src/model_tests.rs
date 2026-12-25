//! A randomised differential test. A naive in-memory model replays the events
//! by the rules of DESIGN.md. The real store must give the same answers.
//!
//! The model keeps every event of every branch forever (undo removes the
//! batch). It has no current and history tables, no SQL and no cache. A read
//! scans all events. It differs from the store in that way on purpose.
//!
//! Number of random cases: the environment variable `EGDB_DIFF_CASES`
//! (default 300). The seed of a failing case is in the panic message.
//!
//! Every third seed is history-heavy: half its ops rename one of three
//! entities (back to earlier names, the same name again, clears), a quarter
//! of its steps are bursts of 5 to 10 single renames of one entity with a
//! fork in the middle now and then (the fork must read the name as of
//! then from history while the parent renames on), it runs longer and it
//! compares every read every 6 steps. `EGDB_DIFF_STATS=1` prints counts.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::sync::atomic::{AtomicI64, Ordering};
use std::sync::Arc;

use crate::*;

const OPEN: i64 = i64::MAX;
const T0: Timestamp = 1_700_000_000_000;

#[derive(Clone, Debug)]
enum Kind {
    Val {
        ent: String,
        key: String,
        val: Value,
    },
    Lnk {
        src: String,
        dst: String,
        ty: String,
        sort: Option<f64>,
    },
}

#[derive(Clone, Debug)]
struct Ev {
    seq: i64,
    ts: i64,
    author: String,
    kind: Kind,
}

#[derive(Clone, Debug)]
struct MBranch {
    id: BranchId,
    events: Vec<Ev>,
    head: i64,
    last_ts: i64,
    /// (parent index, lo, hi); hi = OPEN for an open range. Deduped.
    parents: Vec<(usize, i64, i64)>,
    archived: bool,
}

#[derive(Clone, Debug)]
struct Batch {
    branch: usize,
    author: String,
    first: i64,
    last: i64,
    created: i64,
}

struct Model {
    bs: Vec<MBranch>,
    batches: Vec<Batch>,
    /// Every entity ID ever referenced by a write, on any branch: the store's
    /// append-only `entities` table, which `Store::prove` consults with
    /// `lookup`. It never shrinks, not even on undo.
    interned: HashSet<String>,
}

type Entry = (usize, i64, i64);
type Won = (usize, i64, usize, Ev);

fn dedupe(entries: Vec<Entry>) -> Vec<Entry> {
    let mut out: Vec<Entry> = Vec::new();
    for (b, lo, hi) in entries {
        if let Some(e) = out.iter_mut().find(|e| e.0 == b) {
            e.1 = e.1.min(lo);
            e.2 = e.2.max(hi);
        } else {
            out.push((b, lo, hi));
        }
    }
    out
}

/// What a read of a branch sees: layers from the bottom, each a branch and
/// the sequence ranges that the layer reads from it.
struct Layers(Vec<(usize, Vec<(i64, i64)>)>);

impl Model {
    fn expand(&self, b: usize, lo: i64, path: &mut Vec<usize>, out: &mut Vec<Entry>) {
        path.push(b);
        for &(p, plo, phi) in &self.bs[b].parents {
            if phi != OPEN || p == b {
                out.push((p, plo, phi));
            } else if !path.contains(&p) {
                self.expand(p, plo, path, out);
            }
        }
        path.pop();
        out.push((b, lo, OPEN));
    }

    /// The flat list of a branch, without its uncovered own events.
    fn flat(&self, b: usize) -> Vec<Entry> {
        let mut all = Vec::new();
        self.expand(b, 1, &mut Vec::new(), &mut all);
        all.pop();
        dedupe(all)
    }

    /// The own events of `b` that no entry of its flat list covers, as ranges.
    fn own_tail(&self, b: usize, flat: &[Entry]) -> Vec<(i64, i64)> {
        let mut cuts: Vec<(i64, i64)> = flat
            .iter()
            .filter(|e| e.0 == b)
            .map(|e| (e.1, e.2))
            .collect();
        cuts.sort();
        let mut out = Vec::new();
        let mut at = 1i64;
        for (lo, hi) in cuts {
            if lo > at {
                out.push((at, lo - 1));
            }
            if hi == OPEN {
                return out;
            }
            at = at.max(hi + 1);
        }
        out.push((at, OPEN));
        out
    }

    fn layers(&self, b: usize) -> Layers {
        let flat = self.flat(b);
        let tail = self.own_tail(b, &flat);
        let mut l: Vec<(usize, Vec<(i64, i64)>)> =
            flat.iter().map(|e| (e.0, vec![(e.1, e.2)])).collect();
        if !tail.is_empty() {
            l.push((b, tail));
        }
        Layers(l)
    }

    /// The frozen version of the view: every range capped at the head.
    fn frozen_view(&self, b: usize) -> Vec<Entry> {
        let mut out = Vec::new();
        for (br, ivs) in self.layers(b).0 {
            for (lo, hi) in ivs {
                let hi = hi.min(self.bs[br].head);
                if lo <= hi {
                    out.push((br, lo, hi));
                }
            }
        }
        out
    }

    fn set_parents(&mut self, b: usize, entries: Vec<Entry>) {
        self.bs[b].parents = dedupe(entries);
    }

    /// The winning events of a branch's view: by target, the one with the
    /// largest `(layer, seq)`.
    fn view(&self, b: usize) -> Winners {
        let mut vals: HashMap<(String, String), Won> = HashMap::new();
        let mut lnks: HashMap<(String, String, String), Won> = HashMap::new();
        for (layer, (br, ivs)) in self.layers(b).0.iter().enumerate() {
            for ev in &self.bs[*br].events {
                if !ivs.iter().any(|&(lo, hi)| ev.seq >= lo && ev.seq <= hi) {
                    continue;
                }
                let better = |old: &Won| (layer, ev.seq) > (old.0, old.1);
                match &ev.kind {
                    Kind::Val { ent, key, .. } => {
                        let k = (ent.clone(), key.clone());
                        if vals.get(&k).is_none_or(better) {
                            vals.insert(k, (layer, ev.seq, *br, ev.clone()));
                        }
                    }
                    Kind::Lnk { src, dst, ty, .. } => {
                        let k = (src.clone(), ty.clone(), dst.clone());
                        if lnks.get(&k).is_none_or(better) {
                            lnks.insert(k, (layer, ev.seq, *br, ev.clone()));
                        }
                    }
                }
            }
        }
        Winners { vals, lnks }
    }
}

struct Winners {
    vals: HashMap<(String, String), Won>,
    lnks: HashMap<(String, String, String), Won>,
}

impl Winners {
    fn values(&self, ent: &str) -> BTreeMap<String, Value> {
        self.vals
            .iter()
            .filter(|((e, _), (_, _, _, ev))| {
                e == ent && matches!(&ev.kind, Kind::Val { val, .. } if !val.is_null())
            })
            .map(|((_, k), (_, _, _, ev))| match &ev.kind {
                Kind::Val { val, .. } => (k.clone(), val.clone()),
                _ => unreachable!(),
            })
            .collect()
    }

    fn links(&self, m: &Model, ent: &str, ty: &str, dir: Direction) -> Vec<Link> {
        let mut out: Vec<Link> = Vec::new();
        for ((s, t, d), (_, seq, br, ev)) in &self.lnks {
            if t != ty {
                continue;
            }
            let me = match dir {
                Direction::Outbound => s,
                Direction::Inbound => d,
            };
            let Kind::Lnk {
                sort: Some(sort), ..
            } = &ev.kind
            else {
                continue;
            };
            if me != ent {
                continue;
            }
            out.push(Link {
                source: s.clone(),
                destination: d.clone(),
                link_type: t.clone(),
                sort: *sort,
                event: EventRef {
                    branch: m.bs[*br].id,
                    seq: *seq,
                    timestamp: ev.ts,
                    author: ev.author.clone(),
                },
            });
        }
        out.sort_by(|a, b| {
            a.sort.total_cmp(&b.sort).then_with(|| match dir {
                Direction::Outbound => a.destination.cmp(&b.destination),
                Direction::Inbound => a.source.cmp(&b.source),
            })
        });
        out
    }
}

// --- the model's writes and undo ------------------------------------------

impl Model {
    fn write(&mut self, b: usize, author: &str, ops: &[Op], now: i64) -> Option<(i64, i64)> {
        if self.bs[b].archived {
            return None;
        }
        for op in ops {
            match op {
                Op::SetValue { entity, .. } => {
                    self.interned.insert(entity.clone());
                }
                Op::Link {
                    source,
                    destination,
                    ..
                } => {
                    self.interned.insert(source.clone());
                    self.interned.insert(destination.clone());
                }
            }
        }
        let br = &mut self.bs[b];
        let ts = now.max(br.last_ts);
        let first = br.head + 1;
        for op in ops {
            br.head += 1;
            let kind = match op {
                Op::SetValue { entity, key, value } => Kind::Val {
                    ent: entity.clone(),
                    key: key.clone(),
                    val: value.clone(),
                },
                Op::Link {
                    source,
                    destination,
                    link_type,
                    sort,
                } => Kind::Lnk {
                    src: source.clone(),
                    dst: destination.clone(),
                    ty: link_type.clone(),
                    sort: match sort {
                        SortOrder::Timestamp => Some(ts as f64),
                        SortOrder::Explicit(f) => Some(*f),
                        SortOrder::Removed => None,
                    },
                },
            };
            br.events.push(Ev {
                seq: br.head,
                ts,
                author: author.to_owned(),
                kind,
            });
        }
        br.last_ts = ts;
        let last = br.head;
        self.batches.push(Batch {
            branch: b,
            author: author.to_owned(),
            first,
            last,
            created: now,
        });
        Some((first, last))
    }

    fn target(kind: &Kind) -> (u8, String, String, String) {
        match kind {
            Kind::Val { ent, key, .. } => (0, ent.clone(), key.clone(), String::new()),
            Kind::Lnk { src, dst, ty, .. } => (1, src.clone(), ty.clone(), dst.clone()),
        }
    }

    /// `Err(true)` for a refusal, `Err(false)` for an archived branch.
    fn undo(&mut self, b: usize, author: &str, now: i64) -> Result<Option<UndoOutcome>, bool> {
        if self.bs[b].archived {
            return Err(false);
        }
        let Some(pos) = self
            .batches
            .iter()
            .enumerate()
            .filter(|(_, x)| x.branch == b && x.author == author && x.created >= now - 300_000)
            .max_by_key(|(_, x)| x.first)
            .map(|(i, _)| i)
        else {
            return Ok(None);
        };
        let Batch { first, last, .. } = self.batches[pos].clone();
        // A frozen range of another branch over the batch.
        for (i, o) in self.bs.iter().enumerate() {
            if i != b
                && o.parents
                    .iter()
                    .any(|&(p, lo, hi)| p == b && hi != OPEN && lo <= last && hi >= first)
            {
                return Err(true);
            }
        }
        let evs = &self.bs[b].events;
        let in_batch: Vec<&Ev> = evs
            .iter()
            .filter(|e| e.seq >= first && e.seq <= last)
            .collect();
        // A later event on the same target replaced one of the batch's events.
        for e in &in_batch {
            let t = Self::target(&e.kind);
            if evs
                .iter()
                .any(|x| x.seq > last && Self::target(&x.kind) == t)
            {
                return Err(true);
            }
        }
        // restored: targets of the batch that had an older event.
        let mut targets: Vec<_> = in_batch.iter().map(|e| Self::target(&e.kind)).collect();
        targets.sort();
        targets.dedup();
        let restored = targets
            .iter()
            .filter(|t| {
                evs.iter()
                    .any(|x| x.seq < first && &Self::target(&x.kind) == *t)
            })
            .count();
        let removed = in_batch.len();
        self.bs[b].events.retain(|e| e.seq < first || e.seq > last);
        self.batches.remove(pos);
        Ok(Some(UndoOutcome {
            removed: (first, last),
            events: removed,
            restored,
        }))
    }
}

// --- the random driver ---------------------------------------------------------

struct Rng(u64);
impl Rng {
    fn next(&mut self) -> u64 {
        let mut x = self.0;
        x ^= x << 13;
        x ^= x >> 7;
        x ^= x << 17;
        self.0 = x;
        x
    }
    fn below(&mut self, n: usize) -> usize {
        (self.next() % n as u64) as usize
    }
    fn chance(&mut self, num: u64, den: u64) -> bool {
        self.next() % den < num
    }
}

const ENTS: usize = 6;

thread_local! {
    /// This case is history-heavy (see the module docs).
    static HEAVY: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

fn heavy() -> bool {
    HEAVY.with(std::cell::Cell::get)
}

/// Counters for `EGDB_DIFF_STATS`.
mod stats {
    use std::sync::atomic::AtomicUsize;
    pub static CASES: AtomicUsize = AtomicUsize::new(0);
    pub static HEAVY_CASES: AtomicUsize = AtomicUsize::new(0);
    pub static RENAMES: AtomicUsize = AtomicUsize::new(0);
    pub static BURSTS: AtomicUsize = AtomicUsize::new(0);
    pub static BURST_FORKS: AtomicUsize = AtomicUsize::new(0);
    pub static FINDS: AtomicUsize = AtomicUsize::new(0);
    pub static FINDS_FROZEN: AtomicUsize = AtomicUsize::new(0);
    pub static FINDS_PAGED: AtomicUsize = AtomicUsize::new(0);
    pub static READS: AtomicUsize = AtomicUsize::new(0);
    pub static WALKS: AtomicUsize = AtomicUsize::new(0);
    pub static PROVES: AtomicUsize = AtomicUsize::new(0);
    pub static UNDOS: AtomicUsize = AtomicUsize::new(0);
    pub static MERGES: AtomicUsize = AtomicUsize::new(0);
    pub static MAX_RENAMES_ONE_ENTITY: AtomicUsize = AtomicUsize::new(0);
}

fn bump(c: &std::sync::atomic::AtomicUsize) {
    c.fetch_add(1, Ordering::Relaxed);
}

/// A title for a history-heavy rename: few distinct values, so names come
/// back, repeat and match a filter now and then; null clears it.
fn heavy_title(r: &mut Rng) -> Value {
    match r.below(8) {
        0 => Value::Null,
        1 => Value::Text("T1".into()),
        2 => Value::Text("x".into()),
        n => Value::Text(format!("t{}", n % 3)),
    }
}

struct Rig {
    store: Store,
    clock: Arc<AtomicI64>,
    m: Model,
    ids: Vec<BranchId>,
}

impl Rig {
    fn new() -> Self {
        let mut store = Store::open_in_memory().unwrap();
        let clock = Arc::new(AtomicI64::new(T0));
        let c = clock.clone();
        store.set_clock(move || c.load(Ordering::SeqCst));
        let main = store.create_branch(BranchId::generate(), &[]).unwrap();
        let m = Model {
            bs: vec![MBranch {
                id: main,
                events: vec![],
                head: 0,
                last_ts: 0,
                parents: vec![],
                archived: false,
            }],
            batches: vec![],
            interned: HashSet::new(),
        };
        Self {
            store,
            clock,
            m,
            ids: vec![main],
        }
    }

    fn now(&self) -> i64 {
        self.clock.load(Ordering::SeqCst)
    }

    fn add_branch(&mut self, id: BranchId, entries: Vec<Entry>) {
        self.ids.push(id);
        self.m.bs.push(MBranch {
            id,
            events: vec![],
            head: 0,
            last_ts: 0,
            parents: dedupe(entries),
            archived: false,
        });
    }

    fn pref(&self, e: Entry) -> ParentRef {
        ParentRef::new(
            self.ids[e.0],
            SeqRange::new(e.1, (e.2 != OPEN).then_some(e.2)),
        )
    }
}

fn ent(i: usize) -> String {
    format!("e{i}")
}

fn rand_op(r: &mut Rng) -> Op {
    if heavy() && r.chance(1, 2) {
        bump(&stats::RENAMES);
        return Op::set(ent(r.below(3)), "title", heavy_title(r));
    }
    let e = ent(r.below(ENTS));
    match r.below(8) {
        0 => Op::set(e, TYPE_KEY, if r.chance(1, 2) { "task" } else { "list" }),
        1 => Op::set(e, TYPE_KEY, "note"),
        2 => Op::clear(e, TYPE_KEY),
        3 => Op::set(e, "title", format!("t{}", r.below(5))),
        4 => {
            let v: Value = match r.below(5) {
                0 => Value::Int(r.below(7) as i64),
                1 => Value::Bool(r.chance(1, 2)),
                2 => Value::Null,
                3 => Value::Float(r.below(7) as f64 / 2.0),
                _ => Value::Text("x".into()),
            };
            Op::set(e, "priority", v)
        }
        _ => {
            let other = ent(r.below(ENTS));
            let ty = if r.chance(2, 3) { "child" } else { "ref" };
            let sort = match r.below(4) {
                0 => SortOrder::Timestamp,
                1 => SortOrder::Explicit(r.below(4) as f64),
                2 => SortOrder::Explicit(r.below(4) as f64 + 0.5),
                _ => SortOrder::Removed,
            };
            Op::link(e, other, ty, sort)
        }
    }
}

fn rand_range(r: &mut Rng, head: i64) -> (i64, i64) {
    let lo = if r.chance(1, 2) {
        1
    } else {
        1 + r.below(head.max(1) as usize) as i64
    };
    match r.below(3) {
        0 => (lo, OPEN),
        _ => (lo, lo + r.below(head.max(1) as usize + 1) as i64),
    }
}

fn step(rig: &mut Rig, r: &mut Rng, seed: u64, i: usize) {
    let n = rig.ids.len();
    let b = r.below(n);
    let ctx = format!("seed {seed} op {i}");
    rig.clock
        .fetch_add(1 + r.below(50) as i64, Ordering::SeqCst);
    let tr = std::env::var("EGDB_DIFF_TRACE").is_ok();
    if heavy() && r.chance(1, 4) {
        rename_burst(rig, r, b, &ctx, tr);
        return;
    }
    match r.below(20) {
        0..=8 => {
            let author = if r.chance(1, 2) { "a" } else { "b" };
            let ops: Vec<Op> = (0..1 + r.below(4)).map(|_| rand_op(r)).collect();
            if tr {
                eprintln!("{ctx}: write b{b} {author} @{} {ops:?}", rig.now());
            }
            let want = rig.m.write(b, author, &ops, rig.now());
            let got = rig.store.write(WriteBatch::new(rig.ids[b], author, ops));
            match (want, got) {
                (Some((f, l)), Ok(w)) => assert_eq!((f, l), (w.first_seq, w.last_seq), "{ctx}"),
                (None, Err(Error::BranchArchived(_))) => {}
                (w, g) => panic!("{ctx}: write {w:?} vs {g:?}"),
            }
        }
        9 if n < 6 => {
            let entries = rig.m.frozen_view(b);
            if tr {
                eprintln!("{ctx}: fork b{b} -> b{n} entries {entries:?}");
            }
            let id = rig.store.fork(rig.ids[b], BranchId::generate()).unwrap();
            rig.add_branch(id, entries);
        }
        10 if n < 6 => {
            let mut entries = Vec::new();
            for _ in 0..1 + r.below(3) {
                let p = r.below(n);
                let (lo, hi) = rand_range(r, rig.m.bs[p].head);
                entries.push((p, lo, hi));
            }
            let prefs: Vec<ParentRef> = entries.iter().map(|e| rig.pref(*e)).collect();
            if tr {
                eprintln!("{ctx}: create_branch b{n} parents {entries:?}");
            }
            let id = rig.store.create_branch(BranchId::generate(), &prefs).unwrap();
            rig.add_branch(id, entries);
        }
        11 => {
            let from = r.below(n);
            let (lo, hi) = rand_range(r, rig.m.bs[from].head);
            let mut parents = rig.m.bs[b].parents.clone();
            if tr {
                eprintln!("{ctx}: pull into b{b} from b{from} {lo}..{hi}");
            }
            parents.push((from, lo, hi));
            rig.store
                .pull(
                    rig.ids[b],
                    rig.ids[from],
                    SeqRange::new(lo, (hi != OPEN).then_some(hi)),
                )
                .unwrap();
            rig.m.set_parents(b, parents);
        }
        12 => {
            let from = r.below(n);
            // `merge` freezes what the branch's own parent list leaves uncovered
            // (not what the expanded list covers); see the audit notes.
            let flat = rig.m.bs[b].parents.clone();
            let tail: Vec<Entry> = rig
                .m
                .own_tail(b, &flat)
                .into_iter()
                .filter_map(|(lo, hi)| {
                    let hi = hi.min(rig.m.bs[b].head);
                    (lo <= hi).then_some((b, lo, hi))
                })
                .collect();
            let mut parents = rig.m.bs[b].parents.clone();
            parents.extend(tail);
            parents.extend(rig.m.frozen_view(from).into_iter().filter(|e| e.0 != b));
            if tr {
                eprintln!("{ctx}: merge into b{b} from b{from} -> parents {parents:?}");
            }
            rig.store.merge(rig.ids[b], rig.ids[from]).unwrap();
            bump(&stats::MERGES);
            rig.m.set_parents(b, parents);
        }
        13 => {
            let mut entries = Vec::new();
            for _ in 0..r.below(4) {
                let p = r.below(n);
                let (lo, hi) = rand_range(r, rig.m.bs[p].head);
                entries.push((p, lo, hi));
            }
            let prefs: Vec<ParentRef> = entries.iter().map(|e| rig.pref(*e)).collect();
            if tr {
                eprintln!("{ctx}: set_parents b{b} {entries:?}");
            }
            rig.store.set_parents(rig.ids[b], &prefs).unwrap();
            rig.m.set_parents(b, entries);
        }
        14 => {
            let e = ent(r.below(ENTS));
            if tr {
                eprintln!("{ctx}: clear type b{b} {e}");
            }
            let want = rig
                .m
                .write(b, "a", &[Op::clear(e.as_str(), TYPE_KEY)], rig.now());
            let got = rig.store.write(WriteBatch::new(
                rig.ids[b],
                "a",
                vec![Op::clear(&e, TYPE_KEY)],
            ));
            assert_eq!(want.is_some(), got.is_ok(), "{ctx}: clear type");
        }
        15..=16 => {
            let author = if r.chance(1, 2) { "a" } else { "b" };
            let want = rig.m.undo(b, author, rig.now());
            if tr {
                eprintln!("{ctx}: undo b{b} {author} @{} -> {want:?}", rig.now());
            }
            let got = rig.store.undo(rig.ids[b], author);
            bump(&stats::UNDOS);
            match (want, got) {
                (Ok(w), Ok(g)) => assert_eq!(w, g, "{ctx}: undo"),
                (Err(true), Err(Error::UndoRefused(_))) => {}
                (Err(false), Err(Error::BranchArchived(_))) => {}
                (w, g) => panic!("{ctx}: undo {w:?} vs {g:?}"),
            }
        }
        17 => {
            // Move the clock past the undo window now and then.
            rig.clock.fetch_add(
                if r.chance(1, 2) { 301_000 } else { 100_000 },
                Ordering::SeqCst,
            );
        }
        18 if r.chance(1, 4) => {
            let flag = !rig.m.bs[b].archived;
            rig.store.archive_branch(rig.ids[b], flag).unwrap();
            rig.m.bs[b].archived = flag;
        }
        _ => {}
    }
}

/// 5 to 10 single renames of one entity on branch `b`, each its own batch,
/// sometimes the same name twice; with a fork of `b` in the middle now and
/// then.
fn rename_burst(rig: &mut Rig, r: &mut Rng, b: usize, ctx: &str, tr: bool) {
    bump(&stats::BURSTS);
    let e = ent(r.below(3));
    let n = 5 + r.below(6);
    let fork_at = (rig.ids.len() < 6 && r.chance(1, 3)).then(|| 1 + r.below(n - 1));
    let mut last = heavy_title(r);
    let mut renames = 0;
    for i in 0..n {
        if fork_at == Some(i) {
            let entries = rig.m.frozen_view(b);
            if tr {
                eprintln!(
                    "{ctx}: burst fork b{b} -> b{} entries {entries:?}",
                    rig.ids.len()
                );
            }
            let id = rig.store.fork(rig.ids[b], BranchId::generate()).unwrap();
            rig.add_branch(id, entries);
            bump(&stats::BURST_FORKS);
        }
        rig.clock.fetch_add(1 + r.below(5) as i64, Ordering::SeqCst);
        if !r.chance(1, 4) {
            last = heavy_title(r); // else: the same name again
        }
        let ops = vec![Op::set(e.as_str(), "title", last.clone())];
        let author = if r.chance(1, 2) { "a" } else { "b" };
        if tr {
            eprintln!("{ctx}: burst write b{b} {author} @{} {ops:?}", rig.now());
        }
        let want = rig.m.write(b, author, &ops, rig.now());
        let got = rig.store.write(WriteBatch::new(rig.ids[b], author, ops));
        match (want, got) {
            (Some((f, l)), Ok(w)) => {
                assert_eq!((f, l), (w.first_seq, w.last_seq), "{ctx}");
                renames += 1;
            }
            (None, Err(Error::BranchArchived(_))) => {}
            (w, g) => panic!("{ctx}: burst write {w:?} vs {g:?}"),
        }
    }
    stats::RENAMES.fetch_add(renames, Ordering::Relaxed);
    stats::MAX_RENAMES_ONE_ENTITY.fetch_max(renames, Ordering::Relaxed);
}

// --- comparing reads ----------------------------------------------------------------

/// Some types share link types, some follow none, and the wildcard rules
/// apply to every entity, typed or not, after its own type's.
fn rules() -> Rules {
    let rule = |t: &str, d: Direction| (t.to_owned(), d);
    Rules::from([
        ("task".to_owned(), vec![rule("child", Direction::Outbound)]),
        ("list".to_owned(), vec![rule("ref", Direction::Outbound), rule("child", Direction::Outbound)]),
        ("note".to_owned(), vec![rule("child", Direction::Inbound), rule("ref", Direction::Outbound)]),
        (WILDCARD.to_owned(), vec![rule("ref", Direction::Inbound)]),
    ])
}

fn rules_for(rules: &Rules, values: &BTreeMap<String, Value>) -> Vec<(String, Direction)> {
    let own = match values.get(TYPE_KEY) {
        Some(Value::Text(t)) => rules.get(t).cloned().unwrap_or_default(),
        _ => vec![],
    };
    own.into_iter().chain(rules.get(WILDCARD).cloned().unwrap_or_default()).collect()
}

fn other_end(l: &Link, d: Direction) -> String {
    match d {
        Direction::Outbound => l.destination.clone(),
        Direction::Inbound => l.source.clone(),
    }
}

/// The model's frontier walk.
fn model_walk(m: &Model, w: &Winners, q: &WalkQuery) -> WalkResult {
    let mut reached = Vec::new();
    let mut seen = HashSet::new();
    for id in &q.start {
        if m.interned.contains(id) && seen.insert(id.clone()) {
            reached.push(id.clone());
        }
    }
    let mut frontier: Vec<String> = reached.iter().filter(|e| !q.collapse.contains(e)).take(q.width).cloned().collect();
    let mut links: HashMap<String, BTreeMap<(String, Direction), Vec<Link>>> = HashMap::new();
    for _ in 0..q.depth {
        let mut next = Vec::new();
        let mut any = false;
        for e in &frontier {
            for (t, d) in rules_for(&q.links, &w.values(e)) {
                any = true;
                let group = w.links(m, e, &t, d);
                next.extend(group.iter().map(|l| other_end(l, d)));
                links.entry(e.clone()).or_default().insert((t, d), group);
            }
        }
        if !any {
            break;
        }
        let mut fresh = Vec::new();
        for id in next {
            if seen.insert(id.clone()) {
                reached.push(id.clone());
                if !q.collapse.contains(&id) {
                    fresh.push(id);
                }
            }
        }
        frontier = fresh.into_iter().take(q.width).collect();
    }
    WalkResult { values: reached.iter().map(|e| (e.clone(), w.values(e))).collect(), links }
}

/// The model's shortest path from `start` to `target` along the rules.
fn model_distance(m: &Model, w: &Winners, start: &str, target: &str, rules: &Rules) -> Option<usize> {
    let mut seen = HashSet::from([start.to_owned()]);
    let mut level = vec![start.to_owned()];
    for depth in 0.. {
        if level.iter().any(|e| e == target) {
            return Some(depth);
        }
        let mut next = Vec::new();
        for e in &level {
            for (t, d) in rules_for(rules, &w.values(e)) {
                for l in w.links(m, e, &t, d) {
                    let o = other_end(&l, d);
                    if seen.insert(o.clone()) {
                        next.push(o);
                    }
                }
            }
        }
        if next.is_empty() {
            return None;
        }
        level = next;
    }
    None
}

fn compare_reads(rig: &Rig, ctx: &str) {
    bump(&stats::READS);
    let names: Vec<String> = (0..ENTS + 1).map(ent).collect(); // one never written
    let refs: Vec<&str> = names.iter().map(String::as_str).collect();
    for (b, id) in rig.ids.iter().enumerate() {
        let w = rig.m.view(b);
        let scope = Scope::branch(*id);
        let got = rig.store.values(&scope, &refs, None).unwrap();
        for e in &refs {
            assert_eq!(got[*e], w.values(e), "{ctx}: values of {e} on branch {b}");
            assert_eq!(rig.store.value(&scope, e, "title").unwrap(), w.values(e).get("title").cloned(), "{ctx}: value title");
        }
        for dir in [Direction::Outbound, Direction::Inbound] {
            let got = rig.store.links(&scope, &refs, dir, None).unwrap();
            for e in &refs {
                for ty in ["child", "ref"] {
                    let g = got[*e].get(ty).cloned().unwrap_or_default();
                    assert_eq!(g, w.links(&rig.m, e, ty, dir), "{ctx}: links {e} {ty} {dir:?} on {b}");
                }
            }
        }
    }
}

fn compare_walks(rig: &Rig, r: &mut Rng, ctx: &str) {
    bump(&stats::WALKS);
    for (b, id) in rig.ids.iter().enumerate() {
        let w = rig.m.view(b);
        let q = WalkQuery {
            start: (0..1 + r.below(3)).map(|_| prove_id(r)).collect(),
            links: rules(),
            width: 1 + r.below(4),
            depth: r.below(5),
            collapse: (0..r.below(3)).map(|_| ent(r.below(ENTS))).collect(),
            keys: None,
        };
        let got = rig.store.walk(&Scope::branch(*id), &q).unwrap();
        assert_eq!(got, model_walk(&rig.m, &w, &q), "{ctx}: walk {q:?} on {b}");
    }
}

// --- comparing proves ---------------------------------------------------------

/// A random entity ID: mostly `e0..e6`, occasionally an unknown id.
fn prove_id(r: &mut Rng) -> String {
    if r.chance(1, 12) {
        "ghost".to_owned()
    } else {
        ent(r.below(ENTS + 1))
    }
}

/// A proof is a path the rules allow, as short as the model's shortest.
fn compare_proves(rig: &Rig, r: &mut Rng, ctx: &str) {
    let rules = rules();
    for (b, id) in rig.ids.iter().enumerate() {
        let w = rig.m.view(b);
        for _ in 0..3 {
            bump(&stats::PROVES);
            let start = prove_id(r);
            let target = prove_id(r);
            let max_depth = r.below(6);
            let got = rig.store.prove(&Scope::branch(*id), &start, &target, &rules, max_depth).unwrap();
            let case = format!("{ctx}: prove {start} -> {target} depth {max_depth} on b{b}");
            let want = model_distance(&rig.m, &w, &start, &target, &rules).filter(|d| *d <= max_depth || start == target);
            match (got, want) {
                (None, None) => {}
                (Some(path), Some(d)) => {
                    assert_eq!(path.len(), d + 1, "{case}: {path:?} is not a shortest path");
                    assert_eq!((path.first().unwrap(), path.last().unwrap()), (&start, &target), "{case}");
                    for pair in path.windows(2) {
                        let ok = rules_for(&rules, &w.values(&pair[0]))
                            .iter()
                            .any(|(t, d)| w.links(&rig.m, &pair[0], t, *d).iter().any(|l| other_end(l, *d) == pair[1]));
                        assert!(ok, "{case}: step {pair:?} is not allowed");
                    }
                }
                (got, want) => panic!("{case}: got {got:?}, model distance {want:?}"),
            }
        }
    }
}

fn run_case(seed: u64) {
    run_case_inner(seed, false);
}

/// Run a few seeds with an identity write middleware registered. Identity
/// middleware changes nothing, so the store must still agree with the model
/// exactly. Used by `middleware_tests`.
pub(crate) fn run_with_identity_middleware() {
    for seed in 1..=8 {
        run_case_inner(seed, true);
    }
}

fn run_case_inner(seed: u64, identity_middleware: bool) {
    let mut r = Rng(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1);
    let mut rig = Rig::new();
    if identity_middleware {
        rig.store
            .add_middleware(|_: &WriteContext, _: &mut Vec<Op>| -> Result<()> { Ok(()) });
    }
    let heavy = matches!(seed % 3, 0);
    HEAVY.with(|h| h.set(heavy));
    bump(&stats::CASES);
    if heavy {
        bump(&stats::HEAVY_CASES);
    }
    let (ops, every) = if heavy {
        (30 + r.below(30), 6)
    } else {
        (10 + r.below(30), 12)
    };
    for i in 0..ops {
        step(&mut rig, &mut r, seed, i);
        if i % every == every - 1 {
            compare_reads(&rig, &format!("seed {seed} after op {i}"));
            compare_finds(&rig, &mut r, &format!("seed {seed} after op {i}"));
            if heavy {
                compare_walks(&rig, &mut r, &format!("seed {seed} after op {i}"));
                compare_proves(&rig, &mut r, &format!("seed {seed} after op {i}"));
            }
        }
    }
    let ctx = format!("seed {seed} final");
    compare_reads(&rig, &ctx);
    compare_walks(&rig, &mut r, &ctx);
    compare_proves(&rig, &mut r, &ctx);
    compare_finds(&rig, &mut r, &ctx);
}

#[test]
fn the_store_agrees_with_a_naive_model_on_random_histories() {
    let cases: u64 = std::env::var("EGDB_DIFF_CASES")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(300);
    let first: u64 = std::env::var("EGDB_DIFF_FIRST")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(1);
    for seed in first..first + cases {
        run_case(seed);
    }
    if std::env::var("EGDB_DIFF_STATS").is_ok() {
        let g = |c: &std::sync::atomic::AtomicUsize| c.load(Ordering::Relaxed);
        eprintln!(
            "diff stats: cases {} (history-heavy {}), title writes {}, rename bursts {} \
             (with a fork {}), most renames in one burst {}, read checks {}, walk checks {}, \
             prove comparisons {}, finds {} (on branches with a frozen range {}, with more than \
             one page {}), undos {}, merges {}",
            g(&stats::CASES),
            g(&stats::HEAVY_CASES),
            g(&stats::RENAMES),
            g(&stats::BURSTS),
            g(&stats::BURST_FORKS),
            g(&stats::MAX_RENAMES_ONE_ENTITY),
            g(&stats::READS),
            g(&stats::WALKS),
            g(&stats::PROVES),
            g(&stats::FINDS),
            g(&stats::FINDS_FROZEN),
            g(&stats::FINDS_PAGED),
            g(&stats::UNDOS),
            g(&stats::MERGES),
        );
    }
}

fn rand_value(r: &mut Rng) -> Value {
    match r.below(6) {
        0 => Value::Int(r.below(7) as i64),
        1 => Value::Float(r.below(7) as f64 / 2.0),
        2 => Value::Bool(r.chance(1, 2)),
        3 => Value::Text("note".into()),
        4 => Value::Text(format!("t{}", r.below(5))),
        _ => Value::Text("task".into()),
    }
}

/// `find` with `confirm` gives exactly the current matches, in entity order;
/// without it, at least those.
fn compare_finds(rig: &Rig, r: &mut Rng, ctx: &str) {
    let names: Vec<String> = (0..ENTS + 1).map(ent).collect();
    for (b, id) in rig.ids.iter().enumerate() {
        let w = rig.m.view(b);
        for _ in 0..2 {
            let mut values = BTreeMap::new();
            for _ in 0..1 + r.below(2) {
                let key = ["type", "title", "priority"][r.below(3)].to_owned();
                values.insert(key, (0..r.below(3)).map(|_| rand_value(r)).collect::<Vec<_>>());
            }
            let confirm = r.chance(1, 2);
            let query = FindQuery { values: values.clone(), authors: None, confirm };
            let want: HashSet<String> = names
                .iter()
                .filter(|e| {
                    let v = w.values(e);
                    values.iter().all(|(k, opts)| v.get(k).is_some_and(|x| opts.is_empty() || opts.contains(x)))
                })
                .cloned()
                .collect();
            let limit = [1, 2, 3, 1000][r.below(4)];
            bump(&stats::FINDS);
            let mut got: Vec<String> = Vec::new();
            let mut after: Option<String> = None;
            for page_no in 0..100 {
                if page_no == 1 {
                    bump(&stats::FINDS_PAGED);
                }
                let page = rig.store.find(&Scope::branch(*id), &query, after.as_deref(), limit).unwrap();
                got.extend(page.ids);
                after = page.next;
                if after.is_none() {
                    break;
                }
            }
            assert!(after.is_none(), "{ctx}: find did not end");
            let unique: HashSet<String> = got.iter().cloned().collect();
            assert_eq!(unique.len(), got.len(), "{ctx}: duplicate ids {got:?}");
            if confirm {
                assert_eq!(unique, want, "{ctx}: find {query:?} on {b}");
            } else {
                assert!(unique.is_superset(&want), "{ctx}: find {query:?} on {b}: {got:?} misses some of {want:?}");
            }
        }
    }
}
