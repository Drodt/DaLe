//! Parallel proof search: workers with their own pools and goals, sharing work on request.
//!
//! Each worker owns a [`TermPool`] and the open goals it works on, depth-first, exactly as the
//! sequential prover does, with its own [`MatchCache`]. The rules, the index and the cost model
//! are shared read-only. A worker without goals takes a *task* from a queue: an open goal with
//! its agenda and a pool to work in. A busy worker checks between steps (one atomic load) whether
//! some worker waits for work; if so, and it has at least two goals, it hands over its oldest
//! goal (the bottom of its stack: the largest piece of work it has not started). The goal's
//! sequent and agenda only refer to terms the two pools share after a [fork](TermPool::fork),
//! so nothing is matched again. The giver also [shares](MatchCache::share) its match cache: the
//! receiver's cache starts from it, read-only, and only matches the terms that are new to it.
//!
//! A worker records its steps in a *fragment*, a [`ProofTree`] rooted at the goal of its task;
//! the goals it hands over stay open there, marked with the task they went to. When the search
//! is over, the fragments are put together by replaying their steps in the order the sequential
//! prover applies them (depth-first, first branch first). The result is the tree of the
//! sequential prover, node for node, whatever the number of workers and however the goals
//! travelled between them: what the strategy chooses on a goal depends only on the goal's
//! sequent and agenda, and its depth.
//!
//! What can depend on timing: with a [step budget](crate::Config::max_steps) that runs out, or
//! [`stop_on_failure`](crate::Config::stop_on_failure), which goals were worked on before the
//! search stopped.

use std::collections::VecDeque;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Condvar, Mutex};

use dale_logic::{FrozenPool, NodeId, ProofTree, Sequent, TermPool, ViewId};

use crate::cache::{MatchCache, SharedMatches};
use crate::cost::CostModel;
use crate::hash::{FxMap, FxSet};
use crate::history::History;
use crate::prover::{Goal, Outcome, Shared, State};

/// An open goal handed to a worker.
struct Task {
    /// The task's number, and the number of the fragment the worker builds for it.
    id: usize,
    seq: Sequent,
    /// The depth of the goal in the whole proof.
    depth: u32,
    state: State,
    hist: History,
    /// The pool to work in: a fork of the pool of the worker that handed the goal over.
    pool: TermPool,
    /// The match cache of that worker at the fork.
    matches: Arc<SharedMatches>,
}

/// The steps a worker did for one task.
struct Fragment {
    id: usize,
    tree: ProofTree,
    pool: FrozenPool,
    /// The goals of `tree` handed over, with the task they went to.
    given: FxMap<NodeId, usize>,
    /// The goals of `tree` without candidates.
    stuck: FxSet<NodeId>,
}

/// The queue of tasks, and what termination needs.
struct Queue {
    tasks: VecDeque<Task>,
    /// Workers waiting for a task.
    waiting: usize,
    /// Workers with a task.
    busy: usize,
    /// Set once no task will come any more.
    done: bool,
}

/// What the workers share besides the rules.
struct Hub {
    queue: Mutex<Queue>,
    cv: Condvar,
    /// Waiting workers minus queued tasks: whether a busy worker should hand over a goal. Read
    /// without the lock between steps; written with it.
    hungry: AtomicUsize,
    /// Set when the search stops early: steps ran out, or a goal is stuck and
    /// `stop_on_failure` is on.
    stop: AtomicBool,
    out_of_steps: AtomicBool,
    steps: AtomicUsize,
    next_id: AtomicUsize,
}

impl Hub {
    fn set_hungry(&self, q: &Queue) {
        self.hungry
            .store(q.waiting.saturating_sub(q.tasks.len()), Ordering::Relaxed);
    }

    /// The next task for a worker, or `None` when the search is over. `finished`: the worker
    /// just finished a task.
    fn next(&self, finished: bool) -> Option<Task> {
        let mut q = self.queue.lock().unwrap();
        if finished {
            q.busy -= 1;
        }
        q.waiting += 1;
        loop {
            if !q.done
                && let Some(t) = q.tasks.pop_front()
            {
                q.waiting -= 1;
                q.busy += 1;
                self.set_hungry(&q);
                return Some(t);
            }
            if q.done || q.busy == 0 {
                // nobody works, so nobody can hand over a goal any more
                q.done = true;
                q.waiting -= 1;
                self.set_hungry(&q);
                self.cv.notify_all();
                return None;
            }
            self.set_hungry(&q);
            q = self.cv.wait(q).unwrap();
        }
    }

    /// Queues the task `make` builds if a worker waits for one that is not queued yet.
    fn give(&self, make: impl FnOnce() -> Task) {
        let mut q = self.queue.lock().unwrap();
        if q.done || q.waiting <= q.tasks.len() {
            return;
        }
        q.tasks.push_back(make());
        self.set_hungry(&q);
        self.cv.notify_one();
    }

    /// Stops the search: workers stop between steps, and queued tasks are not started.
    fn halt(&self) {
        self.stop.store(true, Ordering::Relaxed);
        let mut q = self.queue.lock().unwrap();
        q.done = true;
        self.cv.notify_all();
    }
}

/// The parallel search of [`prove`](crate::prove), with `sh.cfg.threads` workers.
pub(crate) fn prove<C: CostModel + Sync>(
    sh: &Shared<'_, C>,
    pool: &mut TermPool,
    root: Sequent,
) -> Outcome {
    let first = pool.fork();
    let mut cache = MatchCache::default();
    let state = sh.root_state(&first, &mut cache, &root);
    let task = Task {
        id: 0,
        seq: root,
        depth: 0,
        state,
        hist: History::default(),
        pool: first,
        matches: cache.share(),
    };
    let hub = Hub {
        queue: Mutex::new(Queue {
            tasks: VecDeque::from([task]),
            waiting: 0,
            busy: 0,
            done: false,
        }),
        cv: Condvar::new(),
        hungry: AtomicUsize::new(0),
        stop: AtomicBool::new(false),
        out_of_steps: AtomicBool::new(false),
        steps: AtomicUsize::new(0),
        next_id: AtomicUsize::new(1),
    };
    let mut frags: Vec<Fragment> = std::thread::scope(|s| {
        let workers: Vec<_> = (0..sh.cfg.threads)
            .map(|_| s.spawn(|| worker(sh, &hub)))
            .collect();
        workers
            .into_iter()
            .flat_map(|w| w.join().unwrap())
            .collect()
    });
    frags.sort_by_key(|f| f.id);
    assemble(frags, hub.out_of_steps.into_inner())
}

/// A worker: takes tasks until the search is over; returns its fragments.
fn worker<C: CostModel>(sh: &Shared<'_, C>, hub: &Hub) -> Vec<Fragment> {
    let mut cache = MatchCache::default();
    let mut frags = Vec::new();
    let mut finished = false;
    while let Some(task) = hub.next(finished) {
        frags.push(run(sh, hub, &mut cache, task));
        finished = true;
    }
    frags
}

/// Works on the goals of one task, depth-first, until none is left or the search stops.
fn run<C: CostModel>(
    sh: &Shared<'_, C>,
    hub: &Hub,
    cache: &mut MatchCache,
    task: Task,
) -> Fragment {
    let Task {
        id,
        seq,
        depth,
        state,
        hist,
        mut pool,
        matches,
    } = task;
    // the indices of the cache may mean other terms in this pool, those of `matches` do not
    cache.start(matches);
    let mut tree = ProofTree::new(seq);
    let mut stack = VecDeque::from([Goal {
        node: tree.root(),
        state,
        hist,
    }]);
    let (mut given, mut stuck) = (FxMap::default(), FxSet::default());
    let cfg = sh.cfg;
    while let Some(g) = stack.pop_back() {
        if hub.stop.load(Ordering::Relaxed) {
            break;
        }
        if hub.steps.load(Ordering::Relaxed) >= cfg.max_steps {
            hub.out_of_steps.store(true, Ordering::Relaxed);
            hub.halt();
            break;
        }
        let node = g.node;
        let Some(kids) = sh.step(&mut pool, cache, &mut tree, g, depth) else {
            stuck.insert(node);
            if cfg.stop_on_failure {
                hub.halt();
                break;
            }
            continue;
        };
        hub.steps.fetch_add(1, Ordering::Relaxed);
        stack.extend(kids.into_iter().rev());
        if stack.len() > 1 && hub.hungry.load(Ordering::Relaxed) > 0 {
            hub.give(|| {
                let g = stack.pop_front().unwrap();
                let to = hub.next_id.fetch_add(1, Ordering::Relaxed);
                given.insert(g.node, to);
                Task {
                    id: to,
                    seq: tree.sequent(g.node).clone(),
                    depth: depth + tree.node(g.node).depth(),
                    state: g.state,
                    hist: g.hist,
                    pool: pool.fork(),
                    matches: cache.share(),
                }
            });
        }
    }
    Fragment {
        id,
        tree,
        pool: pool.freeze(),
        given,
        stuck,
    }
}

/// Puts the fragments together ([`ProofTree::join`]), numbered as the sequential prover numbers
/// the nodes. `frags` is sorted by id; fragment 0 is the root's. A task that was queued but
/// never started has no fragment, and its goal stays open.
fn assemble(frags: Vec<Fragment>, out_of_steps: bool) -> Outcome {
    let pos: FxMap<usize, usize> = frags.iter().enumerate().map(|(i, f)| (f.id, i)).collect();
    let mut trees = Vec::with_capacity(frags.len());
    let mut links = Vec::with_capacity(frags.len());
    let mut stuck = Vec::with_capacity(frags.len());
    for f in frags {
        let mut t = f.tree;
        t.set_view(ViewId::ZERO, f.pool).expect("view 0 exists");
        trees.push(t);
        links.push(
            f.given
                .into_iter()
                .filter_map(|(g, to)| pos.get(&to).map(|&j| (g, j)))
                .collect::<Vec<_>>(),
        );
        stuck.push(f.stuck);
    }
    let (tree, ids) = ProofTree::join(trees, &links).expect("fragments of handed-over goals");
    let stuck: FxSet<NodeId> = stuck
        .iter()
        .zip(&ids)
        .flat_map(|(st, ids)| st.iter().filter_map(|n| ids[n.index()]))
        .collect();
    // the stuck goals in the order the sequential prover finds them: depth-first
    let mut found = Vec::new();
    if !stuck.is_empty() {
        let mut todo = vec![tree.root()];
        while let Some(n) = todo.pop() {
            match tree.step_of(n) {
                Some(s) => todo.extend(s.children().into_iter().rev()),
                None if stuck.contains(&n) => found.push(n),
                None => {}
            }
        }
    }
    Outcome {
        closed: tree.is_proof_closed(),
        steps: tree.num_steps(),
        tree,
        stuck: found,
        out_of_steps,
    }
}
