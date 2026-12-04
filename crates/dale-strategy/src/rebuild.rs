//! The candidates of a goal computed from scratch (step 2 of the strategy design). This is the
//! reference the incremental [`Agenda`](crate::Agenda) is checked against
//! ([`Config::check_agendas`](crate::Config::check_agendas)), and what the prover uses with
//! [`Config::incremental`](crate::Config::incremental) off.

use std::ops::ControlFlow;

use dale_logic::{
    Bindings, Find, PosInOccurrence, RuleId, Sequent, Side, SubtermWalk, match_no_find,
    match_sequent_at, match_term,
};

use crate::candidate::{Candidate, Env, side_ix};
use crate::cost::{Cost, CostCtx, CostModel};
use crate::history::History;

/// Every match of an automatic rule in `seq` whose cost is not [`Cost::TOP`], each once (for a
/// rule with free schema variables, the match without them: a base for instances); `hist` is
/// the goal's history, for volatile costs. `births`
/// gives, per side (`[antecedent, succedent]`) and position, the depth at which the formula entered
/// the sequent.
pub(crate) fn all_candidates<C: CostModel>(
    env: &Env<'_, C>,
    seq: &Sequent,
    births: &[Vec<u32>; 2],
    hist: &History,
) -> Vec<Candidate> {
    let mut ag: Vec<Candidate> = Vec::new();
    let mut bs: Vec<Option<Bindings>> = vec![None; env.rules.len()];
    let mut out = Vec::new();
    let mut walk = SubtermWalk::default();
    let add =
        |ag: &mut Vec<Candidate>, rule: RuleId, find: Option<PosInOccurrence>, b: &Bindings| {
            let r = &env.rules[rule as usize];
            let cost = env.costs.cost(&CostCtx {
                pool: env.pool,
                rule_id: rule,
                rule: r,
                seq,
                find: find.as_ref(),
                bindings: b,
                hist: env.costs.is_volatile(rule).then_some(hist),
            });
            if cost.is_top() {
                return;
            }
            let birth_of = |side: Side, i: usize| births[side_ix(side)][i];
            let mut birth = find.as_ref().map_or(0, |p| birth_of(p.side, p.index));
            for &(side, i) in b.matched() {
                birth = birth.max(birth_of(side, i as usize));
            }
            let key = cost + Cost(env.age_weight.saturating_mul(birth as i64));
            ag.push(Candidate {
                rule,
                find,
                bindings: b.clone(),
                cost,
                birth,
                key,
                instance: None,
            });
        };
    // one `Bindings` per rule, created when first needed and reused
    let take = |bs: &mut Vec<Option<Bindings>>, r: RuleId| -> Bindings {
        bs[r as usize]
            .take()
            .unwrap_or_else(|| Bindings::new(&env.rules[r as usize]))
    };
    for side in [Side::Antecedent, Side::Succedent] {
        for (i, &f) in seq.semisequent(side).iter().enumerate() {
            // sequent finds with a part on this side, focused on `f`
            env.index.sequent_candidates(env.pool, side, f, &mut out);
            for &r in &out {
                let rule = &env.rules[r as usize];
                // a find with parts on both sides is found from its antecedent formula
                if let Find::Sequent { ante: Some(_), .. } = rule.find()
                    && side == Side::Succedent
                {
                    continue;
                }
                let mut b = take(&mut bs, r);
                let _ = match_sequent_at(env.pool, rule, seq, side, i, &mut b, &mut |m| {
                    add(&mut ag, r, None, m);
                    ControlFlow::Continue(())
                });
                bs[r as usize] = Some(b);
            }
            // term finds at every subterm
            walk.walk(env.pool, f, |t, path| {
                env.index.candidates(env.pool, t, &mut out);
                for &r in &out {
                    let rule = &env.rules[r as usize];
                    let pos = PosInOccurrence::new(side, i, path.clone());
                    let mut b = take(&mut bs, r);
                    let _ = match_term(env.pool, rule, seq, t, &mut b, &mut |m| {
                        add(&mut ag, r, Some(pos.clone()), m);
                        ControlFlow::Continue(())
                    });
                    bs[r as usize] = Some(b);
                }
                true
            });
        }
    }
    // rules without find: those with `\assumes` (the plain ones, like `cut`, have free schema
    // variables and are not automatic)
    for &r in env.index.no_find() {
        let rule = &env.rules[r as usize];
        let mut b = take(&mut bs, r);
        let _ = match_no_find(env.pool, rule, seq, &mut b, &mut |m| {
            add(&mut ag, r, None, m);
            ControlFlow::Continue(())
        });
        bs[r as usize] = Some(b);
    }
    ag
}

/// The candidate to apply among `cands` (from [`all_candidates`]): the least by
/// [`Candidate::cmp_key`] of those that are not [open](Env::is_open); and the open ones, the bases
/// for instances.
pub(crate) fn best<C: CostModel>(
    env: &Env<'_, C>,
    cands: Vec<Candidate>,
) -> (Option<Candidate>, Vec<Candidate>) {
    let (open, closed): (Vec<_>, Vec<_>) = cands.into_iter().partition(|c| env.is_open(c.rule));
    (closed.into_iter().min_by(|a, b| a.cmp_key(b)), open)
}
