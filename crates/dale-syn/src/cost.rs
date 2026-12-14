//! Compile-time knowledge about the cost language of `\rulesets`: the *stages* an expression can
//! live in (what information it needs) and the catalogue of builtin functions and guards.
//!
//! The stages mirror the locality scale of KeY's strategy features (`@StableCost`,
//! `@WeakStableCost`, volatile):
//!
//! | stage     | reads                                                      | KeY                |
//! |-----------|------------------------------------------------------------|--------------------|
//! | `taclet`  | the rule only (and constants)                              | rule-set binding   |
//! | `app`     | the application: instantiations, matched `\assumes`, find subterm | `@StableCost` |
//! | `formula` | additionally the whole find formula (ancestors, polarity)  | `@WeakStableCost`  |
//! | `sequent` | other formulas of the sequent                              | volatile           |
//! | `history` | the applied rules / the path to the node                   | volatile           |
//!
//! `taclet < app < formula` form a chain. `sequent` and `history` are independent flags on top of
//! it: they select which incremental structure the runtime has to maintain, so a cost that only
//! needs a per-node counter does not force an occurrence index of the sequent.
//!
//! Features that deal with programs / modalities are intentionally not part of the catalogue yet.

/// The information a cost expression needs.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Stage {
    pub level: Level,
    /// Reads other formulas of the sequent.
    pub sequent: bool,
    /// Reads the proof history (applied rules, path to the node).
    pub history: bool,
}

/// The chain part of a [`Stage`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Level {
    Taclet,
    App,
    Formula,
}

impl Stage {
    pub const TACLET: Stage = Stage::chain(Level::Taclet);
    pub const APP: Stage = Stage::chain(Level::App);
    pub const FORMULA: Stage = Stage::chain(Level::Formula);
    pub const SEQUENT: Stage = Stage {
        level: Level::Taclet,
        sequent: true,
        history: false,
    };
    pub const HISTORY: Stage = Stage {
        level: Level::Taclet,
        sequent: false,
        history: true,
    };

    const fn chain(level: Level) -> Stage {
        Stage {
            level,
            sequent: false,
            history: false,
        }
    }

    /// The least stage that is at least as informative as both arguments.
    pub fn join(self, other: Stage) -> Stage {
        Stage {
            level: self.level.max(other.level),
            sequent: self.sequent || other.sequent,
            history: self.history || other.history,
        }
    }

    /// `self` needs no more information than `other` provides.
    pub fn le(self, other: Stage) -> bool {
        self.level <= other.level
            && (!self.sequent || other.sequent)
            && (!self.history || other.history)
    }

    /// Volatile stages are never cached across strategy rounds.
    pub fn is_volatile(self) -> bool {
        self.sequent || self.history
    }

    /// The name used in `\stage(...)` assertions.
    pub fn parse(name: &str) -> Option<Stage> {
        Some(match name {
            "taclet" => Stage::TACLET,
            "app" => Stage::APP,
            "formula" => Stage::FORMULA,
            "sequent" => Stage::SEQUENT,
            "history" => Stage::HISTORY,
            _ => return None,
        })
    }
}

impl std::fmt::Display for Stage {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut parts: Vec<&str> = Vec::new();
        if self.level != Level::Taclet || (!self.sequent && !self.history) {
            parts.push(match self.level {
                Level::Taclet => "taclet",
                Level::App => "app",
                Level::Formula => "formula",
            });
        }
        if self.sequent {
            parts.push("sequent");
        }
        if self.history {
            parts.push("history");
        }
        f.write_str(&parts.join("+"))
    }
}

/// Types of the cost language.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Ty {
    Cost,
    Int,
    Float,
    Bool,
    /// A term (of any sort).
    Term,
    /// An operator, function or predicate.
    Op,
    Sort,
    /// A generator of terms, only allowed as the generator of a binder.
    Gen,
    /// A strategy option or one of its values (`\\options`).
    Option,
    /// Checked by the individual builtin.
    Any,
}

/// A builtin function or constant. `stage` is the information the builtin itself needs; the
/// stage of a call is the join of this and the stages of the arguments.
#[derive(Debug, Clone, Copy)]
pub struct Builtin {
    pub name: &'static str,
    pub params: &'static [Ty],
    /// The type of any number of further arguments after `params`, if the builtin takes them.
    pub rest: Option<Ty>,
    pub ret: Ty,
    pub stage: Stage,
}

const fn b(name: &'static str, params: &'static [Ty], ret: Ty, stage: Stage) -> Builtin {
    Builtin {
        name,
        params,
        rest: None,
        ret,
        stage,
    }
}

/// A builtin that takes any number of arguments of type `rest` after `params`.
const fn variadic(
    name: &'static str,
    params: &'static [Ty],
    rest: Ty,
    ret: Ty,
    stage: Stage,
) -> Builtin {
    Builtin {
        rest: Some(rest),
        ..b(name, params, ret, stage)
    }
}

/// The propositional connectives `not`, `and`, `or`, `imp`, `equiv`: the operators the builtins
/// that look at the propositional structure of a formula (`count_max_d_path`, ...) take, in this
/// order, since the logic does not fix them.
const CONNS: &[Ty] = &[Op, Op, Op, Op, Op];

/// The connectives `not`, `and`, `or`, `imp` that the cut position builtins
/// (`allowed_cut_position`, `cut_positions`) descend through, in this order.
const CUT_CONNS: &[Ty] = &[Op, Op, Op, Op];

/// A term and the operators `all`, `exists`, `eq`, `not`, `and`, `or` that
/// `eliminable_quantifier` looks at, in this order.
const QUANT: &[Ty] = &[Term, Op, Op, Op, Op, Op, Op];

/// A formula and the operators `all`, `exists`, `and`, `or` of `splittable_quantified`.
const SPLIT: &[Ty] = &[Term, Op, Op, Op, Op];

/// Two terms and the operators of [`QUANT`]: the literal and clause orders, which prefer
/// eliminable definitions (KeY's `LiteralsSmallerThanFeature`, `ClausesSmallerThanFeature`).
const QUANT2: &[Ty] = &[Term, Term, Op, Op, Op, Op, Op, Op];
/// `int_literals_smaller_than(a, b, all, exists, eq, not, and, or, leq, geq)`.
const QUANT2_INT: &[Ty] = &[Term, Term, Op, Op, Op, Op, Op, Op, Op, Op];

/// A formula and the operators `eq`, `leq`, `geq`, `and`, `or` that `root_bounds` looks at and
/// builds its result with, in this order.
const ROOT_BOUNDS: &[Ty] = &[Term, Op, Op, Op, Op, Op];

use Ty::{Any, Bool, Cost, Float, Gen, Int, Op, Term};

/// The builtin catalogue (without everything that deals with programs).
///
/// Builtins that depend on the logic take the operators they look at as arguments: `is_atom(t,
/// ops...)` (`t` is a formula built by none of the connectives `ops` and not by a quantifier),
/// `is_literal(t, not, ops...)` (an atom or the negation `not` of one) and
/// `count_max_d_path(not, and, or, imp, equiv)` (likewise `count_pos_d_path`, `pure_pos_d_path`).
/// `allowed_cut_position(not, and, or, imp)` and the generator `cut_positions(not, and, or, imp)`
/// describe the subformulas of the find formula reachable through the branching (beta)
/// connectives only, i.e. the positions where `cut_direct` splits the same way as `beta`. A
/// theory usually wraps them in `fn`s of its `\costs`.
///
/// The shape of normal forms: the generator `left_spine(t, op)` yields the operands of the
/// left-nested `op` chain `t` (`op(op(x1, x2), x3)` gives `x1, x2, x3`), so `all(x in
/// left_spine(t, or): is_literal(x, ..))` is KeY's `clause`; `operands(t, op)` yields the
/// operands of the `op` tree `t` in any nesting (KeY's `rec(op, ..)`); `matrix(t)` is `t` without its
/// leading unary binders (quantifiers), and `binder_prefix(t)` is how many there are. The quantifier analyses take the operators `all, exists,
/// eq, not, and, or`: `eliminable_quantifier(t, ..)` (KeY's `EliminableQuantifierTF`) and the
/// orders `literals_smaller_than(a, b, ..)` and `clauses_smaller_than(a, b, ..)`, which read the
/// position of the find (an equation defining a quantified variable there is bigger);
/// `int_literals_smaller_than(a, b, .., leq, geq)` and `int_clauses_smaller_than` are the same
/// with KeY's order of integer relations (`leq`, `geq` and equations of integers come after the
/// other literals and are ordered by their sides);
/// `splittable_quantified(f, all, exists, and, or)` is KeY's
/// `SplittableQuantifiedFormulaFeature`.
pub static BUILTINS: &[Builtin] = &[
    // The application: find, instantiations, matched \assumes
    b("find", &[], Term, Stage::APP),
    b("find_formula", &[], Term, Stage::FORMULA),
    b("assumes", &[Int], Term, Stage::APP),
    b("sub", &[Term, Int], Term, Stage::APP),
    b("inst", &[Term], Term, Stage::APP),
    b("is_instantiated", &[Term], Bool, Stage::APP),
    b("matched_assumes", &[], Bool, Stage::APP),
    b("different_replacewith_and_find", &[], Bool, Stage::APP),
    b("different_assumes_and_find", &[], Bool, Stage::FORMULA),
    b("find_depth", &[], Int, Stage::APP),
    b("find_at_top_level", &[], Bool, Stage::APP),
    b("find_in_antec", &[], Bool, Stage::APP),
    b("no_self_application", &[], Bool, Stage::APP),
    // The taclet
    b("branch_count", &[], Int, Stage::TACLET),
    // Term comparisons and predicates (pure functions of the terms)
    b("term_smaller_than", &[Term, Term], Bool, Stage::APP),
    b("atoms_smaller_than", &[Term, Term], Bool, Stage::APP),
    b("monomials_smaller_than", &[Term, Term], Bool, Stage::APP),
    b("literals_smaller_than", QUANT2, Bool, Stage::FORMULA),
    b("clauses_smaller_than", QUANT2, Bool, Stage::FORMULA),
    b(
        "int_literals_smaller_than",
        QUANT2_INT,
        Bool,
        Stage::FORMULA,
    ),
    b("int_clauses_smaller_than", QUANT2_INT, Bool, Stage::FORMULA),
    b("contains", &[Term, Term], Bool, Stage::APP),
    b("eq", &[Term, Term], Bool, Stage::APP),
    // The shapes of integer terms (KeY's `ArithTermFeatures`), over the `\arithmetic` and
    // `\numerals` triggers
    b("is_int", &[Term], Bool, Stage::APP),
    b("is_polynomial", &[Term], Bool, Stage::APP),
    b("is_monomial", &[Term], Bool, Stage::APP),
    b("is_int_atom", &[Term], Bool, Stage::APP),
    b("contains_product", &[Term], Bool, Stage::APP),
    b("is_int_literal", &[Term], Bool, Stage::APP),
    b("is_neg_literal", &[Term], Bool, Stage::APP),
    b("is_zero_literal", &[Term], Bool, Stage::APP),
    b("is_one_literal", &[Term], Bool, Stage::APP),
    b("monomial_reducible", &[Term, Term], Bool, Stage::APP),
    b("monomials_coprime", &[Term, Term], Bool, Stage::APP),
    b("product_within", &[Term, Term, Term], Bool, Stage::APP),
    b("product_is", &[Term, Term, Term], Bool, Stage::APP),
    b("is_root", &[Term, Term, Term, Op, Op], Bool, Stage::APP),
    // Term builders, only as the value of `instantiate t = value` (KeY's projections)
    b("equation", &[Term, Term, Op], Term, Stage::APP),
    b("root_bounds", ROOT_BOUNDS, Term, Stage::APP),
    b("coeff_gcd", &[Term, Term], Term, Stage::APP),
    b("divide_poly_down", &[Term, Term], Term, Stage::APP),
    b("divide_poly_up", &[Term, Term], Term, Stage::APP),
    b("monomial_column_op", &[Term, Term], Term, Stage::APP),
    b("reduce_monomials", &[Term, Term], Term, Stage::APP),
    b("poly_div_coeff", &[Term, Term, Op], Term, Stage::SEQUENT),
    variadic("poly_lt", &[Term, Term], Any, Bool, Stage::APP),
    variadic("poly_leq", &[Term, Term], Any, Bool, Stage::APP),
    variadic("poly_eq", &[Term, Term], Any, Bool, Stage::APP),
    variadic("is_literal", &[Term, Op], Op, Bool, Stage::APP),
    variadic("is_atom", &[Term], Op, Bool, Stage::APP),
    b("has_op", &[Term, Op], Bool, Stage::APP),
    b("contains_op", &[Term, Op], Bool, Stage::APP),
    b("matrix", &[Term], Term, Stage::APP),
    b("binder_prefix", &[Term], Int, Stage::APP),
    b("eliminable_quantifier", QUANT, Bool, Stage::APP),
    b("splittable_quantified", SPLIT, Bool, Stage::APP),
    // Arithmetic on costs
    b("scale", &[Cost, Float], Cost, Stage::TACLET),
    b("min", &[Cost, Cost], Cost, Stage::TACLET),
    b("max", &[Cost, Cost], Cost, Stage::TACLET),
    b("abs", &[Cost], Cost, Stage::TACLET),
    // The position of the find term in its formula
    b("directly_below_op_at_idx", &[Op, Int], Bool, Stage::FORMULA),
    b("find_rightish", &[Op, Op], Int, Stage::FORMULA),
    b("subsumed_modulus", &[Term, Op], Bool, Stage::FORMULA),
    b("is_below", &[Any], Bool, Stage::FORMULA),
    b("not_below_quantifier", &[], Bool, Stage::FORMULA),
    b("below_binder", &[], Bool, Stage::FORMULA),
    b("prefix_restriction", &[Any], Bool, Stage::FORMULA),
    b("count_max_d_path", CONNS, Int, Stage::FORMULA),
    b("count_pos_d_path", CONNS, Int, Stage::FORMULA),
    b("pure_pos_d_path", CONNS, Bool, Stage::FORMULA),
    b("allowed_cut_position", CUT_CONNS, Bool, Stage::FORMULA),
    // The sequent
    b("count_occurrences", &[Term], Int, Stage::SEQUENT),
    b("predict_instance", &[Term, Term], Int, Stage::SEQUENT),
    b(
        "polarity_occurrences",
        &[Term, Op, Op, Op, Op, Op],
        Int,
        Stage::SEQUENT,
    ),
    // The proof history
    b("introduced_symbol_by", &[Any], Bool, Stage::HISTORY),
    b("formula_added_by_rule", &[Any], Bool, Stage::HISTORY),
    b("ruleset_applications", &[], Int, Stage::HISTORY),
    // Generators, only usable as `x in generator: body`
    b("sub_terms", &[Term], Gen, Stage::APP),
    b("left_spine", &[Term, Op], Gen, Stage::APP),
    b("operands", &[Term, Op], Gen, Stage::APP),
    b("super_terms", &[Term], Gen, Stage::FORMULA),
    b("cut_positions", CUT_CONNS, Gen, Stage::FORMULA),
    b("sequent_formulas", &[], Gen, Stage::SEQUENT),
    b("antec_formulas", &[], Gen, Stage::SEQUENT),
    b("succ_formulas", &[], Gen, Stage::SEQUENT),
    b("relevant_formulas", &[Any], Gen, Stage::SEQUENT),
    // The instances of a quantified formula from its triggers (only in `instantiate ... from`)
    b("triggers", &[Term], Gen, Stage::SEQUENT),
    // Binders: `sum(x in gen: cost)`, `any(x in gen: bool)`, `all(x in gen: bool)`. The argument
    // list is checked specially.
    b("sum", &[Any], Cost, Stage::TACLET),
    b("any", &[Any], Bool, Stage::TACLET),
    b("all", &[Any], Bool, Stage::TACLET),
];

/// The vetoes usable in a ruleset's `guard` clauses (not part of the cost value). KeY's
/// `NonDuplicateAppFeature` (`no_duplicate_app`) and `EqNonDuplicateAppFeature`
/// (`eq_no_duplicate_app`) differ in how they compare the find formula (by identity, by term);
/// DaLe's formulas are terms, so the two are the same here.
pub static GUARDS: &[&str] = &[
    "no_duplicate_app",
    "no_duplicate_app_mod_pos",
    "eq_no_duplicate_app",
];

pub fn builtin(name: &str) -> Option<&'static Builtin> {
    BUILTINS.iter().find(|b| b.name == name)
}

pub fn is_guard(name: &str) -> bool {
    GUARDS.contains(&name)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn stage_lattice() {
        assert!(Stage::TACLET.le(Stage::APP));
        assert!(Stage::APP.le(Stage::FORMULA));
        assert!(!Stage::FORMULA.le(Stage::APP));
        assert!(!Stage::SEQUENT.le(Stage::FORMULA));
        assert!(!Stage::SEQUENT.le(Stage::HISTORY));
        let both = Stage::SEQUENT.join(Stage::HISTORY);
        assert!(Stage::SEQUENT.le(both) && Stage::HISTORY.le(both));
        assert_eq!(Stage::APP.join(Stage::FORMULA), Stage::FORMULA);
        assert!(both.is_volatile());
        assert!(!Stage::FORMULA.is_volatile());
    }

    #[test]
    fn catalogue_names_are_unique() {
        for (i, a) in BUILTINS.iter().enumerate() {
            for b in &BUILTINS[i + 1..] {
                assert_ne!(a.name, b.name);
            }
        }
    }
}
