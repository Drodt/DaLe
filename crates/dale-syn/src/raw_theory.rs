use dale_macros::newtype_index;
use dale_util::symbol::Symbol;

mod visit;
pub use visit::*;

newtype_index! {
    /// Identifies an AST node.
    #[orderable]
    #[debug_format = "NodeId({})"]
    pub struct NodeId {}
}

#[derive(Debug, Clone, Copy, Hash, PartialEq, Eq)]
pub struct Spanned<T> {
    pub node: T,
    pub span: Span,
}

impl<T> Spanned<T> {
    pub fn new(node: T, span: Span) -> Self {
        Self { node, span }
    }
}

pub type Ident = Spanned<Symbol>;

#[derive(Debug, Clone)]
pub struct File {
    pub id: NodeId,
    pub items: Vec<ModuleItem>,
}

/// What a file or a module contains.
#[derive(Debug, Clone)]
pub enum ModuleItem {
    Theory(Theory),
    Module(Module),
}

/// `\module Name { ... }` (inline) or `\module Name;` (`external`: the items come from the file
/// `Name.dale`, which the loader fills in; the parser leaves `items` empty).
#[derive(Debug, Clone)]
pub struct Module {
    pub id: NodeId,
    pub name: Ident,
    pub span: Span,
    pub external: bool,
    pub items: Vec<ModuleItem>,
}

#[derive(Debug, Clone)]
pub struct Theory {
    pub id: NodeId,
    pub name: Ident,
    pub items: Vec<Item>,
    /// A `\\problem`: only `\\use` items and, last, an [`ItemKind::Problem`].
    pub problem: bool,
    /// From the keyword to the closing brace.
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Span(pub usize, pub usize);

#[derive(Debug, Clone)]
pub struct Path {
    pub span: Span,
    pub segments: Vec<PathSegment>,
}

#[derive(Debug, Clone)]
pub struct PathSegment {
    pub id: NodeId,
    pub ident: Ident,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub struct Item {
    pub id: NodeId,
    pub kind: ItemKind,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum ItemKind {
    Use(UseTree),
    Operators(OperatorDecls),
    Sorts(SortDecls),
    DataTypes(DataTypeDecls),
    Functions(FunctionDecls),
    Predicates(PredicateDecls),
    Axioms(),
    Rules(Rules),
    RuleSets(RuleSetDecls),
    Costs(Vec<CostItem>),
    /// `\\termorder { ... }`: the theory's part of the term order.
    TermOrder(Vec<TermOrderDecl>),
    /// `\\triggers { ... }`: the roles of operators in the selection of triggers for quantifier
    /// instantiation.
    Triggers(Vec<TriggerDecl>),
    /// `\\options { ... }`: options of the strategy, read by the theory's costs.
    Options(Vec<OptionDecl>),
    /// `\\settings { ... }` (in a `\\problem` only): the values the problem chooses for options.
    Settings(Vec<Setting>),
    /// The sequent of a `\\problem`.
    Problem(Seq),
}

/// The role a `\\triggers` declaration gives its operators.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TriggerKind {
    /// `\\quantifiers all, exists;`: the universal and the existential quantifier (in this order).
    Quantifiers,
    /// `\\conjunction and;`: splits a matrix into clauses.
    Conjunction,
    /// `\\disjunction or;`: splits a clause into literals.
    Disjunction,
    /// `\\negation not;`: stripped from a literal.
    Negation,
    /// `\\truth true, false;`: the formulas true and false (in this order).
    Truth,
    /// `\\forbidden eq;`: never a trigger.
    Forbidden,
    /// `\\preferEnclosing seqGet(1);`: a candidate at one of these argument positions (any, if
    /// none are given) is a trigger, and so is the term enclosing it.
    PreferEnclosing,
    /// `\\branches ifThenElse(1, 2);`: a literal with such a term is read once per listed
    /// argument, with the term replaced by that argument.
    Branches,
    /// `\\opaque box;`: never looked into.
    Opaque,
    /// `\\equality eq, equiv;`: binary; `t = t` holds (for the cost prediction of instances).
    Equality,
    /// `\\comparisons leq, lt, geq, gt;`: the integer comparisons `<=`, `<`, `>=`, `>` (in this
    /// order).
    Comparisons,
    /// `\\arithmetic add, sub, mul, neg;`: the operators of polynomials (in this order).
    Arithmetic,
    /// `\\numerals Z, num, negLit;`: the number literal `Z(...)`, the end of its digits and
    /// the negation of its digits (in this order).
    Numerals,
    /// `\\digits _0, _1, ..., _9;`: the digits of number literals, by value; the outermost is
    /// the last digit (as in KeY: `Z(_1(_2(num)))` is 21).
    Digits,
}

/// A `\\triggers` declaration: a role and the operators that have it.
#[derive(Debug, Clone)]
pub struct TriggerDecl {
    pub id: NodeId,
    pub span: Span,
    pub kind: TriggerKind,
    pub ops: Vec<TriggerOp>,
}

/// An operator of a `\\triggers` declaration, with argument positions if given.
#[derive(Debug, Clone)]
pub struct TriggerOp {
    pub span: Span,
    pub path: Path,
    pub args: Option<Vec<i64>>,
}

/// An option of the strategy: `name = a | \\default b | c;`. Its values are names local to
/// the option; exactly one of them is the default.
#[derive(Debug, Clone)]
pub struct OptionDecl {
    pub id: NodeId,
    pub span: Span,
    pub name: Ident,
    pub values: Vec<OptionValue>,
}

/// A value of an [`OptionDecl`].
#[derive(Debug, Clone)]
pub struct OptionValue {
    pub id: NodeId,
    pub span: Span,
    pub name: Ident,
    pub default: bool,
}

/// A `\\settings` entry: `option = value;`, the option given by a path (as `FOL::option`).
#[derive(Debug, Clone)]
pub struct Setting {
    pub id: NodeId,
    pub span: Span,
    pub option: Path,
    pub value: Ident,
}

/// What a `\\termorder` declaration orders.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TermOrderKind {
    /// `\\literal`: operators of the literal class, which is below all other operators.
    Literal,
    /// `\\sort`: sorts of the declared class, which is below all other sorts.
    Sort,
}

/// `\\literal a, b < c < d;` or `\\sort bool;`: groups separated by `<`. Every element of a group
/// is smaller than every element of the next group; a declaration of a single group only puts
/// its elements into the class.
#[derive(Debug, Clone)]
pub struct TermOrderDecl {
    pub id: NodeId,
    pub span: Span,
    pub kind: TermOrderKind,
    pub groups: Vec<Vec<Path>>,
}

#[derive(Debug, Clone)]
pub struct UseTree {
    pub prefix: Path,
    pub kind: UseTreeKind,
    pub span: Span,
}

impl UseTree {
    pub fn ident(&self) -> Ident {
        match self.kind {
            UseTreeKind::Simple(Some(rename)) => rename,
            UseTreeKind::Simple(None) => {
                self.prefix
                    .segments
                    .last()
                    .expect("empty prefix in a simple ident")
                    .ident
            }
            _ => panic!("`UseTree::ident` can only be used on a simple import"),
        }
    }
}

#[derive(Debug, Clone)]
pub enum UseTreeKind {
    Simple(Option<Ident>),
    Nested {
        items: Vec<(UseTree, NodeId)>,
        span: Span,
    },
    Glob,
}

pub type OperatorDecls = Vec<FunctionDecl>;

#[derive(Debug, Clone)]
pub struct FunctionDecl {
    pub id: NodeId,
    /// The whole declaration, modifiers included.
    pub span: Span,
    pub modifiers: FunctionModifiers,
    pub name: Ident,
    pub params: Vec<GenericParam>,
    /// `{S: 0, 1}`: where the operator binds a variable, and its sort.
    pub bind: Option<BindSpec>,
    pub arg_sorts: Vec<Sort>,
    pub sort: Sort,
}

#[derive(Debug, Clone, Copy)]
pub struct FunctionModifiers {
    pub rigid: bool,
    pub unique: bool,
    pub skolem: bool,
    /// `\\boundVar`: the bound variable operator (`var<S>(NUMBER) -> S`).
    pub bound_var: bool,
    /// `\\subst`: the substitution operator (`subst<S, T>{S: 1}(S, T) -> T`), evaluated in rule
    /// templates.
    pub subst: bool,
    /// `\\swapBound`: the operator that exchanges two bound variables (`swap<T>(NUMBER, NUMBER,
    /// T) -> T`), evaluated in rule templates.
    pub swap_bound: bool,
    /// `\\eval(add)`: evaluated on number literals in rule templates (KeY's `#add`, ...); the
    /// name says what it computes.
    pub eval: Option<Ident>,
}

/// `{S: 0, 1}` in an operator declaration: a variable of sort `S` is bound in the arguments 0
/// and 1.
#[derive(Debug, Clone)]
pub struct BindSpec {
    pub sort: Sort,
    pub args: Vec<u8>,
    pub span: Span,
}

pub type SortDecls = Vec<SortDecl>;

#[derive(Debug, Clone)]
pub struct SortDecl {
    pub id: NodeId,
    pub modifiers: SortModifiers,
    pub span: Span,
    pub name: Ident,
    pub params: Vec<GenericParam>,
    /// `\\extends S`: the one direct supersort besides the top sort.
    pub extends: Option<(Span, Sort)>,
}

#[derive(Debug, Clone, Copy)]
pub struct SortModifiers {
    pub formula: bool,
    pub meta: bool,
    pub top: bool,
}

#[derive(Debug, Clone)]
pub struct DataTypeDecls {}

pub type FunctionDecls = Vec<FunctionDecl>;

pub type PredicateDecls = Vec<PredicateDecl>;

#[derive(Debug, Clone)]
pub struct PredicateDecl {
    pub id: NodeId,
    /// The whole declaration, modifiers included.
    pub span: Span,
    pub rigid: bool,
    /// `\\eval(lt)`: evaluated on number literals (see [`FunctionModifiers::eval`]).
    pub eval: Option<Ident>,
    pub name: Ident,
    pub params: Vec<GenericParam>,
    /// `{S: 0, 1}`: where the operator binds a variable, and its sort.
    pub bind: Option<BindSpec>,
    pub arg_sorts: Vec<Sort>,
}

#[derive(Debug, Clone)]
pub struct Sort {
    pub id: NodeId,
    pub span: Span,
    pub kind: SortKind,
}

#[derive(Debug, Clone)]
pub enum SortKind {
    Simple(Path),
    /// A generic sort applied to its arguments, which are sorts: `Seq<int>`.
    Parametric(Path, Vec<Sort>),
}

/// A generic parameter of a declaration; it stands for a sort.
#[derive(Debug, Clone)]
pub struct GenericParam {
    pub id: NodeId,
    pub name: Ident,
}

#[derive(Debug, Clone)]
pub struct Term {
    pub id: NodeId,
    pub span: Span,
    pub kind: TermKind,
}

#[derive(Debug, Clone)]
pub enum TermKind {
    Path(Path),
    ParametricPath(Path, Vec<Sort>),
    Call(Path, Vec<Term>),
    ParametricCall(Path, Vec<Sort>, Vec<Term>),
    /// A number literal; only in problems, as a meta argument (`var(0)`).
    Num(u64),
}

type Rules = Vec<Rule>;

#[derive(Debug, Clone)]
pub struct Rule {
    pub id: NodeId,
    pub name: Ident,
    /// `\sortVar S;`: sort variables of the rule, usable in the sorts of its schema variables and
    /// as generic arguments in its terms (`all<S>(b)`).
    pub sort_vars: Vec<SortVarDecl>,
    pub schema_vars: Vec<SchemaVarDecl>,
    pub assumes: Option<Spanned<TermOrSeq>>,
    pub find: Option<Spanned<TermOrSeq>>,
    /// `\varcond(..)`: conditions on the instantiation, checked after matching.
    pub var_conds: Vec<VarCond>,
    pub goal_specs: GoalSpecs,
    pub rule_sets: Option<Spanned<Vec<RuleSetRef>>>,
    pub display_name: Option<Spanned<Symbol>>,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub struct SchemaVarDecl {
    pub id: NodeId,
    pub span: Span,
    pub kind: SchemaVarKind,
    pub name: Ident,
    pub sort: Sort,
}

/// A variable condition of a rule.
#[derive(Debug, Clone)]
pub enum VarCond {
    /// `\notFreeIn(b)`, `\notFreeIn(b, i)`: the variable of the `i`-th binder (0, the default:
    /// the closest one) around the schema variable `b` in the patterns does not occur in what `b`
    /// matched. Patterns use de Bruijn indices, so a binder is named by its distance.
    NotFreeIn { span: Span, sv: Term, index: u64 },
    /// `\isNumberLiteral(d)`: the schema variable `d` matched the digits of a number literal.
    IsNumberLiteral { span: Span, sv: Term },
}

/// `\sortVar S;` or `\sortVar S \extends T;`: a sort variable of a rule. With `\extends`, `S`
/// stands for `T` or any subsort of it (`T` may be a sort or another sort variable of the rule).
#[derive(Debug, Clone)]
pub struct SortVarDecl {
    pub param: GenericParam,
    pub extends: Option<(Span, Sort)>,
}

/// A declaration at the start of a rule: a sort variable or a schema variable (in any order).
#[derive(Debug, Clone)]
pub enum RuleVarDecl {
    Sort(SortVarDecl),
    Schema(SchemaVarDecl),
}

/// What a schema variable stands for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SchemaVarKind {
    /// `\schemaVar`: a term or formula that the rule matches or is given.
    Plain,
    /// `\skolemVar`: a fresh constant made when the rule is applied. `definitional`
    /// (`\skolemVar[definitional]`) marks a constant that abbreviates a term through an equation
    /// the rule adds.
    Skolem { definitional: bool },
}

#[derive(Debug, Clone)]
pub enum TermOrSeq {
    Term(Term),
    Seq(Seq),
}

#[derive(Debug, Clone)]
pub struct Seq {
    pub id: NodeId,
    pub ante: Vec<Term>,
    pub succ: Vec<Term>,
}

#[derive(Debug, Clone)]
pub enum GoalSpecs {
    CloseGoal(NodeId, Span),
    Specs(Vec<GoalSpec>, Span),
}

#[derive(Debug, Clone)]
pub struct GoalSpec {
    pub id: NodeId,
    pub name: Option<Ident>,
    pub replace_with: Option<TermOrSeq>,
    pub add: Option<TermOrSeq>,
    pub span: Span,
}

/// A reference to a ruleset from a rule's `\rulesets(...)` list, optionally with arguments for
/// the ruleset's parameters: `\rulesets(alpha, apply_equation(r))`.
#[derive(Debug, Clone)]
pub struct RuleSetRef {
    pub id: NodeId,
    pub path: Path,
    pub args: Vec<Expr>,
}

pub type RuleSetDecls = Vec<RuleSetDecl>;

/// `[extend|override] name[(params)] [\stage(s)] { [guard g;]* cost }`
#[derive(Debug, Clone)]
pub struct RuleSetDecl {
    pub id: NodeId,
    pub span: Span,
    pub ext: Option<RuleSetExt>,
    /// The name of the ruleset; for `extend` / `override` the last segment of `base`.
    pub name: Ident,
    /// `extend` / `override`: the path of the ruleset that is changed.
    pub base: Option<Path>,
    pub params: Vec<CostParam>,
    /// The stage the author asserts for the body (checked after name resolution).
    pub stage: Option<Ident>,
    pub guards: Vec<Guard>,
    /// `instantiate t = value;`: free schema variables instantiated with computed terms, in order.
    pub computes: Vec<Compute>,
    /// `instantiate t from gen { cost }`: how the rule's free schema variable is instantiated.
    pub instantiate: Option<Instantiate>,
    /// The cost; with `instantiate`, the cost of the match with the free schema variable unbound.
    pub body: Expr,
}

/// `instantiate t from gen { cost }` in a ruleset: the instances of the free schema variable that
/// the rule passes as parameter `t`, from the generator `gen`, each with the cost `cost`.
#[derive(Debug, Clone)]
pub struct Instantiate {
    pub span: Span,
    pub var: Expr,
    pub generator: Expr,
    pub cost: Expr,
}

/// `instantiate t = value;` in a ruleset: the free schema variable that the rule passes as
/// parameter `t` is instantiated with the term `value` computes.
///
/// `instantiate t = value { for x in gen, ... if cond }`: one instance for every choice of the
/// loop variables for which `cond` holds. A generator sees the variables before it. Several
/// clauses for the same `t` are alternatives.
#[derive(Debug, Clone)]
pub struct Compute {
    pub span: Span,
    pub var: Expr,
    pub value: Expr,
    /// Empty for `instantiate t = value;`.
    pub loops: Vec<ForLoop>,
    pub cond: Option<Expr>,
}

/// `x in generator` of an `instantiate`.
#[derive(Debug, Clone)]
pub struct ForLoop {
    pub id: NodeId,
    pub span: Span,
    pub var: Ident,
    pub generator: Expr,
}

/// A ruleset declaration that refers to a ruleset of a used theory instead of introducing a new one.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum RuleSetExt {
    /// `extend alpha { ... }`: the cost is added to the inherited cost.
    Extend,
    /// `override alpha { ... }`: the cost replaces the inherited cost.
    Override,
}

/// `guard no_duplicate_app;`: a veto that is not part of the cost value.
#[derive(Debug, Clone)]
pub struct Guard {
    pub id: NodeId,
    pub span: Span,
    pub path: Path,
}

/// An item of a `\costs { ... }` block.
#[derive(Debug, Clone)]
pub struct CostItem {
    pub id: NodeId,
    pub span: Span,
    pub kind: CostItemKind,
}

#[derive(Debug, Clone)]
pub enum CostItemKind {
    /// `const NAME: Ty = expr;`
    Const {
        name: Ident,
        ty: CostTy,
        value: Expr,
    },
    /// `fn name(params) -> Ty { expr }`
    Fn {
        name: Ident,
        params: Vec<CostParam>,
        ret: CostTy,
        body: Expr,
    },
}

/// `name: Ty`, a parameter of a ruleset or a cost function.
#[derive(Debug, Clone)]
pub struct CostParam {
    pub id: NodeId,
    pub span: Span,
    pub name: Ident,
    pub ty: CostTy,
}

/// A type in the cost language: `Cost`, `Int`, `Float`, `Bool`, `Op`, `Sort`, `Term` or
/// `Term<S>` (a term of sort `S`). The name is checked after parsing, only `arg` is a sort
/// that is resolved as such.
#[derive(Debug, Clone)]
pub struct CostTy {
    pub id: NodeId,
    pub span: Span,
    pub name: Ident,
    pub arg: Option<Sort>,
}

#[derive(Debug, Clone)]
pub struct Expr {
    pub id: NodeId,
    pub span: Span,
    pub kind: ExprKind,
}

#[derive(Debug, Clone)]
pub enum ExprKind {
    Int(i64),
    Float(f64),
    /// The infinite cost.
    Top,
    /// A constant, a parameter, a local, a builtin or (inside a rule's `\rulesets`) a schema
    /// variable or operator; see `resolve.rs` for the lookup order.
    Path(Path),
    Call(Path, Vec<CallArg>),
    Unary(UnOp, Box<Expr>),
    Binary(BinOp, Box<Expr>, Box<Expr>),
    If(Box<Expr>, Box<Expr>, Box<Expr>),
    /// `let name = value; body`. The `NodeId` identifies the binder.
    Let(NodeId, Ident, Box<Expr>, Box<Expr>),
}

#[derive(Debug, Clone)]
pub enum CallArg {
    Expr(Expr),
    /// `x in generator: body`, as in `sum(x in sub_terms(find): body)`.
    Binder(Binder),
}

#[derive(Debug, Clone)]
pub struct Binder {
    pub id: NodeId,
    pub span: Span,
    pub var: Ident,
    pub generator: Expr,
    pub body: Expr,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum UnOp {
    Neg,
    Not,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum BinOp {
    Add,
    Sub,
    Mul,
    Lt,
    Le,
    Eq,
    Ne,
    Ge,
    Gt,
    And,
    Or,
}

pub fn mk_binary(id: NodeId, span: Span, op: BinOp, a: Expr, b: Expr) -> Expr {
    Expr {
        id,
        span,
        kind: ExprKind::Binary(op, Box::new(a), Box::new(b)),
    }
}

/// Negation; numeric literals are folded so `-5000` is a plain `Int(-5000)`.
pub fn mk_neg(id: NodeId, span: Span, e: Expr) -> Expr {
    let kind = match e.kind {
        ExprKind::Int(i) => ExprKind::Int(-i),
        ExprKind::Float(f) => ExprKind::Float(-f),
        other => ExprKind::Unary(
            UnOp::Neg,
            Box::new(Expr {
                id: e.id,
                span: e.span,
                kind: other,
            }),
        ),
    };
    Expr { id, span, kind }
}

pub fn mk_not(id: NodeId, span: Span, e: Expr) -> Expr {
    Expr {
        id,
        span,
        kind: ExprKind::Unary(UnOp::Not, Box::new(e)),
    }
}
