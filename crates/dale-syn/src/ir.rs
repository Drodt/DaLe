use dale_util::hash::FxMap;

use dale_index::Idx;
use dale_macros::newtype_index;
use dale_util::symbol::Symbol;

use crate::{check::Sort, cost::Stage, resolve::PerNS};

pub use crate::raw_theory::{BinOp, RuleSetExt, SchemaVarKind, TermOrderKind, TriggerKind, UnOp};

pub mod lower;
pub mod visit;

newtype_index! {
  #[orderable]
  #[debug_format = "FileId({})"]
  pub struct FileId {}
}

pub const LOCAL_FILE: FileId = FileId::ZERO;

newtype_index! {
  #[orderable]
  #[debug_format = "IrId({})"]
  pub struct IrId {}
}

#[derive(Debug, Clone, PartialEq, Eq, Copy, Hash)]
pub struct DefId {
    pub index: DefIndex,
    pub file: FileId,
}

/// A `LocalDefId` is equivalent to a `DefId` with `file == LOCAL_FILE`. Since
/// we encode this information in the type, we can ensure at compile time that
/// no `DefId`s from upstream files get thrown into the mix. There are quite a
/// few cases where we know that only `DefId`s from the local file are expected;
/// a `DefId` from a different file would signify a bug somewhere. This
/// is when `LocalDefId` comes in handy.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct LocalDefId {
    pub local_def_index: DefIndex,
}

pub const FILE_DEF_ID: LocalDefId = LocalDefId {
    local_def_index: FILE_DEF_INDEX,
};

impl Idx for LocalDefId {
    #[inline]
    fn new(idx: usize) -> Self {
        LocalDefId {
            local_def_index: Idx::new(idx),
        }
    }
    #[inline]
    fn index(self) -> usize {
        self.local_def_index.index()
    }
}

impl LocalDefId {
    #[inline]
    pub fn to_def_id(self) -> DefId {
        DefId {
            file: LOCAL_FILE,
            index: self.local_def_index,
        }
    }

    #[inline]
    pub fn is_top_level(self) -> bool {
        self == FILE_DEF_ID
    }
}

newtype_index! {
    #[orderable]
    #[debug_format = "DefIndex({})"]
    pub struct DefIndex {
        /// The file root is always assigned index 0 by the AST Map code
        const FILE_DEF_INDEX = 0;
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ItemId {
    pub id: IrId,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Span {
    pub file: FileId,
    pub start: usize,
    pub end: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Ident {
    pub span: Span,
    pub name: Symbol,
}

#[derive(Debug, Clone)]
pub struct Map<'ir> {
    pub file: File<'ir>,
    pub items: FxMap<ItemId, &'ir Item<'ir>>,
    pub defs: FxMap<DefId, Def<'ir>>,
    pub sorts: FxMap<IrId, Sort<'ir>>,
}

impl<'ir> Map<'ir> {
    pub fn get_def(&self, def_id: DefId) -> Def<'ir> {
        self.defs[&def_id]
    }

    pub fn get_sort(&self, def_id: DefId) -> SortDecl<'ir> {
        self.get_def(def_id).expect_sort_decl()
    }

    /// The value every option of the input (`\\options`) has: the one the `\\settings` of the
    /// `\\problem` give it, else its default.
    pub fn option_values(&self) -> FxMap<DefId, DefId> {
        let mut out = FxMap::default();
        for item in self.items.values() {
            if let ItemKind::Options(decls) = item.kind {
                for d in decls {
                    out.entry(d.id).or_insert(d.default_value());
                }
            }
        }
        for item in self.items.values() {
            if let ItemKind::Settings(ss) = item.kind {
                for x in ss {
                    if let (Res::Def(DefKind::CostOption, o), Res::Def(_, v)) =
                        (x.option.res, x.value_res)
                    {
                        out.insert(o, v);
                    }
                }
            }
        }
        out
    }

    /// The sequent of the `\\problem`, if the input has one.
    pub fn problem(&self) -> Option<&'ir Seq<'ir>> {
        self.file.items.iter().find_map(|i| match i {
            ModuleItem::Theory(t) if t.problem => {
                t.items.iter().find_map(|id| match self.items[id].kind {
                    ItemKind::Problem(seq) => Some(seq),
                    _ => None,
                })
            }
            _ => None,
        })
    }
}

#[derive(Debug, Clone, Copy)]
pub enum Def<'ir> {
    SortDecl(SortDecl<'ir>),
    OpDecl(OperatorDecl<'ir>),
    FnDecl(FunctionDecl<'ir>),
    PredDecl(PredicateDecl<'ir>),
    SchemaVar(SchemaVarDecl<'ir>),
    GenParam(GenericParam),
    /// A `const` or `fn` of a `\costs` block.
    CostItem(CostItem<'ir>),
    /// A parameter of a ruleset or of a cost function.
    CostParam(CostParam<'ir>),
    /// A `let` or binder variable of a cost expression.
    CostLocal(Ident),
    /// An option of an `\\options` block.
    Option(OptionDecl<'ir>),
    /// A value of an option.
    OptionValue(OptionValue),
}

impl<'ir> Def<'ir> {
    pub fn expect_sort_decl(&self) -> SortDecl<'ir> {
        match self {
            Self::SortDecl(s) => *s,
            _ => panic!("Expected sort decl"),
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct File<'ir> {
    pub id: FileId,
    pub items: &'ir [ModuleItem<'ir>],
}

impl<'ir> File<'ir> {
    /// All theories of the file, including those in (nested) modules, in declaration order.
    pub fn theories(&self) -> Vec<Theory<'ir>> {
        let mut out = Vec::new();
        collect_theories(self.items, &mut out);
        out
    }
}

fn collect_theories<'ir>(items: &'ir [ModuleItem<'ir>], out: &mut Vec<Theory<'ir>>) {
    for i in items {
        match i {
            ModuleItem::Theory(t) => out.push(*t),
            ModuleItem::Module(m) => collect_theories(m.items, out),
        }
    }
}

/// What a file or a module contains. Modules loaded from their own file (`\module Name;`) are
/// lowered like inline ones; the spans inside tell the file apart.
#[derive(Debug, Clone, Copy)]
pub enum ModuleItem<'ir> {
    Theory(Theory<'ir>),
    Module(Module<'ir>),
}

#[derive(Debug, Clone, Copy)]
pub struct Module<'ir> {
    pub id: DefId,
    pub name: Ident,
    pub span: Span,
    /// Declared as `\module Name;`, i.e. loaded from `Name.dale`.
    pub external: bool,
    pub items: &'ir [ModuleItem<'ir>],
}

#[derive(Debug, Clone, Copy)]
pub struct Theory<'ir> {
    pub id: DefId,
    pub name: Ident,
    pub items: &'ir [ItemId],
    /// A `\\problem`: only uses and, last, an [`ItemKind::Problem`].
    pub problem: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Path<'ir, R = Res> {
    pub span: Span,
    pub res: R,
    pub segments: &'ir [PathSegment],
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct PathSegment {
    pub id: IrId,
    pub ident: Ident,
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
pub struct Item<'ir> {
    pub id: ItemId,
    pub kind: ItemKind<'ir>,
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
pub enum ItemKind<'ir> {
    Use(&'ir UsePath<'ir>, UseKind),
    Operators(&'ir [OperatorDecl<'ir>]),
    Sorts(&'ir [SortDecl<'ir>]),
    DataTypes(DataTypeDecls),
    Functions(&'ir [FunctionDecl<'ir>]),
    Predicates(&'ir [PredicateDecl<'ir>]),
    Axioms(),
    Rules(&'ir [Rule<'ir>]),
    RuleSets(&'ir [RuleSetDecl<'ir>]),
    Costs(&'ir [CostItem<'ir>]),
    /// `\\termorder { ... }`.
    TermOrder(&'ir [TermOrderDecl<'ir>]),
    /// `\\triggers { ... }`.
    Triggers(&'ir [TriggerDecl<'ir>]),
    /// `\\options { ... }`.
    Options(&'ir [OptionDecl<'ir>]),
    /// `\\settings { ... }` of a `\\problem`.
    Settings(&'ir [Setting<'ir>]),
    /// The sequent of a `\\problem`.
    Problem(&'ir Seq<'ir>),
}

pub type UsePath<'ir> = Path<'ir, PerNS<Option<Res>>>;

#[derive(Debug, Clone, Copy)]
pub enum UseKind {
    Single(Ident),
    Glob,
}

#[derive(Debug, Clone, Copy)]
pub struct FunctionDecl<'ir> {
    pub id: DefId,
    pub modifiers: FunctionModifiers,
    pub name: Ident,
    pub params: &'ir [GenericParam],
    pub bind: Option<BindSpec<'ir>>,
    pub arg_sort_refs: &'ir [SortRef<'ir>],
    pub sort_ref: &'ir SortRef<'ir>,
}

#[derive(Debug, Clone, Copy)]
pub struct FunctionModifiers {
    pub rigid: bool,
    pub unique: bool,
    pub skolem: bool,
    /// `\\boundVar`: the bound variable operator.
    pub bound_var: bool,
    /// `\\subst`: the substitution operator.
    pub subst: bool,
    /// `\\swapBound`: the operator that exchanges two bound variables.
    pub swap_bound: bool,
    /// `\\eval(name)`: evaluated on number literals.
    pub eval: Option<Ident>,
}

/// `{S: 0, 1}`: the operator binds a variable of sort `S` in the arguments 0 and 1.
#[derive(Debug, Clone, Copy)]
pub struct BindSpec<'ir> {
    pub sort: &'ir SortRef<'ir>,
    pub args: &'ir [u8],
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
pub struct OperatorDecl<'ir> {
    pub id: DefId,
    pub rigid: bool,
    pub name: Ident,
    pub params: &'ir [GenericParam],
    pub bind: Option<BindSpec<'ir>>,
    pub arg_sort_refs: &'ir [SortRef<'ir>],
    pub sort_ref: &'ir SortRef<'ir>,
}

#[derive(Debug, Clone, Copy)]
pub struct SortDecl<'ir> {
    pub id: DefId,
    pub modifiers: SortModifiers,
    pub span: Span,
    pub name: Ident,
    pub params: &'ir [GenericParam],
    /// `\\extends S`: the one direct supersort besides the top sort.
    pub extends: Option<(Span, &'ir SortRef<'ir>)>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SortModifiers {
    pub formula: bool,
    pub meta: bool,
    pub top: bool,
}

#[derive(Debug, Clone, Copy)]
pub struct DataTypeDecls {}

#[derive(Debug, Clone, Copy)]
pub struct PredicateDecl<'ir> {
    pub id: DefId,
    pub rigid: bool,
    /// `\\eval(name)`: evaluated on number literals.
    pub eval: Option<Ident>,
    pub name: Ident,
    pub params: &'ir [GenericParam],
    pub bind: Option<BindSpec<'ir>>,
    pub arg_sort_refs: &'ir [SortRef<'ir>],
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SortRef<'ir> {
    pub id: IrId,
    pub span: Span,
    pub path: &'ir Path<'ir>,
    /// The generic arguments, which are sorts.
    pub args: &'ir [SortRef<'ir>],
}

/// A generic parameter of a declaration; it stands for a sort.
#[derive(Debug, Clone, Copy)]
pub struct GenericParam {
    pub id: DefId,
    pub name: Ident,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Term<'ir> {
    pub id: IrId,
    pub span: Span,
    pub kind: TermKind<'ir>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TermKind<'ir> {
    Path(&'ir Path<'ir>, &'ir [SortRef<'ir>]),
    Call(&'ir Path<'ir>, &'ir [SortRef<'ir>], &'ir [Term<'ir>]),
    /// A number literal; only in problems, as a meta argument (`var(0)`).
    Num(u64),
}

#[derive(Debug, Clone, Copy)]
pub struct Rule<'ir> {
    pub id: DefId,
    pub name: Ident,
    /// `\sortVar S;`: sort variables (their references resolve to `DefKind::SortParam`).
    pub sort_vars: &'ir [SortVarDecl<'ir>],
    pub schema_vars: &'ir [SchemaVarDecl<'ir>],
    pub assumes: Option<(Span, TermOrSeq<'ir>)>,
    pub find: Option<(Span, TermOrSeq<'ir>)>,
    /// `\varcond(..)`.
    pub var_conds: &'ir [VarCond<'ir>],
    pub goal_specs: GoalSpecs<'ir>,
    pub rule_sets: Option<(Span, &'ir [RuleSetRef<'ir>])>,
    pub display_name: Option<Ident>,
    pub span: Span,
}

/// A variable condition of a rule (see `raw_theory::VarCond`).
#[derive(Debug, Clone, Copy)]
pub enum VarCond<'ir> {
    /// `\notFreeIn(sv, index)`: the variable of the `index`-th binder around `sv` (0: the closest)
    /// does not occur in what `sv` matched.
    NotFreeIn {
        span: Span,
        sv: &'ir Term<'ir>,
        index: u64,
    },
    /// `\isNumberLiteral(sv)`: `sv` matched the digits of a number literal.
    IsNumberLiteral { span: Span, sv: &'ir Term<'ir> },
}

/// `\sortVar S \extends T;`: `S` stands for `T` or a subsort of it.
#[derive(Debug, Clone, Copy)]
pub struct SortVarDecl<'ir> {
    pub param: GenericParam,
    pub extends: Option<(Span, &'ir SortRef<'ir>)>,
}

#[derive(Debug, Clone, Copy)]
pub struct SchemaVarDecl<'ir> {
    pub id: DefId,
    pub span: Span,
    pub kind: SchemaVarKind,
    pub name: Ident,
    pub sort: &'ir SortRef<'ir>,
}

#[derive(Debug, Clone, Copy)]
pub enum TermOrSeq<'ir> {
    Term(&'ir Term<'ir>),
    Seq(&'ir Seq<'ir>),
}

#[derive(Debug, Clone, Copy)]
pub struct Seq<'ir> {
    pub id: IrId,
    pub ante: &'ir [Term<'ir>],
    pub succ: &'ir [Term<'ir>],
}

#[derive(Debug, Clone, Copy)]
pub enum GoalSpecs<'ir> {
    CloseGoal(IrId, Span),
    Specs(&'ir [GoalSpec<'ir>], Span),
}

#[derive(Debug, Clone, Copy)]
pub struct GoalSpec<'ir> {
    pub id: IrId,
    pub name: Option<Ident>,
    pub replace_with: Option<TermOrSeq<'ir>>,
    pub add: Option<TermOrSeq<'ir>>,
    pub span: Span,
}

/// A ruleset a rule belongs to, with the arguments for the ruleset's parameters.
#[derive(Debug, Clone, Copy)]
pub struct RuleSetRef<'ir> {
    pub id: IrId,
    pub path: Path<'ir>,
    pub args: &'ir [Expr<'ir>],
}

/// A declaration of a `\termorder` block: `\literal a, b < c;` or `\sort bool < int;`. The
/// paths name operators (`\literal`) or sorts (`\sort`).
#[derive(Debug, Clone, Copy)]
pub struct TermOrderDecl<'ir> {
    pub span: Span,
    pub kind: TermOrderKind,
    /// Every element of a group is smaller than every element of the next group.
    pub groups: &'ir [&'ir [Path<'ir>]],
}

/// An option of the strategy: `name = a | \default b | c;`.
#[derive(Debug, Clone, Copy)]
pub struct OptionDecl<'ir> {
    pub id: DefId,
    pub span: Span,
    pub name: Ident,
    pub values: &'ir [OptionValue],
}

impl OptionDecl<'_> {
    /// The value marked `\default` (the first one, if the resolver reported none or several).
    pub fn default_value(&self) -> DefId {
        self.values
            .iter()
            .find(|v| v.default)
            .unwrap_or(&self.values[0])
            .id
    }
}

/// A value of an [`OptionDecl`].
#[derive(Debug, Clone, Copy)]
pub struct OptionValue {
    pub id: DefId,
    pub span: Span,
    pub name: Ident,
    pub default: bool,
    /// The option it belongs to.
    pub option: DefId,
}

/// A `\settings` entry `option = value;`. `value` is resolved to a
/// [`DefKind::CostOptionValue`] of the option (or [`Res::Err`]).
#[derive(Debug, Clone, Copy)]
pub struct Setting<'ir> {
    pub span: Span,
    pub option: Path<'ir>,
    pub value: Ident,
    pub value_res: Res,
}

/// A declaration of a `\triggers` block: a role and the operators that have it.
#[derive(Debug, Clone, Copy)]
pub struct TriggerDecl<'ir> {
    pub span: Span,
    pub kind: TriggerKind,
    pub ops: &'ir [TriggerOp<'ir>],
}

/// An operator of a `\triggers` declaration, with argument positions if given.
#[derive(Debug, Clone, Copy)]
pub struct TriggerOp<'ir> {
    pub span: Span,
    pub path: Path<'ir>,
    pub args: Option<&'ir [i64]>,
}

#[derive(Debug, Clone, Copy)]
pub struct RuleSetDecl<'ir> {
    pub id: DefId,
    pub name: Ident,
    pub span: Span,
    /// `extend` / `override`: this declaration changes the ruleset `base` of a used theory
    /// instead of introducing a new one.
    pub ext: Option<RuleSetExt>,
    pub base: Option<Res>,
    pub params: &'ir [CostParam<'ir>],
    /// The asserted stage of the body (`\stage(...)`), if any.
    pub stage: Option<(Span, Stage)>,
    /// Vetoes (builtin guards, e.g. `no_duplicate_app`) that are not part of the cost.
    pub guards: &'ir [Path<'ir>],
    /// `instantiate t = value;`: free schema variables instantiated with computed terms, in order.
    pub computes: &'ir [Compute<'ir>],
    /// `instantiate t from gen { cost }`: how the rule's free schema variable is instantiated.
    pub instantiate: Option<Instantiate<'ir>>,
    /// The cost; with `instantiate`, the cost of the match with the free schema variable unbound.
    pub body: &'ir Expr<'ir>,
}

/// `instantiate t from gen { cost }` of a ruleset: the parameter `t` (the rule passes its free
/// schema variable), the generator of instances and the cost of each.
#[derive(Debug, Clone, Copy)]
pub struct Instantiate<'ir> {
    pub span: Span,
    pub var: &'ir Expr<'ir>,
    pub generator: &'ir Expr<'ir>,
    pub cost: &'ir Expr<'ir>,
}

/// `instantiate t = value;` of a ruleset: the parameter `t` (the rule passes its free schema
/// variable) and the term it is instantiated with. With `{ for x in gen, ... if cond }`: one
/// instance for every choice of the loop variables for which `cond` holds.
#[derive(Debug, Clone, Copy)]
pub struct Compute<'ir> {
    pub span: Span,
    pub var: &'ir Expr<'ir>,
    pub value: &'ir Expr<'ir>,
    /// Empty for `instantiate t = value;`.
    pub loops: &'ir [ForLoop<'ir>],
    pub cond: Option<&'ir Expr<'ir>>,
}

/// `x in generator` of an `instantiate`.
#[derive(Debug, Clone, Copy)]
pub struct ForLoop<'ir> {
    pub def: DefId,
    pub span: Span,
    pub var: Ident,
    pub generator: &'ir Expr<'ir>,
}

#[derive(Debug, Clone, Copy)]
pub struct CostItem<'ir> {
    pub id: DefId,
    pub span: Span,
    pub name: Ident,
    pub kind: CostItemKind<'ir>,
}

#[derive(Debug, Clone, Copy)]
pub enum CostItemKind<'ir> {
    Const {
        ty: CostTy<'ir>,
        value: &'ir Expr<'ir>,
    },
    Fn {
        params: &'ir [CostParam<'ir>],
        ret: CostTy<'ir>,
        body: &'ir Expr<'ir>,
    },
}

#[derive(Debug, Clone, Copy)]
pub struct CostParam<'ir> {
    pub id: DefId,
    pub span: Span,
    pub name: Ident,
    pub ty: CostTy<'ir>,
}

/// `Cost`, `Int`, `Float`, `Bool`, `Op`, `Sort`, `Term` or `Term<S>`; `arg` is the sort `S`.
#[derive(Debug, Clone, Copy)]
pub struct CostTy<'ir> {
    pub id: IrId,
    pub span: Span,
    pub name: Ident,
    pub arg: Option<&'ir SortRef<'ir>>,
}

#[derive(Debug, Clone, Copy)]
pub struct Expr<'ir> {
    pub id: IrId,
    pub span: Span,
    pub kind: ExprKind<'ir>,
}

#[derive(Debug, Clone, Copy)]
pub enum ExprKind<'ir> {
    Int(i64),
    Float(f64),
    /// The infinite cost.
    Top,
    /// Resolved to a cost constant / function, a parameter, a local, a builtin, or (in the
    /// argument of a rule's `\rulesets`) a schema variable or operator.
    Path(&'ir Path<'ir>),
    Call(&'ir Path<'ir>, &'ir [CallArg<'ir>]),
    Unary(UnOp, &'ir Expr<'ir>),
    Binary(BinOp, &'ir Expr<'ir>, &'ir Expr<'ir>),
    If(&'ir Expr<'ir>, &'ir Expr<'ir>, &'ir Expr<'ir>),
    Let {
        def: DefId,
        name: Ident,
        value: &'ir Expr<'ir>,
        body: &'ir Expr<'ir>,
    },
}

#[derive(Debug, Clone, Copy)]
pub enum CallArg<'ir> {
    Expr(Expr<'ir>),
    Binder(Binder<'ir>),
}

/// `x in generator: body`
#[derive(Debug, Clone, Copy)]
pub struct Binder<'ir> {
    pub def: DefId,
    pub span: Span,
    pub var: Ident,
    pub generator: &'ir Expr<'ir>,
    pub body: &'ir Expr<'ir>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Res {
    Def(DefKind, DefId),
    /// A builtin of the cost language (a function or a guard).
    Builtin(Symbol),
    Err,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DefKind {
    File,
    Module,
    Theory,
    Use,
    Operator,
    Sort,
    DataType,
    Pred,
    Fn,
    Rule,
    SortParam,
    SchemaVar,
    RuleSet,
    CostConst,
    CostFn,
    CostParam,
    CostLocal,
    /// An option of an `\\options` block.
    CostOption,
    /// A value of an option.
    CostOptionValue,
}
