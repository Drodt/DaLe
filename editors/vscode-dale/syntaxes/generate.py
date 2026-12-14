import json, sys
ID = r"[A-Za-z_][A-Za-z0-9_]*"
PATH = ID + r"(?:::" + ID + r")*"

def inc(*names): return [{"include": "#" + n} for n in names]

repo = {}
repo["comment"] = {"name": "comment.line.double-slash.dale", "match": r"//.*$"}
repo["string"] = {"name": "string.quoted.double.dale", "match": r"\"[^\"\n]*\""}
repo["number"] = {"patterns": [
    {"name": "constant.numeric.float.dale", "match": r"\b[0-9]+\.[0-9]+\b"},
    {"name": "constant.numeric.integer.dale", "match": r"\b[0-9]+\b"}]}

repo["module-keyword"] = {"patterns": [
    {"match": r"(\\(?:theory|module))\s+(" + ID + r")",
     "captures": {"1": {"name": "keyword.other.declaration.dale"},
                  "2": {"name": "entity.name.namespace.dale"}}},
    {"name": "keyword.other.declaration.dale", "match": r"\\(?:theory|module|problem)\b"}]}

repo["use"] = {
    "begin": r"(\\use)\b", "beginCaptures": {"1": {"name": "keyword.other.import.dale"}},
    "end": ";", "endCaptures": {"0": {"name": "punctuation.terminator.dale"}},
    "name": "meta.use.dale",
    "patterns": inc("comment") + [
        {"name": "keyword.other.as.dale", "match": r"\bas\b"},
        {"name": "keyword.operator.wildcard.dale", "match": r"\*"},
        {"name": "punctuation.separator.path.dale", "match": "::"},
        {"name": "punctuation.separator.comma.dale", "match": ","},
        {"name": "entity.name.namespace.dale", "match": ID}]}

repo["modifier"] = {"patterns": [
    # `\eval(lt)`: the builtin that evaluates the operator on literals
    {"match": r"(\\eval)\s*(\()\s*(" + ID + r")\s*(\))",
     "captures": {"1": {"name": "storage.modifier.dale"},
                  "2": {"name": "punctuation.section.parens.begin.dale"},
                  "3": {"name": "support.function.builtin.dale"},
                  "4": {"name": "punctuation.section.parens.end.dale"}}},
    {"name": "storage.modifier.dale",
     "match": r"\\(?:rigid|unique|skolem|boundVar|subst|swapBound|eval|formula|meta|top)\b"}]}
repo["clause-keyword"] = {"name": "keyword.other.clause.dale",
    "match": r"\\(?:schemaVar|skolemVar|sortVar|assumes|find|replacewith|add|closegoal|varcond|rulesets|displayname|stage|extends)\b"}
repo["section-keyword"] = {"name": "storage.type.section.dale",
    "match": r"\\(?:sorts|operators|functions|predicates|datatypes|axioms|rules|rulesets|costs|termorder|triggers|options|settings)\b"}
repo["unknown-keyword"] = {"name": "invalid.illegal.keyword.dale", "match": r"\\" + ID}

repo["plain-keyword"] = {"patterns": [
    {"name": "keyword.control.dale", "match": r"\b(?:if|else|let|in|for)\b"},
    {"name": "keyword.other.dale", "match": r"\b(?:guard|instantiate|from|extend|override|as)\b"},
    {"name": "storage.type.dale", "match": r"\b(?:const|fn)\b"},
    {"name": "constant.language.top.dale", "match": r"\btop\b"}]}

repo["operator"] = {"patterns": [
    {"name": "keyword.operator.sequent.dale", "match": "==>"},
    {"name": "keyword.operator.arrow.dale", "match": "->"},
    {"name": "keyword.operator.logical.dale", "match": r"\|\||&&|!(?!=)"},
    {"name": "keyword.operator.comparison.dale", "match": r"==|!=|<=|>=|<|>"},
    {"name": "keyword.operator.assignment.dale", "match": "="},
    {"name": "keyword.operator.arithmetic.dale", "match": r"[-+*]"},
    {"name": "punctuation.separator.path.dale", "match": "::"},
    {"name": "punctuation.separator.colon.dale", "match": ":"},
    {"name": "punctuation.separator.comma.dale", "match": ","},
    {"name": "punctuation.terminator.dale", "match": ";"}]}

repo["call"] = {"match": r"\b(" + ID + r")(?=\s*(?:<[^<>()]*>\s*)?\()",
    "captures": {"1": {"name": "entity.name.function.call.dale"}}}
repo["constant-name"] = {"name": "variable.other.constant.dale", "match": r"\b[A-Z][A-Z0-9_]*\b(?![a-z])"}
repo["identifier"] = {"name": "variable.other.dale", "match": ID}

# Sorts as they appear in signatures: Path or Path<Sort, ...>
repo["sort"] = {"patterns": [
    {"name": "entity.name.type.dale", "match": r"\b" + ID + r"\b"},
    {"name": "punctuation.separator.path.dale", "match": "::"},
    {"name": "punctuation.definition.generic.dale", "match": "[<>]"},
    {"name": "punctuation.separator.comma.dale", "match": ","}]}

# Everything that can appear in terms / expressions.
repo["expression"] = {"patterns": inc("comment", "string", "number", "plain-keyword",
    "operator", "paren-expr", "brace-expr", "call", "constant-name", "identifier")}
repo["paren-expr"] = {"begin": r"\(", "end": r"\)",
    "beginCaptures": {"0": {"name": "punctuation.section.parens.begin.dale"}},
    "endCaptures": {"0": {"name": "punctuation.section.parens.end.dale"}},
    "patterns": inc("expression")}
repo["brace-expr"] = {"begin": r"\{", "end": r"\}",
    "beginCaptures": {"0": {"name": "punctuation.section.block.begin.dale"}},
    "endCaptures": {"0": {"name": "punctuation.section.block.end.dale"}},
    "patterns": inc("expression")}

def block(kw, patterns, name):
    return {"begin": r"(\\" + kw + r")\s*(\{)",
            "beginCaptures": {"1": {"name": "storage.type.section.dale"},
                              "2": {"name": "punctuation.section.block.begin.dale"}},
            "end": r"\}", "endCaptures": {"0": {"name": "punctuation.section.block.end.dale"}},
            "name": name, "patterns": patterns}

# \sorts { \top Any; \formula Formula; nat \extends int; Seq<E>; }
repo["sorts-block"] = block("sorts", inc("comment", "modifier", "clause-keyword") + [
    {"name": "punctuation.terminator.dale", "match": ";"}] + inc("sort"), "meta.sorts.dale")

# \operators / \functions / \predicates
repo["signature-block"] = {
    "begin": r"(\\(?:operators|functions|predicates|datatypes|axioms))\s*(\{)",
    "beginCaptures": {"1": {"name": "storage.type.section.dale"},
                      "2": {"name": "punctuation.section.block.begin.dale"}},
    "end": r"\}", "endCaptures": {"0": {"name": "punctuation.section.block.end.dale"}},
    "name": "meta.signature.dale",
    "patterns": inc("comment", "modifier") + [
        # result sort
        {"begin": "->", "beginCaptures": {"0": {"name": "keyword.operator.arrow.dale"}},
         "end": "(?=;)", "patterns": inc("comment", "sort")},
        # argument sorts
        {"begin": r"\(", "end": r"\)",
         "beginCaptures": {"0": {"name": "punctuation.section.parens.begin.dale"}},
         "endCaptures": {"0": {"name": "punctuation.section.parens.end.dale"}},
         "patterns": inc("comment", "sort")},
        # generic parameters
        {"begin": "<", "end": ">",
         "beginCaptures": {"0": {"name": "punctuation.definition.generic.begin.dale"}},
         "endCaptures": {"0": {"name": "punctuation.definition.generic.end.dale"}},
         "patterns": inc("comment", "sort")},
        # binder spec {S: 0, 1}
        {"begin": r"\{", "end": r"\}",
         "beginCaptures": {"0": {"name": "punctuation.section.binder.begin.dale"}},
         "endCaptures": {"0": {"name": "punctuation.section.binder.end.dale"}},
         "name": "meta.binder.dale",
         "patterns": inc("comment", "number") + [
             {"name": "punctuation.separator.colon.dale", "match": ":"}] + inc("sort")},
        {"name": "punctuation.terminator.dale", "match": ";"},
        {"name": "entity.name.function.dale", "match": ID}]}

# \rules { name { ... } ... }
repo["rule-body"] = {"begin": r"\{", "end": r"\}",
    "beginCaptures": {"0": {"name": "punctuation.section.block.begin.dale"}},
    "endCaptures": {"0": {"name": "punctuation.section.block.end.dale"}},
    "name": "meta.rule.body.dale",
    "patterns": inc("comment") + [
        {"begin": r"(\\schemaVar)\s+(" + ID + r")\s*(:)",
         "beginCaptures": {"1": {"name": "keyword.other.clause.dale"},
                      "2": {"name": "variable.parameter.schema.dale"},
                      "3": {"name": "punctuation.separator.colon.dale"}},
         "end": ";", "endCaptures": {"0": {"name": "punctuation.terminator.dale"}},
         "name": "meta.schemavar.dale", "patterns": inc("comment", "sort")},
        # \skolemVar[definitional] sk: S;
        {"begin": r"(\\skolemVar)\s*(?:(\[)\s*(" + ID + r")\s*(\]))?\s*(" + ID + r")\s*(:)",
         "beginCaptures": {"1": {"name": "keyword.other.clause.dale"},
                      "2": {"name": "punctuation.definition.attribute.begin.dale"},
                      "3": {"name": "storage.modifier.dale"},
                      "4": {"name": "punctuation.definition.attribute.end.dale"},
                      "5": {"name": "variable.parameter.schema.dale"},
                      "6": {"name": "punctuation.separator.colon.dale"}},
         "end": ";", "endCaptures": {"0": {"name": "punctuation.terminator.dale"}},
         "name": "meta.schemavar.dale", "patterns": inc("comment", "sort")},
        # \sortVar S;
        {"begin": r"(\\sortVar)\b", "beginCaptures": {"1": {"name": "keyword.other.clause.dale"}},
         "end": ";", "endCaptures": {"0": {"name": "punctuation.terminator.dale"}},
         "name": "meta.sortvar.dale", "patterns": inc("comment", "sort")},
        # \varcond(\notFreeIn(b, 1), \isNumberLiteral(d))
        {"begin": r"(\\varcond)\s*(\()",
         "beginCaptures": {"1": {"name": "keyword.other.clause.dale"},
                           "2": {"name": "punctuation.section.parens.begin.dale"}},
         "end": r"\)", "endCaptures": {"0": {"name": "punctuation.section.parens.end.dale"}},
         "name": "meta.varcond.dale",
         "patterns": [{"name": "support.function.varcond.dale",
                       "match": r"\\(?:notFreeIn|isNumberLiteral)\b"}] + inc("expression")},
        {"match": r"(\"[^\"\n]*\")\s*(:)",
         "captures": {"1": {"name": "string.quoted.double.label.dale"},
                      "2": {"name": "punctuation.separator.colon.dale"}}}]
      + inc("clause-keyword", "expression")}
repo["rules-block"] = block("rules", inc("comment") + [
    {"begin": r"\b(" + ID + r")\b",
     "beginCaptures": {"1": {"name": "entity.name.function.rule.dale"}},
     "end": r"(?<=\})", "name": "meta.rule.dale",
     "patterns": inc("comment", "rule-body")}], "meta.rules.dale")

# Parameter lists `(name: Ty, ...)` of rulesets and cost functions.
repo["params"] = {"begin": r"\(", "end": r"\)",
    "beginCaptures": {"0": {"name": "punctuation.section.parens.begin.dale"}},
    "endCaptures": {"0": {"name": "punctuation.section.parens.end.dale"}},
    "patterns": inc("comment") + [
        {"match": r"\b(" + ID + r")\s*(:)",
         "captures": {"1": {"name": "variable.parameter.dale"},
                      "2": {"name": "punctuation.separator.colon.dale"}}},
        {"name": "punctuation.separator.comma.dale", "match": ","}] + inc("sort")}

# \rulesets { [extend|override] name[(params)] [\stage(s)] { guard g; expr } }
repo["rulesets-block"] = block("rulesets", inc("comment") + [
    {"begin": r"(?:\b(extend|override)\s+)?\b(" + PATH + r")",
     "beginCaptures": {"1": {"name": "keyword.other.dale"},
                       "2": {"name": "entity.name.function.ruleset.dale",
                             "patterns": [{"name": "punctuation.separator.path.dale", "match": "::"}]}},
     "end": r"(?<=\})", "name": "meta.ruleset.dale",
     "patterns": inc("comment") + [
         {"match": r"(\\stage)\s*(\()\s*(" + ID + r")\s*(\))",
          "captures": {"1": {"name": "keyword.other.clause.dale"},
                       "2": {"name": "punctuation.section.parens.begin.dale"},
                       "3": {"name": "entity.name.tag.stage.dale"},
                       "4": {"name": "punctuation.section.parens.end.dale"}}}]
       + inc("params", "brace-expr")}], "meta.rulesets.dale")

# \costs { const NAME: Ty = expr; fn name(params) -> Ty { expr } }
repo["costs-block"] = block("costs", inc("comment") + [
    {"begin": r"\b(const)\s+(" + ID + r")\s*(:)",
     "beginCaptures": {"1": {"name": "storage.type.dale"},
                       "2": {"name": "variable.other.constant.dale"},
                       "3": {"name": "punctuation.separator.colon.dale"}},
     "end": ";", "endCaptures": {"0": {"name": "punctuation.terminator.dale"}},
     "name": "meta.const.dale",
     "patterns": [
         {"begin": r"\G", "end": "(?==)", "patterns": inc("comment", "sort")},
         {"match": "=", "name": "keyword.operator.assignment.dale"}] + inc("expression")},
    {"begin": r"\b(fn)\s+(" + ID + r")",
     "beginCaptures": {"1": {"name": "storage.type.dale"},
                       "2": {"name": "entity.name.function.dale"}},
     "end": r"(?<=\})", "name": "meta.function.dale",
     "patterns": inc("comment", "params") + [
         {"begin": "->", "beginCaptures": {"0": {"name": "keyword.operator.arrow.dale"}},
          "end": r"(?=\{)", "patterns": inc("comment", "sort")}] + inc("brace-expr")}],
    "meta.costs.dale")

# \termorder { \literal a, b < c < d; \sort bool; }
repo["termorder-block"] = block("termorder", inc("comment") + [
    {"begin": r"(\\literal)\b", "beginCaptures": {"1": {"name": "keyword.other.clause.dale"}},
     "end": ";", "endCaptures": {"0": {"name": "punctuation.terminator.dale"}},
     "name": "meta.termorder.literal.dale",
     "patterns": inc("comment") + [
         {"name": "keyword.operator.comparison.dale", "match": "<"},
         {"name": "punctuation.separator.comma.dale", "match": ","},
         {"name": "punctuation.separator.path.dale", "match": "::"},
         {"name": "entity.name.namespace.dale", "match": ID + r"(?=\s*::)"},
         {"name": "entity.name.function.dale", "match": ID}]},
    {"begin": r"(\\sort)\b", "beginCaptures": {"1": {"name": "keyword.other.clause.dale"}},
     "end": ";", "endCaptures": {"0": {"name": "punctuation.terminator.dale"}},
     "name": "meta.termorder.sort.dale",
     "patterns": inc("comment") + [
         {"name": "keyword.operator.comparison.dale", "match": "<"}] + inc("sort")},
    {"include": "#unknown-keyword"}], "meta.termorder.dale")

# \triggers { \conjunction and; \branches ifThenElse(1, 2); }
repo["triggers-block"] = block("triggers", inc("comment") + [
    {"begin": r"(\\(?:quantifiers|conjunction|disjunction|negation|truth|forbidden|preferEnclosing"
              r"|branches|opaque|equality|comparisons|arithmetic|numerals|digits))\b",
     "beginCaptures": {"1": {"name": "keyword.other.clause.dale"}},
     "end": ";", "endCaptures": {"0": {"name": "punctuation.terminator.dale"}},
     "name": "meta.trigger.dale",
     "patterns": inc("comment") + [
         {"begin": r"\(", "end": r"\)",
          "beginCaptures": {"0": {"name": "punctuation.section.parens.begin.dale"}},
          "endCaptures": {"0": {"name": "punctuation.section.parens.end.dale"}},
          "patterns": inc("comment", "number") + [
              {"name": "punctuation.separator.comma.dale", "match": ","}]},
         {"name": "punctuation.separator.comma.dale", "match": ","},
         {"name": "punctuation.separator.path.dale", "match": "::"},
         {"name": "entity.name.namespace.dale", "match": ID + r"(?=\s*::)"},
         {"name": "entity.name.function.dale", "match": ID}]},
    {"include": "#unknown-keyword"}], "meta.triggers.dale")

# \options { quantifierSplitting = none | \default nonSplitting | splitting; }
repo["options-block"] = block("options", inc("comment") + [
    {"begin": r"\b(" + ID + r")\s*(=)",
     "beginCaptures": {"1": {"name": "variable.other.option.dale"},
                       "2": {"name": "keyword.operator.assignment.dale"}},
     "end": ";", "endCaptures": {"0": {"name": "punctuation.terminator.dale"}},
     "name": "meta.option.dale",
     "patterns": inc("comment") + [
         {"name": "storage.modifier.default.dale", "match": r"\\default\b"},
         {"name": "punctuation.separator.alternative.dale", "match": r"\|"},
         {"name": "constant.other.option-value.dale", "match": ID}]},
    {"include": "#unknown-keyword"}], "meta.options.dale")

# \settings { quantifierSplitting = splitting; } (in a \problem)
repo["settings-block"] = block("settings", inc("comment") + [
    {"begin": r"\b(" + PATH + r")\s*(=)",
     "beginCaptures": {"1": {"name": "variable.other.option.dale",
                             "patterns": [{"name": "punctuation.separator.path.dale", "match": "::"}]},
                       "2": {"name": "keyword.operator.assignment.dale"}},
     "end": ";", "endCaptures": {"0": {"name": "punctuation.terminator.dale"}},
     "name": "meta.setting.dale",
     "patterns": inc("comment") + [
         {"name": "constant.other.option-value.dale", "match": ID}]}], "meta.settings.dale")

# \problem { \use ...; ante ==> succ }
repo["problem-block"] = {"begin": r"(\\problem)\s*(\{)",
    "beginCaptures": {"1": {"name": "keyword.other.declaration.dale"},
                      "2": {"name": "punctuation.section.block.begin.dale"}},
    "end": r"\}", "endCaptures": {"0": {"name": "punctuation.section.block.end.dale"}},
    "name": "meta.problem.dale",
    "patterns": inc("use", "comment", "settings-block", "unknown-keyword") + [
        # explicit generic arguments: all<int>(..)
        {"begin": r"(?<=[A-Za-z0-9_])\s*(<)", "end": ">",
         "beginCaptures": {"1": {"name": "punctuation.definition.generic.begin.dale"}},
         "endCaptures": {"0": {"name": "punctuation.definition.generic.end.dale"}},
         "patterns": inc("sort")}] + inc("expression")}

# The body of a theory or inline module: the top-level patterns again.
repo["item-block"] = {"begin": r"\{", "end": r"\}",
    "beginCaptures": {"0": {"name": "punctuation.section.block.begin.dale"}},
    "endCaptures": {"0": {"name": "punctuation.section.block.end.dale"}},
    "patterns": [{"include": "$self"}]}

top = inc("comment", "string", "use", "problem-block", "sorts-block", "signature-block",
          "rules-block", "rulesets-block", "costs-block", "termorder-block",
          "triggers-block", "options-block", "module-keyword",
          "section-keyword", "clause-keyword", "modifier", "unknown-keyword",
          "item-block", "expression")
g = {"$schema": "https://raw.githubusercontent.com/martinring/tmlanguage/master/tmlanguage.json",
     "name": "DaLe", "scopeName": "source.dale", "fileTypes": ["dale"],
     "patterns": top, "repository": repo}
json.dump(g, open(sys.argv[1], "w"), indent=2)
