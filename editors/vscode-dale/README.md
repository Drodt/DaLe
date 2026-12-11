# DaLe syntax highlighting for VS Code

Syntax highlighting for DaLe theory and problem files (`.dale`, and the older `.theokey`).

It covers:

- `// line comments` and `"strings"` (display names, goal labels)
- declarations: `\theory`, `\module`, `\problem`, `\use` (with `::*`, `::{..}`, `as`)
- sections: `\sorts`, `\operators`, `\functions`, `\predicates`, `\rules`, `\rulesets`, `\costs`, ...
- modifiers: `\rigid`, `\unique`, `\skolem`, `\boundVar`, `\formula`, `\meta`, `\top`
- rule clauses: `\schemaVar`, `\assumes`, `\find`, `\replacewith`, `\add`, `\closegoal`,
  `\rulesets(..)`, `\displayname`, `\stage`, `\extends`
- cost language: `const`, `fn`, `let`, `if`/`else`, `in`, `guard`, `extend`, `override`, `top`,
  integer and float literals, `|| && ! == != <= >= < > + - * =`
- `==>` and `->`
- names in context: sort names as types, declared operators/functions/predicates, rule and
  ruleset names, schema variables, cost parameters, `CONSTANTS`, calls `f(..)`
- an unknown `\keyword` is marked as invalid

The keyword lists come from `crates/dale-syn/src/dl_theory.lalrpop`. When the grammar gains a
keyword, add it in `syntaxes/generate.py` and regenerate (see below).

## Install locally

Either symlink the folder into your extensions directory and reload VS Code
(`Developer: Reload Window`):

```sh
ln -s "$PWD" ~/.vscode/extensions/dale-syntax
```

or build and install a `.vsix`:

```sh
npx @vscode/vsce package          # writes dale-syntax-0.1.0.vsix
code --install-extension dale-syntax-0.1.0.vsix
```

(`vsce` warns about the missing `repository` field; answer `y`.)

## Editing the grammar

`syntaxes/dale.tmLanguage.json` is generated; edit `syntaxes/generate.py` instead:

```sh
python3 syntaxes/generate.py syntaxes/dale.tmLanguage.json
```

To check the result outside VS Code, tokenize a file and print every token's scope:

```sh
cd test && npm i vscode-textmate vscode-oniguruma
node tokenize.js ../syntaxes/dale.tmLanguage.json sample.dale full
```

Without `full` it prints only the final rule-stack depth (1 means every block was closed) and
any token marked invalid. Inside VS Code, `Developer: Inspect Editor Tokens and Scopes` shows
the scope under the cursor.
