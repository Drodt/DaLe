# DaLe for VS Code

Syntax highlighting and language features for DaLe theory and problem files (`.dale`):

- **Diagnostics**: syntax errors, name resolution, sort and cost checks of the front end, and
  (on open and save) the errors of lowering to `dale-logic` (signature, term order, triggers,
  problem) and the rules that cannot be loaded, as squiggles and in the Problems panel.
- **Go to definition** (Ctrl+click, F12) of sorts, operators, functions, predicates, schema
  and sort variables, rules, rulesets, cost constants, functions, parameters and locals,
  options and their values, theories and modules (also in `\use` paths, also into other files
  and the standard library).
- **Hover**: what a name is, its declaration (signature, sort, value) and the `//` comment
  above it.
- **Find references** (Shift+F12).
- **Rename** (F2) of sorts, operators, functions, predicates, rules, rulesets, cost constants and
  functions, options, theories, parameters, locals and schema variables: the declaration and
  every name that refers to it, in all files the open documents load (open files are edited in
  their buffers, others on disk). In a qualified path (`Prop::imp`) only the renamed segment
  changes. Renaming an alias (`d` of `\use T::c as d;`) renames the alias and its uses; renaming
  `c` keeps `as d`. The new name must be a name (`[a-zA-Z][a-zA-Z0-9_]*` or `_[a-zA-Z0-9]+`, not
  a keyword such as `let`, `in`, `top`). Refused: builtins and guards, modules loaded from their
  own file (`\module Name;`), the theories of the standard library (their names are their
  files), and declarations of the standard library unless the file being edited is itself a
  library file (`crates/dale-syn/std/*.dale`).
- **Document highlights**: the declaration and the uses of the name under the cursor in the file.
- **Outline and breadcrumbs**: modules, theories and the problem, their blocks (`\sorts`,
  `\operators`, `\rules`, `\rulesets`, `\costs`, `\termorder`, `\triggers`, `\options`,
  ...) and the declarations in them, with operator shapes, cost values and signatures, option
  values.
- **Workspace symbols** (Ctrl+T): the declarations of the open files and of everything they
  load (module files, the standard library), by name: exact matches first, then prefixes,
  substrings, and names that contain the characters of the query in order.
- **Code lenses**: "N references" above declarations and "used by K rules" above rulesets
  (rules that name them in `\rulesets(..)`); click one to see them. Off with
  `dale.codeLens.enabled`.

The language features come from the language server `dale-lsp` (`crates/dale-lsp`), which runs
the real front end (`dale-syn`) on every change. Highlighting works without it.

## Setup

1. Build the language server (in the repository root):

   ```sh
   cargo build -p dale-lsp --release
   ```

   The extension finds it through the setting `dale.server.path`, else as `dale-lsp` on the
   `PATH`, else as `target/release/dale-lsp` or `target/debug/dale-lsp` in a workspace folder;
   so opening the repository folder in VS Code is enough. To use it elsewhere, put it on the
   `PATH` (`cargo install --path crates/dale-lsp`) or set `dale.server.path`.

2. Build the extension (in this folder):

   ```sh
   npm install
   npm run compile
   ```

3. Install it: either symlink the folder into your extensions directory and reload VS Code
   (`Developer: Reload Window`):

   ```sh
   ln -s "$PWD" ~/.vscode/extensions/dale
   ```

   or build and install a `.vsix`:

   ```sh
   npx @vscode/vsce package          # writes dale-0.1.0.vsix
   code --install-extension dale-0.1.0.vsix
   ```

   (`vsce` warns about the missing `repository` field; answer `y`.)

After rebuilding the server, run `DaLe: Restart Language Server` from the command palette. The
server's log is in the output channel `DaLe`; set `dale.trace.server` to `messages` to see the
protocol traffic.

### Limits

- The parser does not recover: a file with a syntax error shows only that error, and has no
  definitions or hovers until it parses again.
- With resolve errors, the cost and sort checks do not run (they need every name resolved);
  all resolve errors are shown.
- Errors of lowering to `dale-logic` are only computed on open and save.
- Every open file is analyzed as a main file. A module file (`\module Name;`) that names
  theories of the file that loads it shows errors when opened on its own.
- Rename, workspace symbols and the counts of code lenses see the open files and what they
  load, not other files of the workspace: a file that uses a renamed declaration is only
  updated if it is open (or loaded by an open file). Names in a file with a syntax error are
  not found, and rename does not check that the new name is free (the diagnostics show a
  clash afterwards).
- The outline is empty while the file has a syntax error.
- Go to definition on `std` (the library module) goes nowhere; on its theories it opens the
  files in `crates/dale-syn/std/` of the source tree the server was built from.

## Highlighting

The grammar covers:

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
