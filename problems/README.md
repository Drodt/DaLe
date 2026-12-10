# Problem collection

Run by `crates/dale-strategy/tests/run_all_proofs.rs` (`cargo test -p dale-strategy --test run_all_proofs`).
Where a file lies says what is expected of it:

* `provable/`: `.dale` problems the strategy must prove;
* `not-provable/`: `.dale` problems it must not prove;
* `loadable/`: files that must load (proof files, once supported).

Subfolders only group the files. A problem sets strategy options with `\settings`.

The problems so far are ported from KeY's `key.ui/examples/standard_key/` (the source path is in
the first line of each file). `../problems-pending/` has the ported problems that DaLe cannot
prove yet; move them here once it can. `../problems-slow/` has those it proves, but too slowly for
every test run.
