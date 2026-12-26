# Changing these files

Every file here describes one release of ponyc, and every change should
make the description closer to what that release does.  ponyc is the
authority: when a rule and ponyc disagree, the rule changes, even where
ponyc seems wrong (then the rule says so in a comment, and the case goes
in the release's `.divergences` file).

## How a change is checked

1. `tools/lint`: every file still reads, and names its release.
2. `tools/check-with NAME [CHECKOUT]` for each implementation that
   reads what changed.  It copies the implementation (the commit
   `tools/implementations` pins, or a checkout of yours) to a temporary
   directory, puts this working tree's files in its `spec/`, and runs
   its tests.  With `--ponyc PONYC-CHECKOUT` (a checkout of the release
   the files describe), the checks that need ponyc's packages or tests
   run too.

   ```
   tools/check-with --ponyc ~/src/ponyc-0.78.2 shanks
   tools/check-with --ponyc ~/src/ponyc-0.78.2 --trace /tmp/t.trace shanks
   tools/check-with --ponyc ~/src/ponyc-0.78.2 --trace /tmp/t.trace schanks ~/src/schanks
   ```

   Shanks makes the trace of ponyc's tests that the others replay, and
   checks that the goals file is what the rules give.  Schanks replays
   the trace, compares its checker and the goals with Shanks's answers,
   parses with the grammar, and audits the rules.

3. Continuous integration (`.github/workflows/check.yml`) does the same
   for every push and pull request, for each implementation with a
   public repository and a pinned commit.

A change that needs an implementation to change too (a new judgment, an
operation, a new vocabulary word, a new format) is made in both:

- work with the implementation's `spec/` replaced by a link to your
  checkout of this repository (`tools/update-spec --link` in Schanks);
- commit here first, then in the implementation, copying the files
  whole at that commit;
- move the implementation's pin in `tools/implementations` forward, so
  that the checks use a version that understands the change.

An implementation that has not caught up yet keeps its pin; its checks
then say where it disagrees, which is how the others learn what to
change.

## Changing a format

The formats (`rules-format-4.md` and the rest) are shared by every
implementation, so a change to one is agreed among them before it is
made, and a format whose meaning changes gets a new version number, as
`rules-format-4.md` did after `rules-format-3.md`.

## Files made by machine

`pony-VERSION.grammar` is made by `tools/ponyc-grammar` from ponyc's
source and is never edited by hand; the conformance corpus and manifest
are made by `tools/conformance --make`.  The goals file is made by
Shanks (`make rules`) from the rules, and `tools/check-with shanks`
says when it is out of date.  The coverage, sources, errors and audit
files are made by Schanks's tools, which need its rules engine.

## Moving to another release of ponyc

Inside a release's directory, only the files' headers (`(pony
"VERSION")`, `(ponyc "VERSION")`, the grammar's `(source ...)`) and the
README's title name the release; comments say "ponyc", and refer to a
sibling file as "the .errors file", not by its full name.  Then the new
directory's diff against the old one shows only what changed in ponyc
(`tools/lint` checks this).

A new release gets a new directory, `pony-VERSION/`, made by copying the
last one and checking each file against the new release, rather than
edits to the old one: a description of 0.78.2 should go on meaning what
it meant.
