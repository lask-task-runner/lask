# Development

How to build, test and release Lask. For the language itself, see the [specification](spec.md); for what a release may change, the [compatibility policy](compatibility.md).

## Setup

You need [Stack](https://docs.haskellstack.org/) (through [GHCup](https://www.haskell.org/ghcup/) or `brew install haskell-stack`), Docker, and a `lask` binary to run the tasks in [main.lask](../main.lask). The first `lask run install` below gives you one from this checkout; until then, `stack --local-bin-path ~/.local/bin install`, after building Z3 as below, does the same.

The examples are a repository of their own, [lask-examples](https://github.com/lask-task-runner/lask-examples), held here as the submodule `example/`; the tests, the smoke tests and the `edsl-example` suite read it. Clone with `--recurse-submodules`, or in a checkout you already have:

```console
$ git submodule update --init
```

lask links [Z3](https://github.com/Z3Prover/z3) statically: it proves refinements (spec 4.7). Build it once before the first `stack build`, and again whenever [tools/z3/build.sh](../tools/z3/build.sh) pins a new version:

```console
$ tools/z3/build.sh        # Z3's static library into .z3/lib/libz3-<os>.a; needs CMake, Python 3 and a C++20 compiler
```

The version is pinned because the prover's answers are part of what `lask check` reports, and the same program has to get the same answers on every machine (spec 4.7). The tasks of main.lask run the script first. Their `docker` environment is built from [tools/dev-image/Dockerfile](../tools/dev-image/Dockerfile): Debian 13 with Stack and GHC 9.10.3, since Z3 5 needs a C++20 compiler with `<format>` (GCC 13 or later), and no official haskell image is on a Debian that has one. `lask sync` builds it.

To see what the prover asks Z3, set `LASK_PROVER_TRACE` to a directory: each query is written there as `query-N.smt2`, with Z3's answer at its end. The scripts run as they are in any Z3 of the pinned version.

Work happens on `dev`: branch from it, and open pull requests against it. `main` moves only when a release is made.

### Changing an example

`example/` is pinned to a commit of lask-examples, so an example changes there first: merge it into that repository's `main`, then move the pin here, where CI checks every example with the lask of the commit.

```console
$ git submodule update --remote example   # to the newest commit of lask-examples' main
$ git add example
```

When a change to the language and a change to the examples need each other, point the pin at the commit of the lask-examples branch while you work, and at the merged commit before merging here. The documentation site builds each version's language guide and examples from the commit pinned by that version, so an example reaches the site with the pin.

## Commands

The tasks wrap what you run day to day. [main.lask](../main.lask) publishes them in groups, each a module under [tasks/](../tasks): `test`, `completion`, `smoke`, `ci` and `release`, with `install` and `uninstall` on their own. `lask run --help` lists them all, `lask run test --help` those of one group, and `lask run test unit --help` describes one.

A task runs its commands in a container wherever it can. What stays on the host is what needs it: installing a binary for this machine, driving container engines and shells, git and gh with your credentials, and the CI build, whose binary and caches are the runner's.

```bash
$ lask sync                              # once: the images the tasks run in

$ lask run test all                      # every suite, in the Haskell image
$ lask run test all --env local          # the same on the host, with your own Stack
$ lask run test unit [--match Parser]    # unit tests only (test/unit): seconds, no binary, no engine
$ lask run test e2e [--match Cli.Help]   # end-to-end tests only (test/e2e): the built binary
$ lask run test doctest                  # doctests of app/ and src/ only
$ lask run test egress-proxy             # the egress proxy, in a Go image with no network

# one kind of test at a time (each also takes --env local)

$ lask run test corpus                   # the diagnostics corpus, test/unit/corpus
$ lask run test properties               # the QuickCheck properties of the syntax
$ lask run test golden [--accept]        # the golden outputs, test/e2e/golden; --accept rewrites them
$ lask run test spec                     # the lask blocks of doc/spec.md
$ lask run test examples [--offline]     # every project under example/
$ lask run test error-codes              # every error and advisory code, through the binary
$ lask run test completion-accuracy      # how often editor completion offers the name being written

$ lask run install                       # build and install lask into ~/.local/bin
$ lask run install --output /usr/local/bin
$ lask run completion install --shell zsh   # or bash, fish; prints the line your rc file still needs
$ lask run uninstall
$ lask run completion uninstall --shell zsh
```

Stack directly, for what the tasks do not cover:

```bash
$ stack build                            # compile only
$ stack test lask:lask-unit              # one suite: lask-unit or lask-e2e
$ stack test --ta '--match "Parser"'     # the hspec specs whose description matches
$ stack exec lask -- check               # the binary just built, without installing it
```

### Tests

Two hspec suites, and the doctests:

| Where | Suite | What it tests |
|---|---|---|
| `test/unit` | `lask-unit` | The library, called in process: no binary, no container engine. A spec mirrors the module it tests, `test/unit/Language/Lask/Lexer/LayoutSpec.hs` for `src/Language/Lask/Lexer/Layout.hs`. |
| `test/e2e` | `lask-e2e` | The built `lask` binary, run as a person or CI runs it. `Cli/` holds one spec per area of the command line; the rest check whole sets: every error code, every example, every spec example, the golden outputs. Some start containers; those that need an engine they cannot have use a fake one. |
| `test/support` | both | Helpers, never specs: `Support.Harness` (finding and running the binary, throwaway projects, the fake engine), `Support.FakeVault`, `Support.SyntaxGen` (QuickCheck generators of the syntax), `Support.EmbedTwin`, `Support.Pending` (`knownBug`, a test of a known bug). |
| `src`, `app` | doctests | The `>>>` examples in the documentation of functions. |

A new test goes in `lask-unit` unless it needs the binary. Two kinds of test are files rather than code:

- **`test/unit/corpus`**: programs that state their own diagnostics. A line ending in `// expect: E-A, W-B` expects those codes there, and every code reported must be expected; a file with none must check cleanly. A case is a `.lask` file, or a directory whose `main.lask` imports the files beside it. Add a case for each way a rule can be broken.
- **`test/e2e/golden`**: a directory per command line, with its `.lask` files, `args` (one per line) and `expected` (exit code, stdout, stderr, with the project's directory written `<dir>`). For output read whole: help, the `envs` tables, the text of diagnostics. `lask run test golden --accept` rewrites `expected` from the binary; read the diff before committing it.

**`LASK_TEST_SKIP_STATIC_WITHIN=1`** makes `run`, `eval` and `cmd` skip the static check of the access constraints (spec 10.11), leaving them to the run-time cross-check alone. It is for the tests of that check, which no program static verification accepts can break; nothing else sets it.

**Pending** means one of two things, and its message says which:

- A known bug, with its reproduction. A corpus case marks it with a first line `// pending: <reason>`, a spec with `knownBug`, which still runs it. It fails once it passes, so the mark goes with the fix.
- A test that needs the network, left pending with `LASK_TEST_OFFLINE=1`, as the macOS job runs.

**Completion accuracy** is measured, not tested: `lask run test completion-accuracy` takes every name a file under `example/` has written before, cuts it back to one and then two characters, asks the language server for completion there, and narrows and sorts the answer as an editor does. It prints, for each kind of position (an expression, a type, a member after a dot, a field of a literal, after `within`), how often the name is offered, offered first, and offered among the first five. Run it before and after a change to completion, and put the two tables in the pull request.

**Coverage** counts both suites, and with `LASK_TEST_TIX_DIR=<dir>` the runs of the binary the end-to-end tests start, each writing its own tix there; `ci test` sets it, and `ci coverage-report` sums them.

### What CI runs

[.github/workflows/test.yml](../.github/workflows/test.yml) runs on every push to every branch. It builds lask with `stack build --copy-bins --local-bin-path dist/bin`, then runs the `ci all` task with that binary, so a commit is checked by itself:

```bash
$ stack build --copy-bins --local-bin-path dist/bin
$ dist/bin/lask sync ci.all               # the image `ci cabal` runs in
$ dist/bin/lask run ci all               # what CI runs: everything below, in order
$ dist/bin/lask run ci cabal             # lask.cabal is what stack generates from package.yaml
$ dist/bin/lask run ci test              # unit tests with coverage, then doctests, on the host
$ dist/bin/lask run smoke colon-dir      # a containerized task from a directory with a colon in its path
$ dist/bin/lask run smoke completion     # the completion scripts, through bash, zsh and fish if present
$ dist/bin/lask eval --output text ci coverage-report   # per-module coverage, after ci test
```

A push whose files are exactly those of a push that already passed is not tested again: its `already-tested` job names the run that passed, and the test jobs are skipped. Merging a pull request that is up to date with `dev` is the usual case. It is tested all the same when it changes `stack.yaml`, `package.yaml` or `tools/z3/build.sh` on `dev`, whose run saves the caches every branch starts from. The run once a week on `dev` always tests, and so does one started by hand, which is how to test the same files again:

```bash
$ gh workflow run test.yml --ref BRANCH
```

`ci cabal` fails when `package.yaml` changed and the regenerated `lask.cabal` was not committed: commit it along with the change.

## Releasing

A release is version `X.Y.Z`, tagged `vX.Y.Z` on `main`. Each of the three repositories involved has release tasks, `release publish` here and `release` in the other two, run from a checkout on the host with git and an authenticated [gh](https://cli.github.com/). The documentation site's `release` asks you to type `release X.Y.Z` before it starts.

### 1. Check that `dev` is ready (this repository)

Before the version is bumped, on an up-to-date `dev`. Fix what a check finds through a pull request into `dev`, then go on.

**Documentation.** List what changed since the previous release, and for each change a user can see, make sure every place that describes it is up to date:

```bash
$ git fetch --tags origin
$ git log --first-parent vPREVIOUS..origin/dev   # vPREVIOUS: the latest release's tag
```

- this repository: [README.md](../README.md), and [doc/](.), above all [spec.md](spec.md), [compatibility.md](compatibility.md) and this file;
- [lask-task-runner.github.io](https://github.com/lask-task-runner/lask-task-runner.github.io), on its `main`: the pages written by hand, which are the Guide, with a migration guide when the release breaks programs, and the quick reference. `lask run dev` there shows them with the pages generated from this checkout. This has to be done before step 5, which freezes the site for the release.

**Haskell warnings.** GHC reports a warning only when it compiles the module, so an incremental build hides the ones already there. Build everything from the start, in a work directory of its own that leaves your usual build alone:

```bash
$ rm -rf .stack-work-warnings
$ stack --work-dir .stack-work-warnings build --test --bench --no-run-tests --no-run-benchmarks 2>&1 | tee .stack-work-warnings.log
$ grep 'warning:' .stack-work-warnings.log | grep -v '^ld: '   # must print nothing
```

The `ld: warning:` lines left out are the macOS linker's, not GHC's. Check that the build itself succeeded too. Git ignores the directory and the log.

**Dependabot alerts.** Each command must print nothing:

```bash
$ gh api --paginate 'repos/lask-task-runner/lask/dependabot/alerts?state=open' --jq '.[] | [.html_url, .security_advisory.summary] | @tsv'
$ gh api --paginate 'repos/lask-task-runner/lask-examples/dependabot/alerts?state=open' --jq '.[] | [.html_url, .security_advisory.summary] | @tsv'
```

An error is not a pass: it means the alerts are turned off or your token may not read them. An alert that does not apply is dismissed on GitHub with its reason. A fix in lask-examples reaches the release only when the pin moves ([Changing an example](#changing-an-example)).

**Examples.** With `example/` at the commit to be released, both must pass, with no example left pending:

```bash
$ git submodule update --init
$ lask sync                              # builds the image test examples runs in; not needed with --env local
$ lask run test examples                 # without --offline, which skips the ones with dependencies
$ stack test lask:edsl-example           # the Haskell example, on the host
```

`test examples` syncs without `--frozen`, so it does not notice a lock file that is out of date. Check those too; each line must end in `ok`:

```bash
$ git -C example ls-files '*lask.lock.json' | while read -r f; do
    (cd "example/$(dirname "$f")" && lask sync --frozen >/dev/null 2>&1 </dev/null && echo "$f ok" || echo "$f FAILED")
  done
```

`test examples` checks every project and runs the commands the language examples document, against a fake Docker. It does not run the tasks of `01-projects` in containers: run those by hand, as their READMEs say, for the projects that changed since the previous release.

### 2. Open the release pull request (this repository)

```bash
$ lask run release bump X.Y.Z
```

Switches to `dev` and pulls it, sets the version in [package.yaml](../package.yaml) and `lask.cabal`, commits `chore: bump version to X.Y.Z`, pushes `dev`, and opens the pull request from `dev` to `main`. Complete its description with the breaking changes since the previous release, and merge it once CI passes.

### 3. Build, publish and test the release (this repository)

Write the release notes to a file. They open with a paragraph on what the release is about, followed by sections of bullets, breaking changes first and fixes last; see [v0.8.0](https://github.com/lask-task-runner/lask/releases/tag/v0.8.0). Then:

```bash
$ lask run release publish X.Y.Z --notes notes.md
```

It checks that `main` declares `X.Y.Z` and that `vX.Y.Z` does not exist yet, then:

1. runs the **Release** workflow ([release.yml](../.github/workflows/release.yml)) on `main` and waits for it, about an hour. Each platform's job builds lask and runs the `release package` task, which writes the archives, a `.deb` on Linux and a `.sha256` beside each;
2. downloads the files into `dist/release`;
3. creates the GitHub release `vX.Y.Z` on `main` with the notes and the archives and `.deb`, which creates the tag;
4. runs the **Install test** workflow ([install-test.yml](../.github/workflows/install-test.yml)) against it and waits for it. It installs the release the way the [installation page](https://lask-task-runner.github.io/guide/installation) says to on each platform and runs [01-hello-world](https://github.com/lask-task-runner/lask-examples/tree/main/01-projects/01-hello-world).

If a workflow fails, the task stops there; fix the cause and run the remaining steps by hand, as the list above gives them.

### 4. Update the Homebrew formula ([homebrew-tap](https://github.com/lask-task-runner/homebrew-tap))

```bash
$ lask run release X.Y.Z
```

Rewrites `Formula/lask.rb` for `vX.Y.Z` and adds `Formula/lask@X.Y.Z.rb`, keg-only, for installing that version on its own, both with the `sha256` GitHub records for each archive, then commits and pushes `main`. Check it with `brew update && brew upgrade lask && lask version`.

### 5. Release the documentation ([lask-task-runner.github.io](https://github.com/lask-task-runner/lask-task-runner.github.io))

```bash
$ lask run release X.Y.Z X.Y+1.0
```

Names `X.Y.Z` in Getting started and Running in CI, tags that state `docs-X.Y.Z`, points `X.Y.Z` at the tag in `versions.json` and adds the next version on top, then pushes `main` and the tag. The tag `vX.Y.Z` from step 3 is what marks the version released on the site: the next deploy, at the latest the daily one, drops "(unreleased)" and sends `/` to it.
