# Lask

[![test](https://github.com/lask-task-runner/lask/actions/workflows/test.yml/badge.svg)](https://github.com/lask-task-runner/lask/actions/workflows/test.yml)
[![release](https://img.shields.io/github/v/release/lask-task-runner/lask?sort=semver)](https://github.com/lask-task-runner/lask/releases/latest)
[![license](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)
[![docs](https://img.shields.io/badge/docs-lask--task--runner.github.io-4f46e5)](https://lask-task-runner.github.io/)

<div align="center">
  <img alt="Lask in 26 seconds: tasks run anywhere and touch anything, from files and keys to an attacker; one of them becomes a function, gets a square input and a triangle output that turn a round piece away, goes into a shipping container with a push-pin badge on its corner, and is equal on a laptop, in the cloud and on a server, and gets a ring that lets the project's files and a package registry through and stops the attacker; then many such functions combine, are grouped into modules, and take in a pinned module from elsewhere; the graph reaches the same places the tasks first touched, and files, packages, the internet, a server and a database pass, while the attacker, the key and the Docker socket are refused at the modules' edges; then they gather into the Lask logo: Functions. Types. Containers. Bounds. A prompt types lask run task, then retypes it as lask make it simple." src="doc/assets/lask-tour.gif" width="960">
  <br>
  <a href="https://lask-task-runner.github.io/">▶ Watch the full tour on the documentation site</a>
</div>

Lask (lambda + task) is a task runner with a small language behind it, giving automation what shell scripts and CI YAML never had: portability, reproducibility, and verification before anything runs.

Lask is for anyone who finds Makefiles and Taskfiles not quite enough, and Dagger too much. The first are screwdrivers from the kitchen drawer; the second, a factory floor of your own to operate — its own engine, its own SDK, a general-purpose language and its entire ecosystem. Lask is the garage in between: install Docker and Lask, and you have everything you need.

The excerpt below comes from [example/01-projects/02-webapp-on-aws](example/01-projects/02-webapp-on-aws), which builds and deploys a full AWS stack from a machine with none of its tools installed.

<div align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="doc/assets/example-dark.svg">
    <img alt="An excerpt of the example's main.lask: Python, Node, Terraform and AWS commands declared on pinned images from an imported tools module, access declarations that name what tasks may reach, a module-wide within that keeps every command off the host, a one-line unit-test task, a test task kept free of secrets, and a deploy task that within limits to the two AWS keys" src="doc/assets/example-light.svg" width="676">
  </picture>
</div>

<p align="center"><a href="example/01-projects/02-webapp-on-aws/main.lask">See the full main.lask →</a></p>

## Why Lask

- **Tasks are functions**: tasks take typed arguments, call each other, and handle errors and concurrency in the language, and each one is a command with its own `--help`.
- **Checked before it runs**: `lask check` verifies the whole file, from names and types to where each command runs, before anything runs, and your editor shows the same errors as you type. A type can carry a condition, and `lask check` proves that every value the file makes satisfies it; a value from the command line is checked before the task starts (see below).
- **Nothing else to install**: a project is one `main.lask`, and every command runs in a container image pinned by digest, so Lask and a container engine are all a laptop or a CI runner needs, and both run the same thing.
- **Bounds you can check**: nothing runs on the host unless the file says so, and `within` states what a task may reach, from files and the network to secrets; `lask check` refuses any command that could reach more, in a library too.
- **See what ran**: every command is logged, secrets masked; `--summary` ends a run with what ran and how it ended, and its trace and logs go to any OpenTelemetry backend, or to Grafana on your machine with `lask otel serve`.
- **Reusable**: tasks, and the environments they run in, are imported from other projects and pinned in a lock file.

For example, a release task whose version and scan threshold must have the right form, from [example/01-projects/05-go-supply-chain](example/01-projects/05-go-supply-chain):

```lask
type Version = String where it == "dev" || regex_test(it, "^v[0-9]+\\.[0-9]+\\.[0-9]+$")
type Severity = String where contains_array(["negligible", "low", "medium", "high", "critical"], it)

release(--version: Version = "dev", --fail_on: Severity = "high"): Array<String> = ...
```

```console
$ lask run release --version 1.0
E-CLI-USAGE: the argument --version is "1.0", which does not satisfy 'it == "dev" || regex_test(it, "^v[0-9]+\\.[0-9]+\\.[0-9]+$")'
```

Nothing is built: the release fails in a moment instead of minutes in, and a version the file makes itself, such as `"#{version}-rc"`, is an error from `lask check`.

Lask is a task runner, not a build system or a CI platform: it replaces what your CI jobs run, not the CI itself. [Why Lask](https://lask-task-runner.github.io/guide/why-lask) covers all of this, with a [comparison to make, Taskfile and Dagger](https://lask-task-runner.github.io/guide/why-lask#how-lask-compares).

## Install

```bash
$ brew tap lask-task-runner/tap
$ brew trust lask-task-runner/tap
$ brew install lask
```

Lask also needs a container engine: Docker, Podman or nerdctl (containerd). [Installation](https://lask-task-runner.github.io/guide/installation) covers Linux, macOS, Windows through WSL 2, building from source, shell completion and the VS Code extension; then [Getting started](https://lask-task-runner.github.io/guide/getting-started) takes you to a first task in about five minutes.

## Documentation

The documentation is at **<https://lask-task-runner.github.io/>**, with a copy for each release:

- [Getting started](https://lask-task-runner.github.io/guide/getting-started) and [Your first real task file](https://lask-task-runner.github.io/guide/first-task-file): from installing Lask to a CI task of your own.
- [Language guide](https://lask-task-runner.github.io/language/): the whole language, one runnable topic at a time.
- [Quick Reference](https://lask-task-runner.github.io/reference/quick-reference): the language and the CLI on one page.
- [Migrating from Make](https://lask-task-runner.github.io/guide/migration/from-make) and [from GitHub Actions](https://lask-task-runner.github.io/guide/migration/from-github-actions).
- [The tools module](https://lask-task-runner.github.io/modules/tools/): the official module of ready-made environments, function by function.

The [language specification](doc/spec.md) and the [compatibility policy](doc/compatibility.md) live in this repository, and the site shows them too. To work on Lask itself, see [doc/development.md](doc/development.md).

## Status

Lask is pre-1.0: features are `experimental` until 1.0, and breaking changes are still possible. See [doc/compatibility.md](doc/compatibility.md) for what `stable` will mean once released. Until then, [feedback](#feedback) shapes what becomes stable.

## Feedback

Questions, ideas and feedback of any kind are welcome in [GitHub Discussions](https://github.com/lask-task-runner/lask/discussions). Found a bug? Please open an [issue](https://github.com/lask-task-runner/lask/issues).
