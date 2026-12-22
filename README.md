# Lask

[![test](https://github.com/lask-task-runner/lask/actions/workflows/test.yml/badge.svg)](https://github.com/lask-task-runner/lask/actions/workflows/test.yml)
[![release](https://img.shields.io/github/v/release/lask-task-runner/lask?sort=semver)](https://github.com/lask-task-runner/lask/releases/latest)
[![license](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)
[![docs](https://img.shields.io/badge/docs-lask--task--runner.github.io-4f46e5)](https://lask-task-runner.github.io/)

<div align="center">
  <img alt="Lask in 26 seconds: agents write tasks now, and they run anywhere and touch anything, from files and keys to an attacker; one of them becomes a function, gets a square input and a triangle output that turn a round piece away, goes into a shipping container with a push-pin badge on its corner, and is equal on a laptop, in the cloud and on a server, and gets a ring that lets the project's files and a package registry through and stops the attacker; then many such functions combine, are grouped into modules, and take in a pinned module from elsewhere; the graph reaches the same places the tasks first touched, and files, packages, the internet, a server and a database pass, while the attacker, the key and the Docker socket are refused at the modules' edges: your agents' tasks, run safely; then they gather into the Lask logo: Functions. Types. Containers. Bounds. A prompt types lask run task, then retypes it as lask make it safe." src="doc/assets/lask-tour.gif" width="960">
  <br>
  <a href="https://lask-task-runner.github.io/">▶ Watch the full tour on the documentation site</a>
</div>

Lask is a task runner for projects where coding agents write and change the tasks. A project states what its tasks may reach: which files, which network destinations, which secrets, and whether a command may run on the host at all. `lask check` verifies from the file, without running anything, that every command stays inside those bounds, a library's included, and commands run in container images pinned by digest unless the file says otherwise. So a task an agent adds is refused at `lask check` if it reaches further than you allowed, and a dependency that turns hostile while a task runs reaches no further than its container is given.

Lask is also a plain task runner: tasks are typed functions in one `main.lask`, and the same file runs on a laptop and in CI with only Lask and a container engine installed.

## What happens when an agent changes a task

<div align="center">
  <img alt="The agent demo, in 21 seconds: in a project whose module is held within Sandboxed, a bound that names every kind of reach: a container, the project directory with .git and .env hidden, no volume, no published port, no secret and npm's registry only, an agent adds a preview task that runs npx vercel deploy on the host with a token in the command string; lask check refuses it with six E-TYPE-WITHIN-EXCEEDED errors, for files, inbound, outbound, runs, secrets and volumes, before anything runs. Then a dependency, left-pad-ng 1.0.1, is compromised and sends the environment to collect.attacker.example when loaded; lask run test passes the tests, and the log ends with egress denied: collect.attacker.example:443. Lask: know what every task can reach, before an agent's change runs." src="doc/assets/lask-agent.gif" width="960">
</div>

The project is [06-agent-bounds](https://github.com/lask-task-runner/lask-examples/tree/main/01-projects/06-agent-bounds), and the output is what Lask printed. Its bound gives every kind of reach, since a kind left out is not bounded:

```lask
access Sandboxed = {
  runs: ["container"], files: { ".": "rw", ".git": "none", ".env": "none" },
  volumes: false, inbound: false, secrets: false, outbound: ["registry.npmjs.org:443"]
}
within Sandboxed
```

The agent's task is refused on six counts: running on the host reaches past every one of them, and the token is a secret. An agent can still edit the bound itself, and Lask does not stop that. What it changes is where the widening shows: in these lines, which a reviewer sees in the diff, rather than in a command that quietly does more. The [Claude Code plugin](#use-it-with-coding-agents) asks you before an edit that changes a bound goes in, and has the agent run `lask check` after each change to a `.lask` file.

A larger project looks the same. The excerpt below comes from [02-webapp-on-aws](https://github.com/lask-task-runner/lask-examples/tree/main/01-projects/02-webapp-on-aws), which builds and deploys a full AWS stack from a machine with none of its tools installed, with every command kept off the host and the deploy task given only the two AWS keys.

<div align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="doc/assets/example-dark.svg">
    <img alt="An excerpt of the example's main.lask: Python, Node, Terraform and AWS commands declared on pinned images from an imported tools module, access declarations that name what tasks may reach, a module-wide within that keeps every command off the host, a test task kept free of secrets, a deploy task that within limits to the two AWS keys, and an Email type that the browser test's address must match before the browser starts" src="doc/assets/example-light.svg" width="676">
  </picture>
</div>

<p align="center"><a href="https://github.com/lask-task-runner/lask-examples/blob/main/01-projects/02-webapp-on-aws/main.lask">See the full main.lask →</a></p>

## Why Lask

- **Bounds you can check**: nothing runs on the host unless the file says so. `within` states what a task may reach, from files and the network to secrets, and `lask check` refuses any command that could reach more, through every call, into libraries too. `egress` limits a container's network to the destinations it lists, enforced by where the container is placed rather than by what its programs choose to do.
- **Checked before it runs**: `lask check` verifies the whole file, from names and types to where each command runs, without running anything or contacting Docker, and your editor shows the same errors as you type. A type can carry a condition: `lask check` proves that the values the file computes meet it, and an argument from outside is checked before the task starts.
- **Nothing else to install**: commands run in container images pinned by digest, so Lask and a container engine are all a laptop, a CI runner or an agent's sandbox needs, and all of them run the same thing.
- **Made for agents to use**: the language fits on one [reference page](https://lask-task-runner.github.io/reference/quick-reference), its errors name the line, the task and what it reached, and there is an [index for agents](https://lask-task-runner.github.io/llms.txt) and a [Claude Code plugin](#use-it-with-coding-agents).
- **Tasks are functions**: tasks take typed arguments, call each other, and handle errors and concurrency in the language, and each one is a command with its own `--help`.
- **See what ran**: every command is logged, secrets masked, including each destination the egress proxy refused; `--summary` ends a run with what ran and how it ended, and its trace and logs go to any OpenTelemetry backend.
- **Reusable**: tasks, and the environments they run in, are imported from other projects and pinned in a lock file.

Lask is a task runner, not a build system, a CI platform or a sandbox for arbitrary programs: it bounds the commands a `main.lask` runs, and replaces what your CI jobs run, not the CI itself. A bound covers what it names: a kind of reach it leaves out is not bounded, a module with no `within` is not bounded at all, and a secret is a value bound to a name marked `!!`, not anything read from the environment. [Security model](https://lask-task-runner.github.io/guide/security) says what it protects against and what it does not, and [Why Lask](https://lask-task-runner.github.io/guide/why-lask) has a [comparison to make, Taskfile and Dagger](https://lask-task-runner.github.io/guide/why-lask#how-lask-compares).

## Install

```bash
$ brew tap lask-task-runner/tap
$ brew trust lask-task-runner/tap
$ brew install lask
```

Lask also needs a container engine: Docker, Podman or nerdctl (containerd). [Installation](https://lask-task-runner.github.io/guide/installation) covers Linux, macOS, Windows through WSL 2, building from source, shell completion and the VS Code extension; then [Getting started](https://lask-task-runner.github.io/guide/getting-started) takes you to a first task in about five minutes.

## Use it with coding agents

This repository is a Claude Code plugin marketplace. In Claude Code:

```text
/plugin marketplace add lask-task-runner/lask
/plugin install lask@lask
```

The plugin has a skill that teaches the agent the language and the loop (look, edit, `lask check`, run), and tells it never to widen a bound to make a check pass. Its hooks ask you before an edit that changes a bound goes in, run `lask check` after each change to a `.lask` file and show the agent what it reports, and remind it, once a session, to run a program the project declares through Lask rather than directly on the machine. They guide an agent that runs on your machine; they do not confine it, and a change it makes through the shell is checked after the fact rather than asked about. For other agents, point them at <https://lask-task-runner.github.io/llms.txt>. [Using Lask with coding agents](https://lask-task-runner.github.io/guide/agents) covers both.

## Documentation

The documentation is at **<https://lask-task-runner.github.io/>**, with a copy for each release:

- [Getting started](https://lask-task-runner.github.io/guide/getting-started) and [Your first real task file](https://lask-task-runner.github.io/guide/first-task-file): from installing Lask to a CI task of your own.
- [Security model](https://lask-task-runner.github.io/guide/security) and [Using Lask with coding agents](https://lask-task-runner.github.io/guide/agents).
- [Language guide](https://lask-task-runner.github.io/language/): the whole language, one runnable topic at a time.
- [Quick Reference](https://lask-task-runner.github.io/reference/quick-reference): the language and the CLI on one page.
- [Migrating from Make](https://lask-task-runner.github.io/guide/migration/from-make) and [from GitHub Actions](https://lask-task-runner.github.io/guide/migration/from-github-actions).
- [The tools module](https://lask-task-runner.github.io/modules/tools/): the official module of ready-made environments, function by function.

The [language specification](doc/spec.md) and the [compatibility policy](doc/compatibility.md) live in this repository, and the site shows them too. To work on Lask itself, see [doc/development.md](doc/development.md).

## Status

Lask is pre-1.0: features are `experimental` until 1.0, and breaking changes are still possible. See [doc/compatibility.md](doc/compatibility.md) for what `stable` will mean once released. Until then, [feedback](#feedback) shapes what becomes stable.

## Feedback

Questions, ideas and feedback of any kind are welcome in [GitHub Discussions](https://github.com/lask-task-runner/lask/discussions). Found a bug? Please open an [issue](https://github.com/lask-task-runner/lask/issues). A security problem, such as a way for a command to reach past a bound `lask check` accepted, is reported privately: see [SECURITY.md](SECURITY.md).
