---
name: lask
description: Write, change, check and run tasks in a Lask project, one with a main.lask. Use when the project has a main.lask or .lask files, when adding or changing a build, test, lint or deploy task there, when a lask command reports an error, or when asked to run one of the project's tasks.
---

# Working in a Lask project

Lask is a task runner. A project's tasks are typed functions in `main.lask`. Every command in them runs in an environment the file names, almost always a container image pinned by digest in `lask.lock.json`, and the file may declare bounds (`within`, `access`) on what each task can reach: host files, the network, secrets, the host itself. `lask check` proves the whole file stays inside those bounds before anything runs.

The bounds are the project owner's decision, not yours. Your job is to make tasks work inside them.

## The loop

1. Look before you edit:
   - `lask run --help` lists the tasks; `lask run <task> --help` shows one task's arguments and the images it needs.
   - `lask envs access` shows, for each environment, the files and network it reaches and whether the bounds covering it hold (`CHECK`).
   - Read `main.lask`: the `command { ... } on ...` declarations say which image provides each program, and `access` / `within` say what tasks may reach.
2. Edit `main.lask`.
3. Run `lask check`. It needs no network and runs nothing. Fix every error before going on. A Claude Code hook in this plugin runs it after each edit to a `.lask` file and shows you what it reports.
4. If you added or changed an image, or `lask.json` dependencies, run `lask sync`: it pulls images and writes `lask.lock.json`. `lask sync <function>` limits the images to those one function uses. `run` never pulls; a missing image is `E-IO-IMAGE-MISSING`.
5. Run with `lask run <task> [args]`. `lask run` prints nothing on stdout; use `lask eval <task>` to see a task's value.

Prefer the project's tasks, or `lask cmd <program> ...` for one declared program, to running `npm`, `pip`, `go`, `terraform` and the like directly on this machine. Run through Lask, they get the pinned image and the project's bounds; run directly, they get neither.

## The bounds: what not to do

When `lask check` reports `E-TYPE-WITHIN-EXCEEDED` (a task reaches past a bound) or `E-TYPE-WITHIN-UNPROVEN` (it cannot be shown to stay inside one), do not make it pass by widening what a task may reach. Without the user's explicit agreement, never:

- add or widen a `within` or an `access` declaration, or remove one;
- run a command on the host with `#local`;
- add `volumes`, set `network`, add `publish`, or add entries to `egress`;
- give a task a secret it was not given (`!!` parameters, `secrets: [...]`);
- read a run option with `get_env`, which leaves it unproven;
- pass a credential read with `get_env` or `find_env` without binding it to a name marked `!!` (`token!!: String = get_env("TOKEN")`). Only a `!!` value is a secret to Lask: an unmarked one is not bounded by `secrets` and not masked in the log.

A module with no `within` is not bounded at all, and a field an `access` or a `within` leaves out (`files`, `volumes`, `outbound`, `inbound`, `secrets`, `runs`) is not bounded either. Do not read "it passes `lask check`" as "it is safe" where there is no bound to check against.

Instead, say what the task needs that the bound refuses, quoting the error (it names the bound, the task, the line and the component: `files`, `volumes`, `outbound`, `inbound`, `secrets` or `runs`), and propose the narrowest change, for example one `egress` entry such as `"api.github.com:443"` rather than the default network. Let the user decide.

If a command fails at run time with `egress denied: <host>:<port>` on its stderr, the container tried to reach a destination its `egress` does not list. That may be a dependency doing what it should not. Report it; do not add the destination unless the user agrees it is needed.

## Writing tasks

```lask
// Which image provides each program. A command whose program has no
// declared environment is an error, never a fall back to the host.
command { "node", "npm" } on #node:24.21.0-alpine3.24{
  egress: ["registry.npmjs.org:443"], base_access: { ".": "rw", ".git": "none", ".env": "none" }
}

// A named bound, and the module held to it. A field left out is not bounded.
access Sandboxed = {
  runs: ["container"], files: { ".": "rw", ".git": "none", ".env": "none" },
  volumes: false, inbound: false, secrets: false, outbound: ["registry.npmjs.org:443"]
}
within Sandboxed

// A task: typed parameters, keyword ones with defaults (`lask run test --pattern x`).
test(--pattern: String = "."): String = $ npm test -- --test-name-pattern=#{pattern}

// Two commands at once.
ci() = do {
  a = async $ npm run lint
  b = async $ npm test
  all([a, b])
}
```

Things that catch people out:

- A `$` command runs to the end of its line. Bind it to a name on its own line; `$ cmd |> trim` on one line is an error (put `|> trim` on the next line after `\`, or use a braced command `${ cmd } |> trim`).
- Join strings with `concat` or `#{...}`; `+` is arithmetic only. `#{x}` in a command is quoted as one word; `#!{x}` is inserted unquoted for the shell, so never put an argument or a file's contents in it.
- Each command gets a new container: what it writes outside the project directory (`/work`) is gone by the next one. Use `with_container(env, \(box) -> do { ... })` to keep one.
- The project directory is mounted read-write unless `base_access` narrows it (`{ ".": "ro", "dist": "rw" }`).
- A secret goes in `env` of the environment, as `#image{ env: { "TOKEN": token } }`, to a program that reads the variable itself. Written into a command string as `#{token}`, it is on the program's command line (`W-SECRET-COMMAND-LINE`), and `within { secrets: [...] }` refuses it.
- `egress` works through proxy variables (`HTTPS_PROXY`). A program that ignores them fails to connect rather than going around the proxy; name resolution and UDP do not leave the container.
- There is no `return`; a block's value is its last statement. Every `case` needs an `else`.
- `type Percent = Number where it >= 1 && it <= 100` is a refinement: `lask check` proves the values the file computes meet it, and a command-line argument is checked before the task starts.

## Where to read more

- The whole language and CLI on one page: <https://lask-task-runner.github.io/reference/quick-reference>
- What a container can reach, `access` and `within`: <https://lask-task-runner.github.io/guide/concepts#what-a-container-can-reach>
- What Lask protects against, and what it does not: <https://lask-task-runner.github.io/guide/security>
- An index for agents: <https://lask-task-runner.github.io/llms.txt>; the reference in one file: <https://lask-task-runner.github.io/llms-full.txt>
