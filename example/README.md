# Examples

Three ways in, depending on what you came for.

**[01-projects/](01-projects)** — whole projects, where the language is in service of a job. Start here to see what a real `main.lask` looks like.

**[02-language/](02-language)** — a tour of the language itself: one small, runnable module per topic, commented as you read it. Start here to find out how something is written.

**[03-edsl/](03-edsl)** — the same programs written from Haskell, with `Language.Lask.Embed`.

Everything here is checked the same way:

```bash
cd example/<directory>
lask check          # nothing runs: names, arguments and types only
lask run --help     # every task in the module, from its own comments
```

## 01-projects

| Directory | What it does | Needs |
| --- | --- | --- |
| [01-hello-world/](01-projects/01-hello-world) | The smallest thing that is still a project: a pure task, a containerized one, and one calling the other. | Docker |
| [02-webapp-on-aws/](01-projects/02-webapp-on-aws) | A full AWS stack — Python Lambda API, React front end, RDS, Cognito, CloudFront, Playwright tests — from a machine with none of those tools installed. | Docker, AWS account |
| [03-local-llm/](01-projects/03-local-llm) | A local LLM with no install: pull a model, ask it from the command line, compare several models at once, or chat in the browser with Open WebUI. | Docker |
| [04-nextjs-e2e/](01-projects/04-nextjs-e2e) | A Next.js app whose lint, build and Playwright tests in Chromium and Firefox run the same on a laptop and in CI, with no Node or browsers installed. | Docker |
| [05-go-supply-chain/](01-projects/05-go-supply-chain) | A signed Go release: four platforms built at once, an SBOM, a vulnerability scan and a cosign signature, in one task. | Docker |
| [06-agent-bounds/](01-projects/06-agent-bounds) | A bounded Node project: a task an agent adds that reaches for the host and a token is refused by `lask check`, and a compromised dependency's upload is refused while the tests pass. | Docker |
| [07-webapp-on-kube/](01-projects/07-webapp-on-kube) | A team's operations on two local Kubernetes clusters, stg and prd: deploy tokens in Vault per role, tasks bounded to their own cluster, a typed confirmation before production, and every run traced into Grafana. | Docker Desktop or Rancher Desktop |

## 02-language

One directory per topic, in reading order. The whole of the [Quick Reference](https://lask-task-runner.github.io/reference/quick-reference) is covered.

| Topic | Covers |
| --- | --- |
| [01-values-and-types](02-language/01-values-and-types) | Bindings, annotations, type aliases, records, maps, unions, optional fields, generics, `cast`, conditions on a type with `where` and `where!!` |
| [02-functions](02-language/02-functions) | Positional, variadic and keyword parameters, lambdas, higher-order functions, `\|>` and `>>`, functions declared in a block |
| [03-control-flow](02-language/03-control-flow) | `do`, `if` with and without `else`, `c ? a : b`, all three forms of `case`, `for` |
| [04-environments](02-language/04-environments) | `#local`, tags, digests, run options and `runnable`, a Dockerfile recipe, environments as values, `access` and `within` joined with `&`, on a function and on a value |
| [05-commands](02-language/05-commands) | `$`, `$1`, `$2`, `$*`, interpolation and its escaping, raw holes `#!{...}`, dispatch, `run` |
| [06-concurrency](02-language/06-concurrency) | `async` / `await`, `spawn`, `all`, `race` |
| [07-errors](02-language/07-errors) | `try` / `catch` / `finally`, `fail`, `error`, `recover`, exit codes |
| [08-modules](02-language/08-modules) | Named and namespace imports, `internal`, re-export, per-module command declarations |
| [09-dependencies](02-language/09-dependencies) | `lask.json`, the committed lock file, importing a shared module by name, `lask deps` |
| [10-standard-library](02-language/10-standard-library) | Numbers, strings, regular expressions, arrays, maps |
| [11-data](02-language/11-data) | JSON, YAML, TOML, CSV, dotenv, `cast`, hashes, base64 |
| [12-io-and-secrets](02-language/12-io-and-secrets) | `stdin`, the stdout contract, `get_env` and friends, `!!`, `log` |
| [13-files-and-paths](02-language/13-files-and-paths) | `read_file` / `write_file` / `glob` and the environment each one names |
| [14-docs-and-cli](02-language/14-docs-and-cli) | Doc comments, `@param`, `@complete`, `@hidden`, and how a signature becomes a command line |
| [15-classes](02-language/15-classes) | Classes, instances, parametric instances, an order for your own types, methods written as values, bounds joined with `+` |

The rules behind all of it are in the [specification](../doc/spec.md).

## 03-edsl

Lask programs written in Haskell with `Language.Lask.Embed`, run as the `edsl-example` test suite (`stack test lask:edsl-example`).

| Directory | Covers |
| --- | --- |
| [01-tour](03-edsl/01-tour) | Command words, plain and parallel tasks, recursion, dependent effects, keyword parameters, macros, environment variables — each next to the Lask source it corresponds to |
