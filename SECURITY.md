# Security policy

Lask's bounds are a security feature: `within` and `access` state what a task may reach, `lask check` proves the commands of a project stay inside them, and `egress` limits a container's network. [Security model](https://lask-task-runner.github.io/guide/security) says what they protect against and what they do not.

## Reporting a problem

Please report a security problem privately, through [a private vulnerability report](https://github.com/lask-task-runner/lask/security/advisories/new), not in an issue or a discussion. That includes:

- a command that reaches past a bound `lask check` accepted: a file, a volume, a network destination, a published port, a secret or the host;
- a way out of `egress`: a connection from a container given `egress` to a destination it does not list;
- a secret marked `!!` appearing unmasked in the command log, the run summary or what is sent to an OpenTelemetry backend;
- anything that runs a project's commands without `lask check` having passed.

Please include the `main.lask` (reduced as far as it still shows the problem), the Lask version (`lask version`), the container engine and its version, and what reached what.

The report is answered in the advisory, privately. A fix is released as a patch release, with the advisory published to name the versions affected.

## Supported versions

Lask is before 1.0. Fixes go into the next release only, so the latest release is the supported one.
