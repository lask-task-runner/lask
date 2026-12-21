# Web app on Kubernetes: operating it with Lask

A message board, an API and a GUI grown from the app of [02-webapp-on-aws](../02-webapp-on-aws), run the way a small team would run it in production. There is a staging and a production cluster. Credentials are kept in Vault. Sign-in goes through Keycloak, behind Kong. Every deploy is visible in Grafana. It all runs on one machine, so you can try every step, including the ones that are supposed to fail.

![Architecture: Lask deploys to the stg k3d cluster and is denied by egress when it reaches for prd; Lask reads the stg deploy token from Vault, which also keeps the DB password the lab gives the API; Lask and the API send telemetry over OTLP to the OTel Collector, which exports to Tempo, Loki and Prometheus for Grafana](arch.drawio.svg)

The README has three parts:

1. [Reference](#reference): the commands and the environment variables.
2. [Operating the app](#operating-the-app): setting up the clusters, then the routine of a release, from staging to production, with monitoring and a shared view of what is running.
3. [Case studies](#case-studies): the mistakes the setup is built to stop, and what stops each one.

Every operation in this README is a `lask` command: creating the clusters, releasing, rolling back, and looking inside a cluster or its database with `lask cmd kubectl` and `lask cmd psql`. Nobody installs kubectl, psql, Helm, k3d or Vault's CLI. Each runs in a container whose image is pinned in `lask.lock.json`, so everyone, and CI, runs the same version.

## Reference

### Commands

The team's tasks, in [main.lask](main.lask):

| Command | What it does | Who runs it |
| --- | --- | --- |
| `lask check` | Checks the whole project: types, access bounds, command options, confirmations. Nothing runs | everyone, CI |
| `lask run verify` | Unit tests, a lint of the Helm chart and a scan of it. Given no secret | everyone, CI |
| `lask run deploy_stg <tag> [--replicas N]` | Deploys a release to staging and checks that it answers | developers, CI |
| `lask run deploy_prd <tag> [--replicas N]` | Deploys a release to production. Asks for a typed confirmation first | release manager, CI |
| `lask run rollback_prd` | Rolls production back to the release before the current one. Asks for confirmation | release manager |
| `lask run status_stg` | The last releases in staging, and which one is running | everyone |
| `lask run status_prd` | The last releases in production, and which one is running | release manager |

The lab's tasks, in [lab/k3s.lask](lab/k3s.lask). `main.lask` re-exports them as the namespace `k3s`:

| Command | What it does |
| --- | --- |
| `lask run k3s up` | Creates the whole lab: Vault and monitoring, then the `stg` and `prd` clusters with their platform. Takes a few minutes |
| `lask run k3s down` | Deletes the whole lab |
| `lask run k3s build <tag>` | Builds a release of the API and the GUI and loads it into both clusters. In the lab it stands in for CI, which would push the images to a registry |
| `lask run k3s cluster_up <stg\|prd>` | Creates one cluster, with its platform and its secrets in Vault |
| `lask run k3s cluster_down <stg\|prd>` | Deletes one cluster |
| `lask run k3s services_up`, `services_down` | Starts or deletes Vault and the monitoring stack |
| `lask run k3s clusters` | Lists the clusters |

kubectl, declared as a command in `main.lask`. `lask cmd kubectl` passes every argument to kubectl as it is, and kubectl's output can be piped as usual. It holds both clusters' admin kubeconfigs, so `--context` picks the cluster:

| Command | What it shows |
| --- | --- |
| `lask cmd kubectl get nodes` | The nodes of the current context's cluster |
| `lask cmd kubectl --context k3d-webapp-stg -n webapp get pods` | The app's pods in staging |
| `lask cmd kubectl --context k3d-webapp-prd -n webapp get pods` | The app's pods in production |
| `lask cmd kubectl --context k3d-webapp-stg -n webapp logs deploy/api` | The API's logs in staging |
| `lask cmd kubectl --context k3d-webapp-prd -n webapp get events --sort-by=.lastTimestamp` | What happened recently in production |
| `lask cmd kubectl config get-contexts` | The contexts kubectl knows |

psql, declared the same way. [lab/pg_service.conf](lab/pg_service.conf) names each cluster's database as a service, so `service=` picks the cluster, as `--context` does for kubectl:

| Command | What it does |
| --- | --- |
| `lask cmd psql service=stg` | An interactive session on staging's database |
| `lask cmd psql service=prd -c 'select version()'` | One query on production's database |
| `lask cmd psql service=stg -f <file>` | Runs an SQL file from the project, which psql sees read-only |

The password is read from `lab/out/pgpass`, which `lask run k3s up` writes.

`lask cmd --help` lists every command that `lask cmd` can run.

Commands that inspect the project, without running anything:

| Command | What it shows |
| --- | --- |
| `lask run --help` | The tasks, with their descriptions |
| `lask run deploy_prd --help` | A task's parameters and their types, the images it runs, and whether it asks for confirmation |
| `lask envs access deploy_stg` | The files, network and secrets each container of a task is given |
| `lask envs secrets` | Every secret: which variable carries it, into which container, with what network, and which tasks need it |
| `lask secrets check deploy_prd` | Whether your Vault credentials allow reading the secrets the task needs. Reads nothing |

The help writes task names with hyphens. `lask run deploy-stg` and `lask run deploy_stg` run the same task; this README uses the names as `main.lask` writes them. Helpers such as the unit tests are marked `internal`, so they are not on the list.

### Environment variables

| Variable | Set by | What it does |
| --- | --- | --- |
| `LASK_SECRETS=vault` | the role's environment file | Resolves `{vault://...}` references in Vault |
| `VAULT_ADDR` | the role's environment file | The Vault server |
| `VAULT_ROLE_ID`, `VAULT_SECRET_ID` | the role's environment file, or CI's secret store | The AppRole that Lask signs in to Vault with. It decides which tokens can be read |
| `STG_DEPLOY_TOKEN` | the role's environment file | `{vault://secret/webapp/stg/deployer#token}`: a reference to the staging deploy token, not the token |
| `PRD_DEPLOY_TOKEN` | the role's environment file | `{vault://secret/webapp/prd/deployer#token}`: the same for production |
| `OTEL_EXPORTER_OTLP_ENDPOINT` | the role's environment file | Where Lask sends the traces and logs of each run |
| `OTEL_RESOURCE_ATTRIBUTES` | each person, or CI | Tags every run, such as `team=webapp,user=alice`, so dashboards can tell runs apart |
| `TRACEPARENT` | CI | Makes the run's trace part of the CI job's trace |
| `LASK_CONFIRM=tty` | a coding agent's sandbox | Refuses `--confirm`: only a phrase typed at a terminal confirms |

Each role has one environment file, which `lask run k3s up` writes to `env/`, which git ignores:

```bash
# env/developer.sh
unset VAULT_TOKEN
export LASK_SECRETS=vault
export VAULT_ADDR=http://127.0.0.1:8200
export VAULT_ROLE_ID=... VAULT_SECRET_ID=...      # the AppRole webapp-stg-deployer
export STG_DEPLOY_TOKEN='{vault://secret/webapp/stg/deployer#token}'
export PRD_DEPLOY_TOKEN='{vault://secret/webapp/prd/deployer#token}'
export OTEL_EXPORTER_OTLP_ENDPOINT=http://localhost:4318
export OTEL_RESOURCE_ATTRIBUTES="user=${USER:-unknown}"
```

`env/release.sh` is the same file with the `webapp-prd-deployer` AppRole. Both files hold **references** to the tokens. Lask reads a token from Vault only when a task needs it. It keeps the token in memory for that run only, and masks it in every log.

## Operating the app

### The team

Two roles share one repository and one `main.lask`:

| Role | Holds | Can do |
| --- | --- | --- |
| Developer | the Vault AppRole `webapp-stg-deployer` | verify, deploy to staging, see production in Grafana |
| Release manager, and CI | the Vault AppRole `webapp-prd-deployer` | deploy to production, roll it back |

### 1. Setting up stg and prd

You need **Lask** and **Docker Desktop** (or Rancher Desktop). Kubernetes, Helm, Vault and the monitoring stack all run in containers. The tasks reach the clusters at `host.docker.internal`, which these engines resolve inside containers. A plain Docker Engine on Linux does not.

```bash
cd example/01-projects/07-webapp-on-kube
lask sync                  # pulls and pins every image the tasks use
lask run k3s up            # Vault, monitoring, and the stg and prd clusters
lask cmd kubectl --context k3d-webapp-stg get pods -n platform  # the cluster answers
lask cmd psql service=stg -c 'select 1'                          # so does its database
source env/developer.sh    # or env/release.sh, for the release manager
```

Then, in a browser:

| | |
| --- | --- |
| https://localhost:8443 | the app in staging. Sign in as `demo` / `demo`, or create an account (see below). The certificate is self-signed |
| https://localhost:9443 | the app in production |
| https://localhost:8443/auth/admin | Keycloak's admin console for staging, as `admin` / `admin`; `:9443` for production |
| http://localhost:3000 | Grafana: the "Deploys" and "Webapp API" dashboards, under Webapp |

`lask run k3s up` creates the environment that a real team would already have:

| | stg | prd |
| --- | --- | --- |
| k3d cluster | `webapp-stg` | `webapp-prd` |
| API server | `host.docker.internal:6443` | `host.docker.internal:7443` |
| Site (Kong) | `host.docker.internal:8443` | `host.docker.internal:9443` |
| PostgreSQL | `host.docker.internal:5432` (`service=stg`) | `host.docker.internal:5433` (`service=prd`) |
| Deploy token in Vault | `secret/webapp/stg/deployer` | `secret/webapp/prd/deployer` |
| Vault AppRole that can read it | `webapp-stg-deployer` | `webapp-prd-deployer` |

Each cluster runs Kong in front of the API and the GUI, Keycloak for sign-in, and PostgreSQL, in the namespace `platform` ([lab/platform](lab/platform)). The app is deployed to the namespace `webapp`. The deploy token in Vault belongs to the service account `deployer`, an admin of `webapp` and of nothing else. The lab generates each cluster's database password, keeps it in Vault at `secret/webapp/<env>/db`, and gives it to the API as the Secret `webapp-db`.

The app is a message board. A signed-in user starts threads, replies to them, and deletes their own posts. The API takes the author from the Keycloak token, not from the request, and answers 403 to anyone deleting someone else's post:

| Route (under `/api`) | |
| --- | --- |
| `GET /threads` | the threads, the most recently active first, with their reply counts |
| `POST /threads` | starts a thread: `{"title": ..., "body": ...}`, up to 100 and 2000 characters |
| `GET /threads/{id}` | a thread and its replies |
| `DELETE /threads/{id}` | deletes a thread of your own, with its replies |
| `POST /threads/{id}/replies` | replies: `{"body": ...}` |
| `DELETE /threads/{id}/replies/{id}` | deletes a reply of your own |
| `GET /` | the health check: whether the API reaches its database |

| The board | A thread |
| --- | --- |
| ![The board: a form to start a thread, and the threads, most recently active first, with their authors and reply counts](images/board.png) | ![A thread with two replies: delete buttons appear only on the signed-in user's own posts](images/thread.png) |

The app is for signed-in users only. Before sign-in, the GUI shows a sign-in screen and calls no API. The API refuses the board's `/threads` routes without a valid Keycloak token, and only its health check at `/api/` is open, for the smoke test. Each cluster has its own Keycloak, so an account on staging is not an account on production. A user can be added in three ways:

- **Self-registration.** "Create account" on the sign-in screen opens Keycloak's registration form. "Register" on Keycloak's sign-in page does the same. It asks for a username, an email address and a password. The lab has no mail server, so the address is not verified and there is no password reset by mail.
- **The admin console.** At https://localhost:8443/auth/admin, sign in as `admin` / `admin`, switch to the realm `webapp`, and open Users → Create new user. Set a password on the user's Credentials tab, with "Temporary" off.
- **From the command line**, with Keycloak's own CLI in the cluster:

  ```console
  $ lask cmd kubectl --context k3d-webapp-stg -n platform exec deploy/keycloak -- sh -c '
      kcadm=/opt/keycloak/bin/kcadm.sh
      $kcadm config credentials --config /tmp/kcadm.config --server http://localhost:8080/auth --realm master --user admin --password admin &&
      $kcadm create users --config /tmp/kcadm.config -r webapp -s username=alice -s email=alice@example.com -s enabled=true &&
      $kcadm set-password --config /tmp/kcadm.config -r webapp --username alice --new-password "change-me-now" --temporary'
  ```

  `--temporary` makes Alice choose a new password at her first sign-in.

| Signed out | Create account |
| --- | --- |
| ![The sign-in screen: only "Sign in" and "Create account"](images/signin.png) | ![Keycloak's registration form for the realm webapp](images/register.png) |

A production realm would usually turn self-registration off and add users from the company's directory. Here it is on, so that anyone trying the lab can sign up.

The clusters' certificates name `host.docker.internal`, and their admin kubeconfigs are written to `lab/out/`, which git ignores. Vault and the monitoring stack run beside the clusters on the host's Docker ([lab/compose.yaml](lab/compose.yaml)), and both clusters share them.

The lab drives the host's Docker, so its modules are the only ones here that are not held to `within Contained`. They live under `lab/`. `lask envs access k3s up` lists what they reach, Docker's socket included. `lask cmd kubectl` and `lask cmd psql` are for looking inside the clusters and their databases. They use the lab's admin credentials, so they can also change them. The team's tasks deploy only with the tokens they read from Vault, and changes go through those tasks.

`lask run k3s down` removes everything.

### 2. A release: check, staging, production

The routine is the same for every release:

```console
$ lask check                      # 1. the whole project is valid
$ lask run verify                 # 2. tests, chart lint, chart scan
$ lask run k3s build v1.5.0       #    (lab only: CI builds the images)
$ lask run deploy_stg v1.5.0      # 3. staging, with a smoke test
$ lask run status_stg             # 4. it is running in staging
$ lask run deploy_prd v1.5.0      # 5. production, after a typed confirmation
$ lask run status_prd             # 6. it is running in production
```

`status_*` lists the last releases, each described by its tag:

```text
REVISION  UPDATED                   STATUS      CHART         APP VERSION  DESCRIPTION
1         Fri Dec 18 11:25:17 2026  superseded  webapp-0.1.0               v1.5.0
2         Fri Dec 18 11:40:05 2026  deployed    webapp-0.1.0               v1.5.1
```

Between the steps, `lask cmd kubectl` shows what the cluster is doing, such as whether the new pods are ready:

```console
$ lask cmd kubectl --context k3d-webapp-stg -n webapp get pods
$ lask cmd kubectl --context k3d-webapp-stg -n webapp rollout status deploy/api
$ lask cmd psql service=stg -c '\dt'      # the app's tables
$ lask cmd psql service=stg -c 'select id, title, author_name from threads'
```

**Check.** `lask check` reads the whole file, and every library it calls, before anything runs. It checks:

- every type, including the conditions written on them, such as "a release tag looks like `v1.2.3`";
- every `within` bound: which files, networks and secrets each task may reach;
- every command whose program has a schema, such as `trivy config`. A mistyped option is an error here, not a failed run;
- every entry of `confirm` in `lask.json`, so that a confirmation cannot silently stop applying.

`lask run` makes the same check first, so a file that fails it runs nothing.

**Verify.** `verify` is given no secret at all. `helm lint` runs with no network and with read-only access to the project:

```lask
// Checks before a release: given no secret at all.
access PreFlight = { secrets: false, volumes: false, inbound: false }

// Everything that can be checked before a cluster is touched.
verify() within PreFlight = do {
  test_api()
  test_web()
  $[tools.helm.env(base_access = "ro", egress = [])] helm lint charts/webapp --values charts/webapp/values-stg.yaml --set image.tag=v0.0.0
  $ trivy config --helm-values charts/webapp/values-stg.yaml --helm-set image.tag=v0.0.0 charts/webapp
}
```

**Staging.** `deploy_stg` runs Helm against the staging cluster, then checks that the site answers:

```lask
// Deploys a release to staging and checks that it answers.
deploy_stg(tag: Release, --replicas: PodCount = 1) within Stg & { secrets: [stg_token] } = do {
  rollout(stg, tag, replicas)
  smoke("host.docker.internal:8443")
}
```

`rollout` is shared with production. It runs `helm upgrade --install --rollback-on-failure --wait`, so Helm itself rolls back a release that does not become ready, and `smoke` checks through Kong that the API answers and reaches its database.

**Production.** The release manager sources `env/release.sh` and promotes the release that has been running in staging. `lask.json` asks for a typed phrase first:

```json
"confirm": {
  "deploy_prd": {"phrase": "deploy #{tag} to prd"},
  "rollback_prd": {}
}
```

Lask asks for `deploy v1.5.0 to prd` after the arguments are checked and before anything is evaluated. If the phrase is wrong, nothing has been done.

**The same commands in CI.** CI runs exactly what a person runs, with the release AppRole in its secret store:

```bash
lask sync --frozen          # fail if any image would differ from lask.lock.json
lask check
lask run verify
lask run --confirm --summary deploy_prd "$TAG"
```

`--summary` ends the log with a few lines: how the run ended, how long it took, and one row per command with its exit code. With `--log-format json`, the summary is a JSON line, for the CI system to parse. The production job holds the release AppRole, so it runs only from the protected main branch, after review.

### 3. Monitoring

Lask sends the **traces and logs** of every run over OTLP/HTTP to the OTel Collector. `OTEL_EXPORTER_OTLP_ENDPOINT` in the environment files turns this on. Nothing needs to be added to `main.lask`.

- **Each run is one trace.** The run is the root span (`lask run deploy_prd`), each function call is a span (`deploy_prd`, `rollout`, `smoke`), and each command is a span with its exit code. Tempo stores them.
- **Each log line belongs to a span.** Loki stores them, and Grafana opens a span's lines in one click. Tokens are masked as `***`.
- **`lask cmd` runs are traced too.** `lask cmd kubectl ...` is a trace whose root span is `lask cmd kubectl`, with the arguments and the exit code. Grafana shows who looked at what, next to who deployed what.
- **Metrics come from the spans.** Lask does not send metrics itself. The collector's `spanmetrics` connector counts the spans and times them, and Prometheus stores the result: deploys per week, failure rate, and how long a production deploy takes, by task and by outcome.

The API sends its own traces to the same collector, and the same connector turns them into its request rate, error rate and latency, so a deploy and its effect on the app are on one dashboard. Each request's span carries its response code and the Keycloak id of the signed-in user, never the email address.

Grafana has two dashboards, under Webapp:

| Dashboard | Panels |
| --- | --- |
| **Deploys** | Deploys to stg and prd, rollbacks, failures, success rate and the p95 production deploy for the selected range. Deploys and rollbacks by task, outcome and person. Every `lask run` and `lask cmd` by person and by task. Deploy duration (p50, p95). The time spent in each function and program (`rollout`, `smoke`, `helm`, `curl`). The steps that failed. Recent and failed runs, each opening its trace. Lask's warnings and errors, and all its output, from Loki. A person filter and a log search box. |
| **Webapp API** | Requests, availability, 5xx errors, rejected sign-ins (401), p95 latency and signed-in users. Requests per second by environment and by route. Responses by status code. Signed-in users over time. Error rate, and 4xx by route. Latency (p50, p95, p99) by environment, and p95 by route. Failed or slow requests, each opening its trace. Environment and route filters. Each `deploy_stg`, `deploy_prd` and `rollback_prd` run is a marker on every panel, with who ran it and how it ended. |

When a panel moves, the marker next to it says which release caused it.

![The Deploys dashboard after the routine above, filtered to alice and bob: deploys to both clusters, a production deploy denied to the developer, a rollback, the time spent in each step, and the runs as traces](images/grafana-deploys.png)

![The Webapp API dashboard: requests, availability, rejected sign-ins and signed-in users, traffic by route and status code, with the deploys as markers](images/grafana-api.png)

The counts come from `increase(...[range] anchored)`, without extrapolation, and Prometheus runs with `created-timestamp-zero-ingestion`. A span-metrics counter is born at 1, and without a zero before it, a task's first run, which is most deploys, would not be counted. The collector flushes the span metrics every 15 seconds, so a one-minute rate has samples to work with.

When production goes wrong, the trace says what the deploy did, and kubectl says what the cluster is doing now:

```console
$ lask cmd kubectl --context k3d-webapp-prd -n webapp get pods
$ lask cmd kubectl --context k3d-webapp-prd -n webapp logs deploy/api --since=10m
```

Then the release manager rolls back, and the rollback is a trace of its own:

```console
$ lask run rollback_prd
```

It goes back to the newest release that a later one replaced. That is not always Helm's previous revision: after a failed upgrade that Helm rolled back itself, the previous revision is the failed one.

### 4. Sharing what is running

Nobody has to ask in chat what is deployed:

- **`lask run status_stg` and `lask run status_prd`** list each cluster's last releases and which one is running. `status_prd` reads with the production token, so only the release role can run it. Developers see production in Grafana.
- **`lask cmd kubectl` and `lask cmd psql`** show the pods, logs, events and data behind those releases, with the same version of each tool for everyone.
- **Grafana** shows every run by anyone, tagged with `OTEL_RESOURCE_ATTRIBUTES`. A "Deploys" dashboard answers who deployed what, where, when, and whether it worked. The trace shows what each step did.
- **CI's log** ends with the run summary, so the job's page says how the deploy ended without scrolling.
- **The repository** holds everything else: `main.lask` with its bounds, `lask.json` with its confirmations, and `lask.lock.json` with the exact image of every tool. Changing any of them is a pull request that the team reviews.

## Case studies

Each case is a mistake that a team makes sooner or later, and what stops it. Most are stopped before anything runs.

### Case 1: a staging task that points at production

A developer, in a hurry, writes a hotfix task by copying `deploy_stg` and pointing it at production:

```lask
// A hotfix straight to production, written as a staging task.
hotfix(tag: Release) within Stg & { secrets: [stg_token] } = rollout(prd, tag, 2)
```

Nothing runs:

```console
$ lask check
main.lask:53:91-63:2: E-TYPE-WITHIN-EXCEEDED [static]: egress lists "host.docker.internal:7443", which within Stg of 'hotfix' does not allow (outbound)
  note: the constraint is at main.lask:157
  note: reached through hotfix → rollout, at main.lask:84
main.lask:66:7-66:83: E-TYPE-WITHIN-EXCEEDED [static]: the secret 'main.lask: prd_token' is given in the variable HELM_KUBETOKEN of 'env', which within { secrets: [stg_token] } of 'hotfix' does not allow (secrets)
  note: the constraint is at main.lask:157
  note: reached through hotfix → rollout, at main.lask:84
```

**What stops it:** each task's `within` bound. The bounds are a few lines at the top of `main.lask`:

```lask
// Nothing in this file runs on the host: `lask check` holds every task
// to that before anything runs.
access Contained = { runs: ["container"] }
within Contained

// A task for one environment reaches that cluster's API server and its
// site, nothing else, and reads the project without changing it.
access Stg = {
  outbound: ["host.docker.internal:6443", "host.docker.internal:8443"],
  files: "ro",
  volumes: false,
  inbound: false
}
access Prd = {
  outbound: ["host.docker.internal:7443", "host.docker.internal:9443"],
  files: "ro",
  volumes: false,
  inbound: false
}
```

Each cluster's Helm is given the egress and the token of that cluster only:

```lask
// Helm, pointed at one cluster's API server with that cluster's token.
// It can reach that server and nothing else (egress), and reads the
// project without writing to it. WEBAPP_ENV names the chart's values
// for that cluster.
internal cluster(env: String, api: tools.Egress, ca: String, token!!: String): Runnable = tools.helm.env(
  base_access = "ro",
  egress = [api],
  extra_env = {
    "HELM_KUBEAPISERVER": "https://#{api}",
    "HELM_KUBECAFILE": ca,
    "HELM_KUBETOKEN": token,
    "HELM_NAMESPACE": "webapp",
    "WEBAPP_ENV": env
  }
)

stg = cluster("stg", "host.docker.internal:6443", "lab/out/stg-ca.crt", stg_token)
prd = cluster("prd", "host.docker.internal:7443", "lab/out/prd-ca.crt", prd_token)
```

A reviewer does not have to trace every call to know where a token can go. `lask envs secrets` lists it:

```text
$ lask envs secrets
SECRET                           CHANNEL             ENVIRONMENT                        NETWORK                            CHECK  REQUIRED BY
tools: env --token               env VAULT_TOKEN     #hashicorp/vault:2.2.2{env}        default !                          —      tools: env → approle, tools: env → platform, +1 more
lab/k3s.lask: platform password  env DB_PASSWORD     #./lab/images/k3d/Dockerfile{env}  default !                          —      lab/k3s.lask: platform
lab/k3s.lask: platform password  env DB_PASSWORD     #alpine/k8s:1.37.3{env}            default !                          —      lab/k3s.lask: platform
lab/k3s.lask: platform password  env DB_PASSWORD     #hashicorp/vault:2.2.2{env}        default !                          —      lab/k3s.lask: platform
main.lask: stg_token             env HELM_KUBETOKEN  #alpine/k8s:1.37.3{env}            egress: host.docker.internal:6443  ok     main.lask: stg → rollout, main.lask: stg → status_stg
main.lask: prd_token             env HELM_KUBETOKEN  #alpine/k8s:1.37.3{env}            egress: host.docker.internal:7443  ok     main.lask: prd → rollback_prd, main.lask: prd → rollout, +1 more

6 rows: 4 unconstrained, 2 ok
```

The two deploy tokens go only into Helm, each with only its own cluster's API server. The other rows are the lab's: its root token for Vault, and the database password it generates. They are unconstrained, since the lab is the administrator that sets everything up.

### Case 2: something inside the staging container reaches for production

The code is right, but a chart hook, or a kubeconfig left in the repository, makes the staging Helm connect to production's API server while it runs. `lask check` cannot see an address that a program finds for itself.

**What stops it:** `egress`. The staging container's network has a route to `host.docker.internal:6443` only, through Lask's egress proxy, and nowhere else. The connection is refused, and the command's log says so. Here, kubectl in the staging environment is pointed at production:

```text
$ kubectl --server https://host.docker.internal:7443 --token "$HELM_KUBETOKEN" get namespaces
Unable to connect to the server: Forbidden
egress denied: host.docker.internal:7443
```

### Case 3: a developer deploys to production

A developer runs `lask run deploy_prd v1.5.0` with `env/developer.sh` sourced. The task passes `lask check`, because the task is allowed to reach production. The developer is not.

**What stops it:** Vault. The developer types the confirmation phrase, and then the run stops when Lask asks Vault for the production token. The staging AppRole's policy does not allow reading `secret/webapp/prd/*`. Helm never starts:

```console
$ lask run deploy_prd v1.5.0
E-IO-SECRET-AUTH: environment variable 'PRD_DEPLOY_TOKEN': vault: permission denied reading 'secret/webapp/prd/deployer': 1 error occurred: * permission denied
```

`lask secrets check deploy_prd` asks Vault the same question without reading the token or running anything, and fails the same way. Run it before a release to know that your credentials are the right ones:

```console
$ lask secrets check deploy_prd
vault  http://127.0.0.1:8200
  config     ok  enabled in LASK_SECRETS, http://127.0.0.1:8200
  reachable  ok  active, v2.2.2
  auth       ok  approle, ttl 1h, policies [default, webapp-stg-deployer]
  PRD_DEPLOY_TOKEN  vault://secret/webapp/prd/deployer#token  NG  E-IO-SECRET-AUTH: vault: no read capability on 'secret/data/webapp/prd/deployer' (capabilities: deny)
```

A token is read only by the tasks that use it, so a developer can run every staging task without production credentials set up at all.

### Case 4: the wrong argument

A tag without the `v`, or zero pods:

```console
$ lask run deploy_stg 1.5
E-CLI-USAGE: the argument 'tag' is "1.5", which is not a Release (it does not satisfy 'regex_full_test(it, "v[0-9]+\\.[0-9]+\\.[0-9]+")')

$ lask run deploy_stg v1.5.0 --replicas 0
E-CLI-USAGE: the argument --replicas is 0, which is not a PodCount (it does not satisfy 'it >= 1 && it <= 10 && floor(it) == it')
```

**What stops it:** types with conditions. A value that breaks one is refused before the access check, before Vault, and before the first command:

```lask
// A release tag: v<major>.<minor>.<patch>.
type Release = String where regex_full_test(it, "v[0-9]+\\.[0-9]+\\.[0-9]+")

// How many pods of each component run.
type PodCount = Number where it >= 1 && it <= 10 && floor(it) == it
```

The conditions also hold for values the file computes itself. `lask check` proves them, so code that could pass `0` replicas is an error before anything runs.

### Case 5: production changed without meaning to

Someone runs `deploy_prd` from shell history with an old tag, or a script runs it without a person at the terminal.

**What stops it:** `confirm` in `lask.json`. The phrase contains the tag, so `deploy v1.4.2 to prd` makes the old tag obvious before anything is done. Without a terminal, the run is refused unless `--confirm` approves it:

```console
$ lask run deploy_prd v1.5.0 < /dev/null
E-CLI-NOT-CONFIRMED: 'deploy_prd' was not confirmed (expected 'deploy v1.5.0 to prd'): there is no terminal to confirm at; pass --confirm to approve
```

### Case 6: a coding agent deploys to production

A coding agent runs commands without a terminal, and could pass `--confirm` itself.

**What stops it:** `LASK_CONFIRM=tty`. Set in the agent's environment, it takes the shortcut away, and only a phrase typed at a terminal counts:

```console
$ LASK_CONFIRM=tty lask run --confirm deploy_prd v1.5.0
E-CLI-USAGE: --confirm is not accepted while LASK_CONFIRM=tty; confirm at the terminal
```

It has to be set where the agent cannot unset it, such as the agent's sandbox or harness. Confirmation guards against mistakes; it is not a security boundary. The boundary is that the agent's credentials, like a developer's, cannot read the production token.

### Case 7: CI deploys a different tool than the one that was tested

An image tag moves upstream between the staging deploy and the production one, so production would run a different Helm.

**What stops it:** `lask.lock.json`. It pins every image the tasks run by digest, and `lask sync --frozen` fails in CI if any image would differ from it. Updating a tool is a change to the lock file, and goes through review like any other change.

The lock covers what Lask runs. The images of the app and of the platform (Kong, Keycloak, PostgreSQL) are named in their Dockerfiles and charts, by tag.

### Case 8: a bad release reaches production

Everything passed, and the release is still wrong. At 14:05, the API's error rate in production jumps. The marker of a `deploy_prd` run that ended at 14:03 sits next to it.

**What helps:** monitoring. The "Webapp API" dashboard shows the error rate by environment, with the deploys as markers. The trace of that run shows each step, how long it took, and how it ended. Each step's log lines are one click away. `lask cmd kubectl ... logs deploy/api` shows the errors the new pods are returning. The release manager runs `lask run rollback_prd`, the error rate returns to normal a minute later, and the next morning the team reads both traces to see what happened.

## What this does not show

- **Everything runs on one machine.** Whoever runs Docker on it can reach both clusters and Vault directly. The rules above hold for Lask's tasks, and for anyone working only with their role's credentials. They do not hold against the machine's owner.
- **The lab cuts corners that production must not.**
  - Vault runs in dev mode: in memory, unsealed, with a root token that the lab uses for setup.
  - The certificates are self-signed, and the smoke test does not verify them.
  - Telemetry goes to the collector over plain, unauthenticated HTTP.
  - Keycloak's administrator is `admin` / `admin`, there is a `demo` / `demo` user, anyone can register without verifying an email address, and Grafana lets anyone in as an administrator.
  - The images of a release are built on this machine and loaded into the clusters, instead of being pushed to a registry by CI.
- **`lask cmd kubectl` and `lask cmd psql` are the lab's administrator.** They use the admin kubeconfigs and the app's database user, so they can change either cluster and its data, and `within` does not bound them. A real team would give each person credentials of their own, read-only for production, and keep changes in the tasks.
- **Lask bounds its own tasks, not the people holding the tokens.** A developer can read the staging token from Vault and use Helm by hand. Vault and RBAC still keep that within staging.
- **`within` bounds where commands can reach, not what they do there.** `deploy_stg` may change anything that the staging token allows in the staging namespace.
- **The pre-flight tasks keep their network.** `verify` is given no secret, but the package installs and the scanner reach the network. From this machine, that includes the clusters' ports.
- **`secrets` bounds variables by name, not by what they contain.** If `STG_DEPLOY_TOKEN` held a production token, Lask would not know. Vault's policies are what keep a developer from obtaining one.
- **Masking matches the value exactly.** A token printed in another form, such as base64, is not masked.
- **The bounds are in `main.lask` itself.** Anyone who edits the file can widen them. The change then appears in the diff and in review, instead of hiding in a script. This is also why the production job runs only from reviewed code.

## Layout

| Path | What it is |
| --- | --- |
| [main.lask](main.lask) | the team's tasks: `verify`, `deploy_*`, `rollback_prd`, `status_*`; and kubectl and psql, for `lask cmd` |
| [lask.json](lask.json) | dependencies, and the tasks that ask for confirmation |
| [lask.lock.json](lask.lock.json) | the exact image of every tool |
| [lab/k3s.lask](lab/k3s.lask) | the lab's tasks, run as `lask run k3s ...` |
| [lab/platform/](lab/platform) | the Helm chart of each cluster's platform: Kong, Keycloak, PostgreSQL, and the namespace `webapp` with its deployer |
| [lab/compose.yaml](lab/compose.yaml) | Vault and the monitoring stack, on the host's Docker |
| [lab/vault/](lab/vault) | the Vault policies of the two roles |
| [lab/pg_service.conf](lab/pg_service.conf) | the two databases, as psql services |
| `lab/out/`, `env/` | what `lask run k3s up` writes: kubeconfigs, CA certificates, pgpass, and each role's environment file. Git ignores them |
| [charts/webapp/](charts/webapp) | the Helm chart for the API and the GUI, with values for each cluster |
| [api/](api), [web/](web) | the message board, as an HTTP server and a static site: the API checks Keycloak's tokens, keeps threads and replies in PostgreSQL and sends its traces, and the GUI signs in with Keycloak |
| [monitoring/](monitoring) | the configuration of the OTel Collector, Tempo, Loki, Prometheus and Grafana, with its dashboards |
| [images/](images) | the screenshots in this README: the board and the dashboards, after the routine above |
