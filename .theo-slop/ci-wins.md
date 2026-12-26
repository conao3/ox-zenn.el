# CI execution time

One low-risk opportunity in `.github/workflows/test.yml` is to omit
`conao3/setup-keg@v2.0.1`. Both Make targets use batch Emacs with bundled
libraries. Neither reads the Keg recipe or invokes Keg. The local suite
and lint run without it.

| Workflow run at the baseline SHA | 29.1 | 30.2 | 31.1 | snapshot | Keg runner-seconds |
|---|---:|---:|---:|---:|---:|
| [51751512116](https://github.com/conao3/ox-zenn.el/actions/runs/51751512116) | 0 | 1 | 0 | 0 | 1 |
| [51750513445](https://github.com/conao3/ox-zenn.el/actions/runs/51750513445) | 1 | 0 | 0 | 1 | 2 |

Estimated avoidable time averages 1.5 runner-seconds per matrix. The
GitHub Actions jobs API reports whole seconds between step start and
completion. These sums exclude queue time and do not establish a shorter
critical path. Python setup is outside the estimate pending verification
of setup-emacs requirements.

Each version compiles once. No Nix, Cargo, dependency install, forced
single-job build or explicit tool compilation appears in the workflow.
PR concurrency cancellation and a job timeout are absent. Both can
limit wasted work on superseded or stalled runs, with no measured
savings on successful isolated runs. All four action references use
release tags and match actions.lock. No workflow or lock edits.
