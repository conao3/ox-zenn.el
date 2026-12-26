# Stage 2 independent review

Reviewed 62031905e4b3bbd7b0b520bc081b253aebde259b on Debian 13, Emacs 30.1 without portable dump, Org 9.7.11.
Both make lint and make test passed. All 22 ERT cases passed.
Three findings survived, four were disproved as actionable changes and two were vetoed for compatibility.
No test sleeps or timeout victims were found. Preserve the full API in api-surface.before.txt.

## 1. Dispatcher wrappers (disproved)

`ox-zenn.el:49-52`

The Z and z callbacks forward all four flags to the public commands at ox-zenn.el:630-702. With list stubs, both lambdas and direct symbols returned (t sub visible body). Org accepts function actions. The dispatcher-body-only and export-to-file tests pass. This proves forwarding only, without an async child run. Both wrappers are live and replacing them fixes no observed failure. Keep o's separate async and open behavior.

## 2. Layout and category (vetoed)

`ox-zenn.el:85-86,106-109,130-133,596-618`

The built-in YAML generator ignores both fields, but org-export-get-environment for zennmd returned demo and sample from GFM_LAYOUT and GFM_CATEGORY. Export filters and derived backends can read those values. Removing the registrations at lines 85-86 would change that interface even if the two defcustoms remained. Preserve both options and defaults.

## 3. Postamble example (disproved)

`ox-zenn.el:117-125`

Lines 117-125 illustrate a generated-file notice and read-only footer a user can set. They are comments inside a live defcustom. The empty default and the nonblank postamble check in org-zenn-template already agree. Deletion would only remove an example.

## 4. Footnote documentation (survived)

`ox-zenn.el:555-558`

The public org-zenn-footnote-reference docstring at line 556 promises HTML. Its format string, the footnotes test and a batch export of Text[fn::note]. all show Markdown [^1]. Correct the docstring only. Keep the three arguments and emitted text.

## 5. Footnote collection (disproved)

`ox-zenn.el:573,591-594`

Advice counted two collections for Text[fn::note]. Org 9.7.11 rebuilds the alist via org-export--footnote-reference-map and org-element-map. The first call guards spacing and the second supplies definitions. The public one-argument section formatter returns a newline even for an empty list. Simply dropping the guard changes output. No measured 1.5x export gain justifies restructuring these callers.

## 6. Template labels (disproved)

`ox-zenn.el:582-590`

The comments at lines 582-590 separate the optional TOC, body and optional notes in a single concat. Removing them is a style preference with no change to spacing, output or test time.

## 7. Repeated heading suffixes (survived)

`ox-zenn.el:304-308`

Lines 304-308 restart at zero for each collision. Remembering the last suffix per base gave a 1.856x median paired speedup on the Stage 1 stress input. All outputs matched. Keep the occupied-name loop because explicit numeric headings can consume the next suffix. Both org-zenn-toc and org-zenn-link depend on the same anchor map.

## 8. Timestamp loss in titles (survived)

`ox-zenn.el:268-285,596-607`

With default timestamp settings, #+TITLE: Due <2026-01-01 Thu> now yielded title: "Due now". A heading with the same text preserved the date in both the heading and TOC label. The TOC target and a custom-ID link both used #due-now. The plain backend at lines 268-285 has no timestamp handler. Preserve the date in generated YAML and test the shared anchor path and custom title overrides. The renderer's exact slug was not verified.

## 9. Described card links (vetoed)

`ox-zenn.el:344-346`

The reported loss reproduces. Both explicit card forms emit @[card](https://example.com), while a described HTTPS link emits [Read](https://example.com). README.org:140-142 leaves precedence ambiguous. Commit 402176b retained the explicit embed behavior when adding the guidance. The links-and-images test covers these forms separately. The same fuzzy branch handles tweet and youtube IDs in the sample guide. Preserve established embeds until the intended behavior for described cards is explicit.

## Independent timing for finding 7

Used the body-only export in 10wh.md with TOC enabled, Same-1 first and 1,500 Same headings.
A used the compiled original. B used an in-memory byte-compiled copy with the suffix initialized from the used table, zero stored for each occupied slug and the latest suffix stored under the base.
Zero is truthy in Emacs Lisp. Since names are never freed, all previously tried suffixes remain occupied.

After one discarded warmup pair, reversed execution order each pair in one batch process.
Garbage collection preceded each timer. Timings include parsing and TOC generation.
Every pair passed full Markdown equality. The median ratio was 1.856x and the second smallest was 1.644x.
This result applies only to duplicate-heavy exports.

| Pair | Order | A (s) | B (s) | A/B |
|---:|:---|---:|---:|---:|
| 1 | BA | 1.419407 | 0.735333 | 1.930 |
| 2 | AB | 1.484710 | 0.769252 | 1.930 |
| 3 | BA | 1.481428 | 0.825853 | 1.794 |
| 4 | AB | 1.507956 | 0.818673 | 1.842 |
| 5 | BA | 1.421651 | 0.727742 | 1.954 |
| 6 | AB | 1.549894 | 1.013486 | 1.529 |
| 7 | BA | 1.501071 | 0.779401 | 1.926 |
| 8 | AB | 1.428032 | 0.813979 | 1.754 |
| 9 | BA | 1.472165 | 0.895550 | 1.644 |
| 10 | AB | 1.472601 | 0.787049 | 1.871 |

## CI observations outside the nine findings

The Makefile invokes batch Emacs directly. Lint and ERT succeeded without Keg.
The two runs in ci-wins.md report aggregate runner time with whole-second resolution.
They establish no deterministic wall-time improvement. Python setup, cancellation and job timeouts have no verified gain here.
Keep the workflow and matching actions.lock unchanged.
