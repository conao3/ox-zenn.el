# Stage 1 audit

Full review of ox-zenn.el, ox-zenn-tests.el, .dir-locals.el, Makefile, Keg and the sample package scripts. All 22 ERT cases assert observable output or file behavior. Every excerpt check has at least one expected string. No vacuous tests or fixed sleeps found.

The table-row identity function overrides inherited Markdown behavior. The date and last-modified controls explicitly retain compatibility. Neither is a deletion candidate. The sample npm test script always fails and is outside the ERT suite.

## Findings for independent review

1. **Wrapper** (`ox-zenn.el:49-52`) The Z and z menu lambdas pass all four arguments unchanged. Direct function symbols can serve as callbacks if dispatcher and async tests agree. Keep the o callback which opens a file conditionally.

2. **Legacy** (`ox-zenn.el:85-86,106-109,130-133,596-618`) GFM_LAYOUT and GFM_CATEGORY populate options with no exporter consumer. A document setting both emits neither field. Preserve public variables for external callers pending compatibility review.

3. **Inactive example** (`ox-zenn.el:117-125`) The commented HTML footer and file-local settings inside org-zenn-postamble have no effect on its empty default.

4. **Documentation** (`ox-zenn.el:555-558`) The footnote reference docstring promises HTML. The formatter emits Markdown such as [^1].

5. **Duplicate work** (`ox-zenn.el:573,591-594`) For documents with notes, the inner template collects definitions to test for presence and the formatter requests them again. Check Org caching and retain the public one-argument interface before consolidating.

6. **Repetitive comments** (`ox-zenn.el:582-590`) Three labels restate the TOC, contents and footnote expressions. They do not explain spacing or export conditions.

7. **Duplicate work** (`ox-zenn.el:304-308`) Each duplicate heading probes occupied suffixes again from zero. See 10wh.md for the collision stress case.

8. **Title data loss** (`ox-zenn.el:268-285,596-607`) With default timestamp export, #+TITLE: Due <2026-01-01 Thu> now produces the YAML title Due now. The plain text backend lacks a timestamp transcoder. Check title and TOC handling together.

9. **Link description loss** (`ox-zenn.el:344-346`) [[card://https://example.com][Read]] produces @[card](https://example.com), dropping Read. The fuzzy embed branch ignores contents. Clarify whether explicit cards override the README guidance on described links.
