---
name: code-style
description: Use before writing or editing any R code in this project (functions, scripts, notebook chunks) and before showing R code in a post. Lines fit in 80 characters; a call that does not fit puts each argument on its own line. Air formats it; run Rscript tools/format.R.
---

# Code style

Code should make it easy to see what is going on. Erik's rule, in every
project in the series (R, Python, Stata) and in code shown in posts:

- Lines fit in 80 characters.
- A call that fits on one line stays on one line.
- A call that does not fit puts each argument on its own line, indented one
  level, with the closing parenthesis on its own line. Never put two
  arguments on one continuation line.
- Nested calls follow the same rule at each level.

```r
intercept_priors <- c(
  prior_normal(0, 0.2),
  prior_normal(0, 0.5),
  prior_normal(0, 1)
)

plot_priors(
  intercept_priors,
  x_label = "α, expected adult SES at family SES = 0 (SD)",
  limits = c(-3, 3)
)
```

## Formatter

[Air](https://posit-dev.github.io/air/) applies the rule. `air.toml` sets an
80-character line and 2-space indents.

- `Rscript tools/format.R` formats every tracked `.R` file and the R chunks
  in every `.qmd` file (Air does not read `.qmd` itself; the script sends
  each chunk through Air and keeps its `#|` options).
- `Rscript tools/format.R --check` lists files that need formatting and exits
  1 if any do. Run it before committing.
- Air runs through `uvx` (PyPI package `air-formatter`, pinned in the
  script), so uv is the only requirement.

Air keeps a call expanded if its first argument starts on a new line. To
collapse a call that now fits, join it onto one line and run the formatter.

## Code in posts

Code shown in a post matches the notebook exactly, formatted the same way.
The Python tab follows Ruff's layout (with a trailing comma after the last
argument) and the Stata tab breaks commands with `///`, one option per line;
see each project's `code-style` skill.
