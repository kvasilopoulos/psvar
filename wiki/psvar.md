---
title: psvar
type: project
status: active
created: 2026-12-27
updated: 2026-12-27
sources: []
tags: [project, tool]
verified_commit: 505f3a966bebbded03edf715a17676f0b803200b
files: [DESCRIPTION, R, examples]
---
# psvar

Early R code for proxy structural vector autoregressions (SVARs identified with an external instrument). Not released, and unchanged since 2020 apart from old code added in 2024.

## Stack
R, with ggplot2, dplyr, purrr, sandwich and expm. Several functions are ports of MATLAB code (`R/utils-matlab.R`).

## Run and test
`devtools::load_all()`. There are no tests and no CI. `DESCRIPTION` still has template text and no valid licence.

## Layout
- `R/mertens.R` VAR estimation, impulse responses and the wild bootstrap
- `R/iv_robust.R` weak-instrument robust confidence sets, after Montiel Olea, Stock and Watson
- `depracate/`, `examples/` older code and examples

## Status
[[projects/varm/varm]] now has its own proxy SVAR code. Whether it replaces this package is not written down in either repo.

Related: [[projects/econdata/econdata]], [[conventions]].
