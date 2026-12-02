# Concept

A concept learned for one regime, created empty and filled at training.
It holds the `model`, its fitted preprocessing `pipeline`, the data
`memory` window, the decision threshold `th`, the learned limits
(`history`) and the selectors' state (`cache`). `uid` is assigned at the
first training, `slot` is the pool slot it came from (0 = new) and
`version` tracks data/model changes. Projected into the model's input
space with
[`project()`](https://cefet-rj-dal.github.io/heimdall/reference/project.md).

## Usage

``` r
new_concept(memory)
```

## Arguments

- memory:

  A
  [`memory_manager()`](https://cefet-rj-dal.github.io/heimdall/reference/memory_manager.md)
  prototype for the concept's data window.

## Value

A `concept` object.
