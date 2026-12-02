# Evolve an existing concept with a labeled batch

Generic of the training activity: given a concept that already has a
model, evolve it with the current batch as the chosen
[`model_trainer()`](https://cefet-rj-dal.github.io/heimdall/reference/model_trainer.md)
prescribes. The first full training of a new concept is handled by the
line's backbone, not here.

## Usage

``` r
advance_concept(trainer, concept, x, y, usable, rsrc)
```

## Arguments

- trainer:

  A
  [`model_trainer()`](https://cefet-rj-dal.github.io/heimdall/reference/model_trainer.md)
  object.

- concept:

  The active
  [`new_concept()`](https://cefet-rj-dal.github.io/heimdall/reference/new_concept.md)
  (with a fitted model).

- x, y:

  Features and labels of the current batch.

- usable:

  `TRUE` when the batch has enough positives to update a model.

- rsrc:

  Training resources: a list with `method`, `memory`, `preprocess`,
  `train_size` and `warmup_size` (see the recurrent line's internals).

## Value

`list(concept = <updated concept>, trained = <logical: whether the model changed>)`.
