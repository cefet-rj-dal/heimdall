# Model-training activity

Base class of the model-training activities: how an **existing**
concept's model evolves at each labeled batch. It is a variation point
of the recurrent-concept experiment line
([`adp_recurrent()`](https://cefet-rj-dal.github.io/heimdall/reference/adp_recurrent.md))
— the first full training of a concept is the shared backbone; from
there, the trainer chosen for the line decides the evolution. The
variants are:

- [`train_static()`](https://cefet-rj-dal.github.io/heimdall/reference/train_static.md):

  the concept is frozen: neither its data window nor its model change.

- [`train_retrain()`](https://cefet-rj-dal.github.io/heimdall/reference/train_retrain.md):

  the data window slides with the batch and the model is retrained from
  scratch on the concept memory.

- [`train_incremental()`](https://cefet-rj-dal.github.io/heimdall/reference/train_incremental.md):

  the data window slides and the model is updated with the current batch
  only, keeping its weights and preprocessing.

A trainer is concept-scoped: it depends only on the `concept`, the batch
and the training resources (classifier, memory, pipeline), not on the
model that hosts it. New variants plug in by subclassing and
implementing
[`advance_concept()`](https://cefet-rj-dal.github.io/heimdall/reference/advance_concept.md).

## Usage

``` r
model_trainer()
```

## Value

A `model_trainer` object.
