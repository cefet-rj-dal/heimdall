# Initial history

Starts the learned limits of a newly trained concept (see
`history_init`).

## Usage

``` r
init_history(obj, concept, block_size, ...)
```

## Arguments

- obj:

  A concept_pool or selector object.

- concept:

  The newly trained concept.

- block_size:

  Rows per block (the batch size).

- ...:

  `trainer`: function(x, y) that trains a stand-alone concept with the
  REMIND steps (given by REMIND; used only by
  `slct_error_metrics(init_blocks = TRUE)`).

## Value

The concept.
