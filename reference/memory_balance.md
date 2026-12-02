# Balance the training data

Generic that returns the (balanced) training data of a full training
from the projected features of a concept's memory. The prototype decides
the balancing:
[`memory_basic()`](https://cefet-rj-dal.github.io/heimdall/reference/memory_basic.md)
(none),
[`memory_undersampling()`](https://cefet-rj-dal.github.io/heimdall/reference/memory_undersampling.md)
or
[`memory_oversampling()`](https://cefet-rj-dal.github.io/heimdall/reference/memory_oversampling.md)
(SMOTE).

## Usage

``` r
memory_balance(obj, X, y)
```

## Arguments

- obj:

  A
  [`memory_manager()`](https://cefet-rj-dal.github.io/heimdall/reference/memory_manager.md)
  prototype.

- X:

  Projected (numeric) features.

- y:

  Labels.

## Value

`list(X = <features>, y = <labels>)` after balancing.
