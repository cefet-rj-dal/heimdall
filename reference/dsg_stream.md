# Generate a benchmark stream with controlled drift

Builds a stream segment by segment. Each character of `pattern` first
induces a drift with
[`dsg_drift()`](https://cefet-rj-dal.github.io/heimdall/reference/dsg_drift.md)
(`"-"` or `"_"` none, `"v"` virtual, `"r"` real, `"c"` both, `"a"` any)
and then draws `batch_size` samples from the resulting concept.

## Usage

``` r
dsg_stream(source, pattern, batch_size = 500)
```

## Arguments

- source:

  `dsg_source` object

- pattern:

  Drift pattern, such as `"--v--r-"`.

- batch_size:

  Number of samples per segment.

## Value

list with

- `data`: data frame with the features, the label `y`, the `segment` and
  the `drift` code of the segment (0 none, 1 virtual, 2 real, 3 both, as
  in the reference implementation);

- `segments`: one row per segment with the drift type, the concept and
  the verification statistics;

- `source`: the source in its final concept.

## Examples

``` r
set.seed(3)
# small settings keep the example fast; use the defaults for real benchmarks
source <- dsg_sea(n_perm = 200, test_size = 300, init_size = 300, n_clusters = 8)
stream <- dsg_stream(source, "-v-r", batch_size = 100)
head(stream$data)
#>         x1       x2       x3 y segment drift
#> 1 4.898403 7.752566 4.128614 1       1     0
#> 2 5.964602 2.215228 4.986057 1       1     0
#> 3 7.262770 2.089304 2.865534 1       1     0
#> 4 5.992622 6.907734 5.676627 1       1     0
#> 5 5.970194 6.067377 7.072586 1       1     0
#> 6 4.587036 7.158358 3.421249 1       1     0
stream$segments
#>   segment type drift virtual_state real_state p_value label_change
#> 1       1    -     0             1          3      NA           NA
#> 2       2    v     1             2          3       0           NA
#> 3       3    -     0             2          3      NA           NA
#> 4       4    r     2             2          2      NA    0.1233333
```
