# Learned-limit recording

Base class of the recording activity (scope: concept): which labeled
batches enter the learned limits of the active concept (see
[`learned_limit()`](https://cefet-rj-dal.github.io/heimdall/reference/learned_limit.md)).
The variants are
[`rec_always()`](https://cefet-rj-dal.github.io/heimdall/reference/rec_always.md)
(neutral: every batch that reaches the concept pool records) and
[`rec_stable()`](https://cefet-rj-dal.github.io/heimdall/reference/rec_stable.md)
(a batch flagged by a real, non-passive detector does not record). New
recording rules plug in by subclassing and implementing
[`record_limits()`](https://cefet-rj-dal.github.io/heimdall/reference/record_limits.md).

## Usage

``` r
record_policy()
```

## Value

A `record_policy` object.
