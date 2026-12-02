# Evict a concept

Generic called by the concept pool to choose the slot to replace,
implemented by each evictor.

## Usage

``` r
evict(obj, concept_list)
```

## Arguments

- obj:

  An `evictor` object.

- concept_list:

  The stored concepts.

## Value

The index of the slot to be replaced.
