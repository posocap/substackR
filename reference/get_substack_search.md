# Search Posts

Search posts in a Substack publication. If zero results, returns an
empty data.frame.

## Usage

``` r
get_substack_search(publication_url, query, limit = 10L, offset = 0L)
```

## Arguments

- publication_url:

  Character, e.g. `"example.substack.com"`.

- query:

  Character. Search term.

- limit:

  Integer `[1–50]`, default `10`.

- offset:

  Integer `>= 0`, default `0`.

## Value

A `data.frame` (possibly zero‐row).
