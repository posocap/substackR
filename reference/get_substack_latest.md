# Latest Posts

Fetch the latest posts from a Substack publication.

## Usage

``` r
get_substack_latest(publication_url, limit = 10L, offset = 0L)
```

## Arguments

- publication_url:

  Character, e.g. `"example.substack.com"`.

- limit:

  Integer `[1–50]`, default `10`.

- offset:

  Integer `>= 0`, default `0`.

## Value

A `data.frame` (possibly zero‐row) of post records.
