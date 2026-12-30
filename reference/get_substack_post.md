# Get Single Post

Fetch a single post by its slug. Returns a one‐row `data.frame`, or
zero‐row if not found.

## Usage

``` r
get_substack_post(publication_url, slug)
```

## Arguments

- publication_url:

  Character.

- slug:

  Character. Post slug.

## Value

A `data.frame` with one row (or zero rows if missing).
