# Population: googleVis example data set

Example data set to illustrate the use of the googleVis package.

## Usage

``` r
data(Population)
```

## Format

A data frame with 195 observations on the following 7 variables.

- `Rank`:

  a numeric vector with population ranking

- `Country`:

  country name as character

- `Population`:

  population

- `% of World Population`:

  % of world population

- `Flag`:

  html image-tag to wikipedia with country flag

- `Mode`:

  logical test vector

- `Date`:

  date test vector

## Source

Sourced from Wikipedia (columns 1 to 5):
<https://en.wikipedia.org/wiki/List_of_countries_by_population>, 9
October 2010.

## Examples

``` r
data(Population)
tbl <- gvisTable(Population)

if (FALSE) { # \dontrun{
plot(tbl)
} # }
```
