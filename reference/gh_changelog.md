# Changelog

Generate changelog from GitHub milestone.

## Usage

``` r
gh_changelog(repo, milestone, verbose = FALSE)
```

## Arguments

- repo:

  the name of the GitHub repo.

- milestone:

  the milestone number.

- verbose:

  a logical if more logs should be written to the console.

## Value

NULL (invisibly)

## Details

The following environment variables should be defined:

- GITHUB_API_URL

- GITHUB_OWNER

- GITHUB_USER_AGENT

- GITHUB_API_TOKEN

## See also

[`github()`](https://thekangaroofactory.github.io/iker/reference/github.md)

## Examples

``` r
if (FALSE) { # \dontrun{
gh_changelog(repo = "foo", milestone = 1)
} # }
```
