# Look up RStudio Preference Schema

Finds and downloads the RStudio user preference schema for your current
version of the IDE (or the most recent released version of the IDE). The
preference details for all released versions of the IDE are included in
the rsprefs package. The preferences from the latest version are
available in
[prefs_rstudio](http://pkg.garrickadenbuie.com/rsprefs/reference/prefs_rstudio.md),
but note that those preferences may not match your version of RStudio
unless you're using the latest preview version available at
<https://dailies.rstudio.com>.

## Usage

``` r
prefs_schema(version = NULL, quiet = FALSE)
```

## Arguments

- version:

  The version of the RStudio IDE, e.g. `"1.3.959"`, `"1.4.1717"`, or
  `"2021.09.0+351"`.

- quiet:

  Suppress console messages and output

## Examples

``` r
prefs_schema("2021.09.0+351")
#> run_rprofile_on_resume: false
#> save_workspace: "ask"
#> load_workspace: true
#> initial_working_directory: ""
#> cran_mirror: {"name":"Global (CDN)","host":"RStudio","url":"https://cran.rstu…
#> bioconductor_mirror_name: "Seattle (USA)"
#> bioconductor_mirror_url: "http://www.bioconductor.org"
#> always_save_history: true
#> remove_history_duplicates: false
#> show_last_dot_value: false
#> ... and 214 more
```
