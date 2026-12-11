# explicitPkg

An experimental R package for making package dependencies visible in
scripts.
[`make_explicit()`](https://moohan.github.io/explicitPkg/reference/make_explicit.md)
looks for function calls it recognises and rewrites them with a package
qualifier, such as `package::function()`.

## Current status

The package is a prototype. It relies on `funspotr` to identify
functions and is not a general-purpose R parser. Review the diff before
using the rewritten script, especially when more than one package
defines the same name.

## Usage

Use a separate output file when trying it on a script:

``` r

explicitPkg::make_explicit(
  input_path = "analysis.R",
  output_path = "analysis-explicit.R"
)
```

If `output_path` is omitted, the input file is overwritten. The function
returns the destination path.

See the [MIT licence](https://moohan.github.io/explicitPkg/LICENSE.md).
