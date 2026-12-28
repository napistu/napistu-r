# Get Compartmentalized Species

Retrieve compartmentalized species attributes, optionally filtered to a
single species.

## Usage

``` r
get_cspecies(napistu_list, species_id = NULL)
```

## Arguments

- napistu_list:

  A list containing loaded assets and bindings to Python modules.

  sbml_dfs

  :   SBML_dfs - the core pathway representation of the Napistu Python
      library

  napistu_graph

  :   Network graph - a Python igraph subclass with Napistu-specific
      attributes and methods

  species_identifiers

  :   Species identifier mappings

  precomputed_distances

  :   optional, distances between species nodes

  species_names

  :   A tibble containing the names of all genes, proteins, molecules,
      etc

  identifiers_nest

  :   A tibble with one row per ontology and a nested tibble containing
      all the identifiers and their corresponding molecular species

  python_modules

  :   A named list of Python modules: \`napistu\`

  python_environment

  :   See
      [validate_python_environment](https://napistu.github.io/napistu-r/reference/validate_python_environment.md)

  napistu_config

  :   A \`napistu_config\` object dictating how the \`napistu_list\` was
      initialized

  loaded_at

  :   A date-time object indicating when \`napistu_list\` was
      initialized

- species_id:

  A species identifier (the primary key of the \`species\` table in
  \`SBML_dfs\`). \`NULL\` is allowed when the caller wants all species.

## Value

A tibble of compartmentalized species attributes with an \`sc_id\`
column added. When \`species_id\` is provided, rows are ordered by
compartment membership and limited to that species' compartments.

## Examples

``` r
setup_napistu_list(create_napistu_config())
#> 
#> ── Setting up Napistu environment ──────────────────────────────────────────────
#> No Python configuration specified, setting up conda environment
#> Using existing conda environment "napistu-env"
#> Python version 3.11 meets requirements
#> No assets configuration specified, loading bundled package data
#> ℹ Creating derived assets
#> ℹ Creating a table of species names to support lookups by name
#> ℹ Loading sbml_dfs from sbml_dfs.pkl
#> ℹ Loading napistu_graph from napistu_graph.pkl
#> ℹ Loading species_identifiers from species_identifiers.tsv
#> ℹ Loading optional precomputed_distances from precomputed_distances.parquet
#> ℹ Loading optional reactions_source_total_counts from reactions_source_total_counts.tsv
#> ✔ Assets loaded successfully
#> ℹ Creating a df with nested tables for each ontology to support lookups by identifiers
#> ℹ Comprehensively validating assets
#> ✔ Napistu environment setup complete - creating napistu_list object in the parent environment
get_cspecies(napistu_list)
#> # A tibble: 146 × 5
#>    sc_name                             s_id  c_id  sc_Source               sc_id
#>    <chr>                               <chr> <chr> <list>                  <fct>
#>  1 MDH2 dimer [mitochondrial matrix]   S000… C000… <napistu.source.Source> SC00…
#>  2 NAD+ [mitochondrial matrix]         S000… C000… <napistu.source.Source> SC00…
#>  3 NAD+ [cytosol]                      S000… C000… <napistu.source.Source> SC00…
#>  4 MAL [mitochondrial matrix]          S000… C000… <napistu.source.Source> SC00…
#>  5 MAL [cytosol]                       S000… C000… <napistu.source.Source> SC00…
#>  6 OAA [mitochondrial matrix]          S000… C000… <napistu.source.Source> SC00…
#>  7 OA [cytosol]                        S000… C000… <napistu.source.Source> SC00…
#>  8 NADH [mitochondrial matrix]         S000… C000… <napistu.source.Source> SC00…
#>  9 NADH [cytosol]                      S000… C000… <napistu.source.Source> SC00…
#> 10 ME2:Mg2+ tetramer [mitochondrial m… S000… C000… <napistu.source.Source> SC00…
#> # ℹ 136 more rows
get_cspecies(napistu_list, species_id = random_species(napistu_list))
#> # A tibble: 1 × 5
#>   sc_name        s_id      c_id      sc_Source               sc_id     
#>   <chr>          <chr>     <chr>     <list>                  <fct>     
#> 1 DERA [cytosol] S00000042 C00000002 <napistu.source.Source> SC00000063
```
