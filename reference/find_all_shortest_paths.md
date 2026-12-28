# Find All Shortest Reaction Paths

Find All Shortest Reaction Paths

## Usage

``` r
find_all_shortest_paths(
  napistu_list,
  source_species_id,
  dest_species_id,
  weight_var = "weights"
)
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

- source_species_id:

  species ID of the upstream/source vertex

- dest_species_id:

  species ID of the downstream/destination vertex

- weight_var:

  variable in edges to use for edge weights

## Value

All the shortest paths between \`source_species_id\` and
\`dest_species_id\`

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
source_species_id <- random_species(napistu_list)
dest_species_id <- random_species(napistu_list)
find_all_shortest_paths(napistu_list, source_species_id, dest_species_id)
#> [1] "Error in py_call_impl(callable, call_args$unnamed, call_args$named) : \n  igraph._igraph.InternalError: Error at src/_igraph/attributes.c:1706: No edge attribute named \"weights\" exists. -- Invalid value\nRun `reticulate::py_last_error()` for details.\n"
#> attr(,"class")
#> [1] "try-error"
#> attr(,"condition")
#> InternalError('Error at src/_igraph/attributes.c:1706: No edge attribute named "weights" exists. -- Invalid value')
```
