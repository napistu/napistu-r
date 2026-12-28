# Plot Neighborhoods

Plot Neighborhoods

## Usage

``` r
plot_neighborhoods(
  napistu_list,
  neighborhood_table,
  score_overlay = NULL,
  score_label = NULL,
  ...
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

- neighborhood_table:

  Neighborhood table created by `create_neighborhood_table`

- score_overlay:

  optional, vertex-level scores containing \`score\` and the merging
  attribute specified in \`join_on\`

- score_label:

  optional, name of disease being overlaid

- ...:

  extra arguments passed to
  [`plot_one_neighborhood`](https://napistu.github.io/napistu-r/reference/plot_one_neighborhood.md)

## Examples

``` r
suppressPackageStartupMessages(library(dplyr))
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
species_id <- random_species(napistu_list)

neighborhood_table <- create_neighborhood_table(
    napistu_list,
    species_id = species_id,
    max_steps = 5L,
    max_neighbors = 20L,
)
#> ℹ Starting create_neighborhood_table
#> ℹ Species -> compartmentalized species finished
#> Neighborhoods will be created for 1 compartment:
#> SC00000141
#> ℹ Extracting neighborhood attributes
#> ℹ Completed create_neighborhood_table

# score_overlay <- summarize_indication(
#   napistu_list,
#   disease_id = "EFO_0000400",
#   create_neighborhood_summary_table(neighborhood_table)
# )

score_overlay <- neighborhood_table %>%
    dplyr::select(vertices) %>%
    tidyr::unnest(vertices) %>%
    dplyr::filter(node_type == "species") %>%
    dplyr::distinct(s_id) %>%
    dplyr::sample_frac(0.5) %>%
    dplyr::mutate(score = stats::rnorm(dplyr::n()))

plot_neighborhoods(
    napistu_list,
    neighborhood_table,
    score_overlay,
    score_label = "random scores",
    score_palette = "log2 fold-change"
)
#> ℹ Starting plot_one_neighborhood
#> ℹ Starting plot_one_neighborhood
#> ℹ Aggregating neighborhood plots
```
