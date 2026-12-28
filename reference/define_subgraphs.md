# Create Subgraph

Filter to an induced subgraph containing a set of vertices and their
connections

## Usage

``` r
define_subgraphs(napistu_list, subgraph_vertices, max_components = 4L)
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

- subgraph_vertices:

  the vertices to retain in the subgraph

- max_components:

  the number of components to return

## Value

a list of the \`max_components\` largest weakly-connected components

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
subgraph_vertices <- sample(napistu_list$napistu_graph$vs["name"], 100)
define_subgraphs(napistu_list, subgraph_vertices, max_components = 2)
#> [[1]]
#> [[1]]$component_graph
#> IGRAPH DNW- 26 32 --
#> + attr: c_id (v), name (v), node_name (v), node_type (v), s_id (v),
#>   species_type (v), direction (e), from (e), r_id (e), r_isreversible (e),
#>   sbo_term_downstream (e), sbo_term_upstream (e), species_type (e),
#>   stoichiometry_downstream (e), stoichiometry_upstream (e), to (e), weight
#>   (e), weight_upstream (e)
#> + edges (vertex names):
#> SC00000001->R00000000, SC00000001->R00000003, SC00000001->R00000004,
#> SC00000003->R00000000, SC00000003->R00000009, SC00000003->R00000012,
#> SC00000004->R00000013, SC00000011->SC00000001, SC00000011->SC00000003,
#> SC00000016->SC00000011, SC00000020->SC00000003, SC00000030->R00000004,
#> SC00000030->R00000050, SC00000038->SC00000044, SC00000043->SC00000003,
#> SC00000043->SC00000031, SC00000044->SC00000001, SC00000044->SC00000030,
#> SC00000046->R00000051, SC00000049->SC00000001, SC00000141->SC00000004,
#> SC00000142->SC00000003, SC00000143->SC00000003, SC00000143->SC00000004,
#> R00000000->SC00000007, R00000003->SC00000007, R00000004->SC00000007,
#> R00000009->SC00000004, R00000013->SC00000003, R00000014->SC00000003,
#> R00000050->SC00000046, R00000051->SC00000030
#> NapistuGraph metadata: Reversed: False, Type: None, Weighting: None
#> 
#> [[1]]$reaction_sources
#>        r_id         pathway_id               name
#> 1 R00000000                tca  citric acid cycle
#> 2 R00000003                tca  citric acid cycle
#> 3 R00000004                tca  citric acid cycle
#> 4 R00000009 glucose metabolism glucose metabolism
#> 5 R00000012                tca  citric acid cycle
#> 6 R00000013 glucose metabolism glucose metabolism
#> 7 R00000014                tca  citric acid cycle
#> 8 R00000050                tca  citric acid cycle
#> 9 R00000051                tca  citric acid cycle
#> 
#> 
#> [[2]]
#> [[2]]$component_graph
#> IGRAPH DNW- 12 12 --
#> + attr: c_id (v), name (v), node_name (v), node_type (v), s_id (v),
#>   species_type (v), direction (e), from (e), r_id (e), r_isreversible (e),
#>   sbo_term_downstream (e), sbo_term_upstream (e), species_type (e),
#>   stoichiometry_downstream (e), stoichiometry_upstream (e), to (e), weight
#>   (e), weight_upstream (e)
#> + edges (vertex names):
#> SC00000032->R00000024, SC00000032->R00000027, SC00000082->SC00000032,
#> SC00000085->R00000042, SC00000089->SC00000032, SC00000091->SC00000085,
#> R00000024->SC00000034, R00000024->SC00000067, R00000027->SC00000034,
#> R00000027->SC00000085, R00000068->SC00000067, R00000071->SC00000067
#> NapistuGraph metadata: Reversed: False, Type: None, Weighting: None
#> 
#> [[2]]$reaction_sources
#>        r_id pathway_id                      name
#> 1 R00000024        ppp pentose phosphate pathway
#> 2 R00000027        ppp pentose phosphate pathway
#> 3 R00000042        ppp pentose phosphate pathway
#> 4 R00000068        ppp pentose phosphate pathway
#> 5 R00000071        ppp pentose phosphate pathway
#> 
#> 
```
