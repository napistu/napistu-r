# Convert Napistu Graph

Convert a Python \`graph.Graph\` object to a list of vertices and edges.

## Usage

``` r
convert_napistu_graph(napistu_graph, napistu_list)
```

## Arguments

- napistu_graph:

  a Python NapistuGraph object (a subclass of igraph.Graph)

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

## Value

an S3 r_napistu_graph object which is a list containing vertices and
edges.

## Examples

``` r
setup_napistu_list(create_napistu_config())
#> 
#> ── Setting up Napistu environment ──────────────────────────────────────────────
#> No Python configuration specified, setting up conda environment
#> ✖ Conda not available, installing miniconda...
#> * Installing Miniconda -- please wait a moment ...
#> * Downloading 'https://github.com/conda-forge/miniforge/releases/latest/download/Miniforge3-Linux-x86_64.sh' ...
#> + /usr/bin/bash /tmp/RtmpItUqSD/Miniforge3-Linux-x86_64.sh -b -u -p '/home/runner/.local/share/r-miniconda'
#> + /home/runner/.local/share/r-miniconda/bin/conda update --yes --name base conda
#> + /home/runner/.local/share/r-miniconda/bin/conda create --yes --name r-reticulate 'python=3.12' numpy --quiet -c conda-forge
#> * Miniconda has been successfully installed at "~/.local/share/r-miniconda".
#> ✔ Miniconda installed successfully. You can remove it with cleanup_napistu(napistu_list) once you're done
#> Creating conda environment "napistu-env" with Python 3.11
#> + /home/runner/.local/share/r-miniconda/bin/conda create --yes --name napistu-env 'python=3.11' pip --quiet -c conda-forge
#> Installing napistu>=0.11.0 in conda environment
#> ✔ Conda environment "napistu-env" created successfully
#> ℹ It can be removed with cleanup_napistu()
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
convert_napistu_graph(napistu_list$napistu_graph, napistu_list)
#> 
#> ── Napistu Graph ───────────────────────────────────────────────────────────────
#> Graph with 232 vertices and 367 edges
#> 
#> vertices: 232 rows, 7 columns
#> Columns: "index", "name", "node_name", "node_type", "species_type", "s_id", and
#> "c_id"
#> 
#> edges: 367 rows, 14 columns
#> Columns: "source", "target", "from", "to", "sbo_term_upstream",
#> "stoichiometry_upstream", "sbo_term_downstream", "stoichiometry_downstream",
#> "r_id", "species_type", "r_isreversible", "direction", "weight", and
#> "weight_upstream"
#> 
```
