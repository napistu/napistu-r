# Convert SBML DFs

Convert a Python Napistu SBML_dfs pathway representation into R tables.
This will remove some attributes (identifiers and sources) and all the
methods which are essential for the sbml_dfs to function as an SBML_dfs
obbject but the core relational structure of the pathway can be more
easily explored after this conversion.

## Usage

``` r
convert_sbml_dfs(sbml_dfs)
```

## Arguments

- sbml_dfs:

  an sbml_dfs object, generally accessed from a \`napistu_list\`

## Value

an S3 r_sbml_dfs object which is a list with one table for each of
SBML_dfs' core attributes (compartments, species,
compartmentalized_species, reactions, and reaction_species)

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
convert_sbml_dfs(napistu_list$sbml_dfs)
#> 
#> ── SBML Data Frames Collection ─────────────────────────────────────────────────
#> compartments: 8 rows, 2 columns
#> Columns: "c_id" and "c_name"
#> 
#> species: 124 rows, 2 columns
#> Columns: "s_id" and "s_name"
#> 
#> compartmentalized_species: 146 rows, 4 columns
#> Columns: "sc_id", "sc_name", "s_id", and "c_id"
#> 
#> reactions: 86 rows, 3 columns
#> Columns: "r_id", "r_name", and "r_isreversible"
#> 
#> reaction_species: 339 rows, 5 columns
#> Columns: "rsc_id", "r_id", "sc_id", "stoichiometry", and "sbo_term"
#> 
```
