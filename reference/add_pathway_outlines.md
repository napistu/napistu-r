# Add Pathway Outlines

Add Pathway Outlines

## Usage

``` r
add_pathway_outlines(
  grob,
  pathway_coords,
  pathway_outline_alpha = 0.2,
  pathway_outline_palette = "D"
)
```

## Arguments

- grob:

  ggplot object to annotate

- pathway_coords:

  pathway bounding boxes with \`x_min\`, \`x_max\`, \`y_min\`,
  \`y_max\`, and \`label_wrap\`

- pathway_outline_alpha:

  transparency of pathway outline fills

- pathway_outline_palette:

  viridis discrete palette option

## Value

a ggplot object with pathway outlines added
