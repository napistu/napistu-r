#' Get Compartmentalized Species
#'
#' Retrieve compartmentalized species attributes, optionally filtered to a
#' single species.
#'
#' @inheritParams validate_napistu_list
#' @inheritParams validate_species_id
#'
#' @returns A tibble of compartmentalized species attributes with an `sc_id`
#'   column added. When `species_id` is provided, rows are ordered by
#'   compartment membership and limited to that species' compartments.
#'
#' @examples
#' setup_napistu_list(create_napistu_config())
#' get_cspecies(napistu_list)
#' get_cspecies(napistu_list, species_id = random_species(napistu_list))
#' @export
get_cspecies <- function(napistu_list, species_id = NULL) {

    validate_napistu_list(napistu_list)
    validate_species_id(napistu_list, species_id)
    sbml_dfs <- napistu_list$sbml_dfs
    napistu <- napistu_list$python_modules$napistu

    all_cspecies <- sbml_dfs$compartmentalized_species

    if (is.null(species_id)) {
        cspecies_ids <- rownames(all_cspecies)
    } else {
        selected_cspecies <- napistu$network$ng_utils$compartmentalize_species(
            sbml_dfs,
            species_id
        )
        cspecies_ids <- selected_cspecies[["sc_id"]]
    }

    cspecies <- all_cspecies %>%
        dplyr::filter(rownames(.) %in% cspecies_ids) %>%
        dplyr::mutate(
            sc_id = rownames(.),
            sc_id = factor(sc_id, levels = cspecies_ids)
        ) %>%
        dplyr::as_tibble() %>%
        dplyr::arrange(sc_id)

    if (nrow(cspecies) != length(cspecies_ids)) {
        cli::cli_abort(
            paste(
                "Compartmentalized species attributes were not aligned",
                "to IDs; this is unexpected behavior"
            )
        )
    }

    return(cspecies)
}
