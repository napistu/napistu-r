test_that("get_cspecies returns all compartmentalized species when species_id is NULL", {
    result <- get_cspecies(napistu_list)

    expect_s3_class(result, "tbl_df")
    expect_true("sc_id" %in% colnames(result))
    expect_equal(
        nrow(result),
        nrow(napistu_list$sbml_dfs$compartmentalized_species)
    )
})

test_that("get_cspecies filters to a single species' compartments", {
    species_id <- random_species(napistu_list)
    result <- get_cspecies(napistu_list, species_id = species_id)

    expect_s3_class(result, "tbl_df")
    expect_true("sc_id" %in% colnames(result))
    expect_gte(nrow(result), 1L)
    expect_lt(nrow(result), nrow(napistu_list$sbml_dfs$compartmentalized_species))
})

test_that("get_cspecies sc_id column matches rownames of the source table", {
    result <- get_cspecies(napistu_list)
    expect_setequal(
        as.character(result$sc_id),
        rownames(napistu_list$sbml_dfs$compartmentalized_species)
    )
})
