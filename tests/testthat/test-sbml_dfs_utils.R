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
    expect_true("s_id" %in% colnames(result))
    expect_gte(nrow(result), 1L)
    expect_true(all(result$s_id == species_id))
})

test_that("get_cspecies sc_id column matches rownames of the source table", {
    result <- get_cspecies(napistu_list)
    expect_setequal(
        as.character(result$sc_id),
        rownames(napistu_list$sbml_dfs$compartmentalized_species)
    )
})

test_that("get_cspecies errors when napistu_list is invalid", {
    expect_error(get_cspecies(list()))
})

test_that("get_cspecies errors when species_id is not a string", {
    expect_error(get_cspecies(napistu_list, species_id = 1))
    expect_error(get_cspecies(napistu_list, species_id = c("S1", "S2")))
    expect_error(get_cspecies(napistu_list, species_id = NA_character_))
})

test_that("get_cspecies errors when species_id is unknown", {
    expect_error(
        get_cspecies(napistu_list, species_id = "not_a_species"),
        "not a species identifier"
    )
})
