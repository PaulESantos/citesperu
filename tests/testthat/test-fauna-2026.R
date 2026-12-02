test_that("fauna 2026 retains the complete source checklist", {
  x <- cites_fauna_peru_2026
  expect_equal(dim(x), c(577L, 17L))
  expect_identical(names(x), names(cites_fauna_peru_2023))
  expect_equal(x$n, seq_len(577L))
  expect_false(anyNA(x$especie_nombre_cientifico))
  expect_equal(anyDuplicated(x$especie_nombre_cientifico), 0L)
  expect_equal(as.integer(table(x$apendice)), c(55L, 507L, 15L))
  expect_equal(as.integer(table(x$clase)), c(2L, 80L, 5L, 301L, 44L, 1L, 112L, 32L))
  expect_false(any(x$categoria_nacional %in% c("-", "--", "")))
  expect_false(any(x$uicn %in% c("-", "--", "")))
  # Keep the source's genus column, even when the scientific name changed.
  expect_equal(x$genero[x$n == 1], "Accipiter")
  expect_equal(x$especie_nombre_cientifico[x$n == 1], "Astur bicolor")
})

test_that("latest uses fauna 2026 while retaining flora 2018", {
  res <- cites_match(c("Astur bicolor", "Swietenia macrophylla"))
  expect_equal(res$match_type, c("exact", "exact"))
  expect_equal(res$edition_used, c("2026", "2018"))
  expect_equal(res$source_dataset, c("cites_fauna_peru_2026", "cites_flora_peru_2018"))
  expect_equal(res$source_row_id[1], "1")
  expect_match(res$source_url[1], "8881590-listado-de-fauna-cites-peru-2026", fixed = TRUE)
  expect_identical(cites_match("Astur bicolor"), cites_match("Astur bicolor", edition = "2026"))
  expect_true(is_cites("Astur bicolor", edition = "2026"))
  expect_false(is_cites("Swietenia macrophylla", edition = "2026"))
})

test_that("2026 synonyms and historical names retain their edition", {
  latest <- cites_match("Accipiter bicolor")
  expect_equal(latest$match_type, "synonym")
  expect_equal(latest$accepted_name, "Astur bicolor")
  expect_equal(latest$edition_used, "2026")
  old <- cites_match("Accipiter bicolor", edition = "2023")
  expect_equal(old$match_type, "exact")
  expect_equal(old$accepted_name, "Accipiter bicolor")
  expect_equal(old$edition_used, "2023")
  expect_equal(cites_match("Tremarctos ornatus", edition = "all")$edition_used, "2026")
  expect_setequal(unique(citesperu:::.get_backbone("fauna", "all")$edition),
                  c("2018", "2019", "2023", "2026"))
})

test_that("all 2026 species are indexed with source provenance", {
  bb <- citesperu:::.get_backbone("fauna", "2026")
  accepted <- bb[bb$taxon_status == "accepted", ]
  expect_equal(nrow(accepted), 577L)
  expect_equal(accepted$source_row_id, as.character(cites_fauna_peru_2026$n))
  expect_equal(accepted$apendice, cites_fauna_peru_2026$apendice)
  expect_true(all(accepted$source_dataset == "cites_fauna_peru_2026"))
  expect_match(citesperu:::citesperu_attach_message(), "cites_fauna_peru_2026", fixed = TRUE)
})
