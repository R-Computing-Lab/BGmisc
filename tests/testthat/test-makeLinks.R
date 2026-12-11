test_that("com2links handles missing matrices properly", {
  expect_error(
    com2links(add_matrix = NULL, mit_matrix = NULL, cn_matrix = NULL),
    "At least one of 'add_matrix', 'mit_matrix', or 'cn_matrix' must be provided."
  )
})


test_that("com2links rejects invalid matrix types", {
  fake_matrix <- data.frame(A = c(1, 2), B = c(3, 4))
  expect_error(com2links(add_matrix = fake_matrix), "The 'add_matrix' must be a matrix or generalMatrix")
})

test_that("com2links produces correct output with a single relationship matrix (hazard dataset)", {
  data(hazard)
  ad_ped_matrix <- ped2add(hazard, sparse = TRUE)

  result <- com2links(add_matrix = ad_ped_matrix, write_to_disk = FALSE)

  expect_true(is.data.frame(result))
  expect_true(all(c("ID1", "ID2", "addRel") %in% colnames(result)))
  expect_equal(ncol(result), 3) # Expect ID1, ID2, and addRel
  expect_true(all(result$addRel >= 0)) # Relatedness values should be non-negative
})

test_that("com2links produces correct output with cn_ped_matrix", {
  data(ASOIAF, package = "ggpedigree")
  cn_ped_matrix <- ped2cn(ASOIAF, sparse = TRUE)

  result <- com2links(cn_matrix = cn_ped_matrix, write_to_disk = FALSE)

  expect_true(is.data.frame(result))
  expect_true(all(c("ID1", "ID2", "cnuRel") %in% colnames(result)))
  expect_equal(ncol(result), 3) # Expect ID1, ID2, and addRel
  expect_true(all(result$cnRel >= 0)) # Relatedness values should be non-negative
})

test_that("com2links produces correct output with mt_ped_matrix", {
  data(hazard)
  mit_ped_matrix <- ped2mit(hazard, sparse = TRUE)

  result <- com2links(mit_matrix = mit_ped_matrix, write_to_disk = FALSE)

  expect_true(is.data.frame(result))
  expect_true(all(c("ID1", "ID2", "mitRel") %in% colnames(result)))
  expect_equal(ncol(result), 3) # Expect ID1, ID2, and addRel
  expect_true(all(result$mitRel %in% c(0, 1))) # Mitochondrial should be binary
})

test_that("com2links processes multiple matrices correctly (hazard dataset)", {
  data(hazard)
  ad_ped_matrix <- ped2add(hazard, sparse = TRUE)
  mit_ped_matrix <- ped2mit(hazard, sparse = TRUE)
  cn_ped_matrix <- ped2cn(hazard, sparse = TRUE)

  result <- com2links(add_matrix = ad_ped_matrix, mit_matrix = mit_ped_matrix, cn_matrix = cn_ped_matrix, write_to_disk = FALSE)

  expect_true(is.data.frame(result))
  expect_true(all(c("ID1", "ID2", "addRel", "mitRel", "cnuRel") %in% colnames(result)))
  expect_equal(ncol(result), 5) # Expect ID1, ID2, addRel, mitRel, and cnuRel
  expect_true(all(result$addRel >= 0))
  expect_true(all(result$mitRel %in% c(0, 1))) # Mitochondrial should be binary
  expect_true(all(result$cnuRel >= 0))
})

test_that("com2links processes creates same length for cn with 3, 2, and 1 matrices are used", {
  data(hazard)
  ad_ped_matrix <- ped2add(hazard, sparse = TRUE)
  mit_ped_matrix <- ped2mit(hazard, sparse = TRUE)
  cn_ped_matrix <- ped2cn(hazard, sparse = TRUE)

  result3 <- com2links(add_matrix = ad_ped_matrix, mit_matrix = mit_ped_matrix, cn_matrix = cn_ped_matrix, write_to_disk = FALSE)

  expect_true(is.data.frame(result3))
  expect_true(all(c("ID1", "ID2", "addRel", "mitRel", "cnuRel") %in% colnames(result3)))
  expect_equal(ncol(result3), 5) # Expect ID1, ID2, addRel, mitRel, and cnuRel
  expect_true(all(result3$addRel >= 0))
  expect_true(all(result3$mitRel %in% c(0, 1))) # Mitochondrial should be binary
  expect_true(all(result3$cnuRel >= 0))

  result2 <- com2links(add_matrix = ad_ped_matrix, cn_matrix = cn_ped_matrix, write_to_disk = FALSE)
  expect_true(is.data.frame(result2))
  expect_true(all(c("ID1", "ID2", "addRel", "cnuRel") %in% colnames(result2)))
  expect_equal(ncol(result2), 4) # Expect ID1, ID2, addRel, and cnuRel
  expect_true(all(result2$addRel >= 0))
  expect_true(all(result2$cnuRel >= 0))

  expect_equal(result3$cnuRel, result2$cnuRel)

  result1 <- com2links(cn_matrix = cn_ped_matrix, write_to_disk = FALSE)
  result1_legacy <- .com2links.legacy(cn_ped_matrix = cn_ped_matrix, writetodisk = FALSE)
  expect_true(is.data.frame(result1))
  expect_true(is.data.frame(result1_legacy))
  expect_true(all(c("ID1", "ID2", "cnuRel") %in% colnames(result1)))
  expect_true(all(c("ID1", "ID2", "cnuRel") %in% colnames(result1_legacy)))
  expect_equal(ncol(result1), 3) # Expect ID1, ID2, and cnuRel
  expect_equal(ncol(result1_legacy), 3) # Expect ID1, ID2, and cnuRel
  expect_true(all(result1$cnuRel >= 0))
  expect_true(all(result1_legacy$cnuRel >= 0))
  expect_equal(result3$cnuRel[result3$cnuRel == 1], result1$cnuRel[result1$cnuRel == 1])
  expect_equal(result3$cnuRel[result3$cnuRel == 1], result1_legacy$cnuRel[result1_legacy$cnuRel == 1])
  expect_equal(result2$cnuRel[result2$cnuRel == 1], result1$cnuRel[result1$cnuRel == 1])
  expect_equal(result2$cnuRel[result2$cnuRel == 1], result1_legacy$cnuRel[result1_legacy$cnuRel == 1])
  expect_equal(result1$cnuRel[result1$cnuRel == 1], result1_legacy$cnuRel[result1_legacy$cnuRel == 1])
})
test_that("com2links written version matchs", {
  data(hazard)
  ad_ped_matrix <- ped2com(hazard, component = "additive", adjacency_method = "direct", sparse = TRUE)
  mit_ped_matrix <- ped2com(hazard, component = "mitochondrial", adjacency_method = "direct", sparse = TRUE)
  cn_ped_matrix <- ped2com(hazard, component = "common nuclear", adjacency_method = "indexed", sparse = TRUE)

  result <- com2links(
    add_matrix = ad_ped_matrix,
    mit_matrix = mit_ped_matrix, cn_matrix = cn_ped_matrix,
    write_to_disk = TRUE, rel_pairs_file = "dataRelatedPairs_new.csv"
  )
  expect_true(is.null(result))

  written_data <- read.csv("dataRelatedPairs_new.csv")
  # remove the file
  expect_true(file.remove("dataRelatedPairs_new.csv"))
  expect_true(all(c("ID1", "ID2", "addRel", "mitRel", "cnuRel") %in% colnames(written_data)))

  result <- com2links(
    add_matrix = ad_ped_matrix,
    mit_matrix = mit_ped_matrix, cn_matrix = cn_ped_matrix,
    write_to_disk = FALSE
  )

  expect_true(is.data.frame(result))
  expect_true(all(c("ID1", "ID2", "addRel", "mitRel", "cnuRel") %in% colnames(result)))

  # Drop row names to avoid mismatches in expect_equal
  rownames(result) <- NULL
  rownames(written_data) <- NULL


  # Final comparison between written versions
  expect_equal(written_data, result)
})


test_that("com2links beta works", {
  data(hazard)
  ad_ped_matrix <- ped2com(hazard, component = "additive", adjacency_method = "direct", sparse = TRUE)
  mit_ped_matrix <- ped2com(hazard, component = "mitochondrial", adjacency_method = "direct", sparse = TRUE)
  cn_ped_matrix <- ped2com(hazard, component = "common nuclear", adjacency_method = "indexed", sparse = TRUE)

  # compare 2
  result_beta <- com2links(
    add_matrix = ad_ped_matrix,
    mit_matrix = mit_ped_matrix,
    write_to_disk = FALSE
  )

  expect_true(is.data.frame(result_beta))
  expect_true(all(c("ID1", "ID2", "addRel", "mitRel") %in% colnames(result_beta)))


  result <- .com2links.legacy(
    ad_ped_matrix = ad_ped_matrix,
    mit_ped_matrix = mit_ped_matrix,
    writetodisk = FALSE
  )

  expect_true(is.data.frame(result))
  expect_true(all(c("ID1", "ID2", "addRel", "mitRel") %in% colnames(result)))
  # Drop row names to avoid mismatches in expect_equal
  rownames(result) <- NULL
  rownames(result_beta) <- NULL

  # Final comparison between  versions
  expect_equal(result_beta, result)


  # write to disk
  result_disk <- com2links(
    add_matrix = ad_ped_matrix,
    mit_matrix = mit_ped_matrix,
    write_to_disk = TRUE
  )
  expect_true(file.exists("dataRelatedPairs.csv"))
  written_data <- read.csv("dataRelatedPairs.csv")
  # remove the file
  expect_true(file.remove("dataRelatedPairs.csv"))

  expect_true(all(c("ID1", "ID2", "addRel", "mitRel") %in% colnames(written_data)))
  rownames(written_data) <- NULL
  expect_equal(result_beta, written_data)
  expect_equal(result, written_data)
  # compare 1

  result_beta <- com2links(
    mit_matrix = mit_ped_matrix,
    write_to_disk = FALSE
  )

  expect_true(is.data.frame(result_beta))
  expect_true(all(c("ID1", "ID2", "mitRel") %in% colnames(result_beta)))


  result <- com2links(
    mit_matrix = mit_ped_matrix,
    write_to_disk = FALSE
  )

  expect_true(is.data.frame(result))
  expect_true(all(c("ID1", "ID2", "mitRel") %in% colnames(result)))
  # Drop row names to avoid mismatches in expect_equal
  rownames(result) <- NULL
  rownames(result_beta) <- NULL

  # Final comparison between  versions
  expect_equal(result_beta, result)
})

test_that("com2links correctly handles missing matrices", {
  data(hazard)
  #  ad_ped_matrix <- ped2add(hazard)

  expect_error(
    com2links(add_matrix = NULL, mit_matrix = NULL, cn_matrix = NULL),
    "At least one of 'add_matrix', 'mit_matrix', or 'cn_matrix' must be provided."
  )

  expect_error(com2links(add_matrix = hazard), "The 'add_matrix' must be a matrix or generalMatrix")
})

test_that("com2links correctly processes inbreeding dataset", {
  data(inbreeding)
  ad_ped_matrix <- ped2add(inbreeding, sparse = TRUE)
  mit_ped_matrix <- ped2mit(inbreeding, sparse = TRUE)
  cn_ped_matrix <- ped2cn(inbreeding, sparse = TRUE)

  result <- com2links(
    add_matrix = ad_ped_matrix,
    mit_matrix = mit_ped_matrix,
    cn_matrix = cn_ped_matrix,
    write_to_disk = FALSE
  )

  expect_true(is.data.frame(result))
  expect_true(all(c("ID1", "ID2", "addRel", "mitRel", "cnuRel") %in% colnames(result)))
  expect_equal(ncol(result), 5)
  expect_true(all(result$addRel >= 0))
  expect_true(all(result$mitRel %in% c(0, 1))) # Mitochondrial should be binary
  expect_true(all(result$cnuRel >= 0))
})


test_that("com2links writes correct data to disk", {
  data(hazard)
  ad_ped_matrix <- ped2add(hazard, sparse = TRUE)

  temp_file <- tempfile(fileext = ".csv")
  com2links(add_matrix = ad_ped_matrix, rel_pairs_file = temp_file, write_to_disk = TRUE)

  expect_true(file.exists(temp_file))
  written_data <- read.csv(temp_file)
  expect_true(all(c("ID1", "ID2", "addRel") %in% colnames(written_data)))
})

test_that("com2links handles large batch writing correctly", {
  set.seed(123)
  kpc <- 4
  Ngen <- 4
  marR <- 0.8
  sexR <- 0.5
  df_fam <- simulatePedigree(kpc = kpc, Ngen = Ngen, sexR = sexR, marR = marR)

  cn_ped_matrix <- ped2cn(df_fam, sparse = TRUE)

  temp_file <- tempfile(fileext = ".csv")
  com2links(cn_matrix = cn_ped_matrix, rel_pairs_file = temp_file, write_to_disk = TRUE, verbose = TRUE)

  expect_true(file.exists(temp_file))
  written_data <- read.csv(temp_file)
  expect_true(nrow(written_data) == 155) # Ensuring batch writing logic works
  expect_true(file.remove(temp_file))
})

test_that("com2links garbage collection does not affect output, using two components", {
  data(hazard)
  ad_ped_matrix <- ped2add(hazard, sparse = TRUE)
  mit_ped_matrix <- ped2mit(hazard, sparse = TRUE)
  cn_ped_matrix <- ped2cn(hazard, sparse = TRUE)

  result_gc <- com2links(
    add_matrix = ad_ped_matrix,
    mit_matrix = mit_ped_matrix,
    gc = TRUE, write_to_disk = FALSE
  )
  result_no_gc <- com2links(
    add_matrix = ad_ped_matrix,
    mit_matrix = mit_ped_matrix,
    gc = FALSE, write_to_disk = FALSE
  )

  expect_equal(result_gc, result_no_gc)

  result_gc <- com2links(
    add_matrix = ad_ped_matrix,
    cn_matrix = cn_ped_matrix,
    gc = TRUE, write_to_disk = FALSE
  )
  result_no_gc <- com2links(
    add_matrix = ad_ped_matrix,
    cn_matrix = cn_ped_matrix,
    gc = FALSE, write_to_disk = FALSE
  )

  expect_equal(result_gc, result_no_gc)

  result_gc <- com2links(
    mit_matrix = mit_ped_matrix,
    cn_matrix = cn_ped_matrix,
    gc = TRUE, write_to_disk = FALSE
  )
  result_no_gc <- com2links(
    mit_matrix = mit_ped_matrix,
    cn_matrix = cn_ped_matrix,
    gc = FALSE, write_to_disk = FALSE
  )

  expect_equal(result_gc, result_no_gc)
})


test_that("com2links handles mismatched matrix dimensions by subsetting to smallest", {
  data(hazard)
  subset_ids <- hazard$ID[seq_len(ceiling(nrow(hazard) / 2))]

  ad_small <- ped2add(hazard, sparse = TRUE, keep_ids = subset_ids)
  mit_ped_matrix <- ped2mit(hazard, sparse = TRUE)
  cn_ped_matrix <- ped2cn(hazard, sparse = TRUE)

  # All three matrices, ad is smaller
  result_mismatch <- com2links(
    add_matrix = ad_small,
    mit_matrix = mit_ped_matrix,
    cn_matrix = cn_ped_matrix,
    write_to_disk = FALSE
  )

  # Reference: all three matrices built from the same subset
  result_ref <- com2links(
    add_matrix = ad_small,
    mit_matrix = ped2mit(hazard, sparse = TRUE, keep_ids = subset_ids),
    cn_matrix = ped2cn(hazard, sparse = TRUE, keep_ids = subset_ids),
    write_to_disk = FALSE
  )

  expect_equal(result_mismatch, result_ref)

  # Only IDs from the smaller matrix should appear
  all_output_ids <- unique(c(result_mismatch$ID1, result_mismatch$ID2))
  expect_true(all(all_output_ids %in% as.numeric(dimnames(ad_small)[[1]])))
  expect_true(all(all_output_ids %in% as.numeric(dimnames(mit_ped_matrix)[[1]])))
  expect_true(all(all_output_ids %in% as.numeric(dimnames(cn_ped_matrix)[[1]])))

  # Check that the number of unique IDs in the output matches the number of IDs in the smallest matrix
  expect_equal(length(all_output_ids), length(subset_ids))

  # check that full matrix has more unique IDs than the smaller matrix
  expect_true(length(unique(c(
    dimnames(mit_ped_matrix)[[1]],
    dimnames(cn_ped_matrix)[[1]]
  ))) > length(subset_ids))
})

test_that("com2links mismatched dimensions with two matrices", {
  data(hazard)
  subset_ids <- hazard$ID[seq_len(ceiling(nrow(hazard) / 2))]

  ad_ped_matrix <- ped2add(hazard, sparse = TRUE)
  cn_small <- ped2cn(hazard, sparse = TRUE, keep_ids = subset_ids)

  # cn is smaller than ad
  result_mismatch <- com2links(
    add_matrix = ad_ped_matrix,
    cn_matrix = cn_small,
    write_to_disk = FALSE
  )

  result_ref <- com2links(
    add_matrix = ped2add(hazard, sparse = TRUE, keep_ids = subset_ids),
    cn_matrix = cn_small,
    write_to_disk = FALSE
  )

  expect_equal(result_mismatch, result_ref)
})

test_that("com2links mismatched dimensions with mit smaller", {
  data(hazard)
  subset_ids <- hazard$ID[seq_len(ceiling(nrow(hazard) / 2))]

  ad_ped_matrix <- ped2add(hazard, sparse = TRUE)
  mit_small <- ped2mit(hazard, sparse = TRUE, keep_ids = subset_ids)

  result_mismatch <- com2links(
    add_matrix = ad_ped_matrix,
    mit_matrix = mit_small,
    write_to_disk = FALSE
  )

  result_ref <- com2links(
    add_matrix = ped2add(hazard, sparse = TRUE, keep_ids = subset_ids),
    mit_matrix = mit_small,
    write_to_disk = FALSE
  )

  expect_equal(result_mismatch, result_ref)
  expect_true(all(unique(c(result_mismatch$ID1, result_mismatch$ID2)) %in% as.numeric(dimnames(mit_small)[[1]])))
  expect_true(all(unique(c(result_mismatch$ID1, result_mismatch$ID2)) %in% as.numeric(dimnames(ad_ped_matrix)[[1]])))
})

test_that("com2links attaches pedigree variables as _k1/_k2 columns", {
  data(hazard)
  ped <- ped2paternal(ped2maternal(hazard))
  ad_ped_matrix <- ped2add(ped, sparse = TRUE)
  mit_ped_matrix <- ped2mit(ped, sparse = TRUE)
  cn_ped_matrix <- ped2cn(ped, sparse = TRUE)

  vars <- c("famID", "momID", "dadID", "matID", "patID", "sex")

  check_values <- function(result) {
    row1 <- match(result$ID1, ped$ID)
    row2 <- match(result$ID2, ped$ID)
    for (v in vars) {
      expect_equal(result[[paste0(v, "_k1")]], ped[[v]][row1], info = v)
      expect_equal(result[[paste0(v, "_k2")]], ped[[v]][row2], info = v)
    }
  }

  # one, two, and three matrix branches
  one <- com2links(
    add_matrix = ad_ped_matrix, ped = ped,
    famID = "famID", momID = "momID", dadID = "dadID",
    matID = "matID", patID = "patID", extra_vars = "sex",
    write_to_disk = FALSE
  )
  two <- com2links(
    add_matrix = ad_ped_matrix, mit_matrix = mit_ped_matrix, ped = ped,
    famID = "famID", momID = "momID", dadID = "dadID",
    matID = "matID", patID = "patID", extra_vars = "sex",
    write_to_disk = FALSE
  )
  three <- com2links(
    add_matrix = ad_ped_matrix, mit_matrix = mit_ped_matrix,
    cn_matrix = cn_ped_matrix, ped = ped,
    famID = "famID", momID = "momID", dadID = "dadID",
    matID = "matID", patID = "patID", extra_vars = "sex",
    write_to_disk = FALSE
  )

  expected_cols <- as.vector(t(outer(vars, c("_k1", "_k2"), paste0)))
  expect_equal(colnames(one), c("ID1", "ID2", "addRel", expected_cols))
  expect_equal(colnames(two), c("ID1", "ID2", "addRel", "mitRel", expected_cols))
  expect_equal(colnames(three), c("ID1", "ID2", "addRel", "mitRel", "cnuRel", expected_cols))

  check_values(one)
  check_values(two)
  check_values(three)

  # relationship columns are unchanged by attaching pedigree variables
  plain <- com2links(
    add_matrix = ad_ped_matrix, mit_matrix = mit_ped_matrix,
    write_to_disk = FALSE
  )
  expect_equal(two[, c("ID1", "ID2", "addRel", "mitRel")], plain)
})

test_that("com2links attaches pedigree variables with include_all_links_1ped", {
  data(hazard)
  ped <- ped2maternal(hazard)
  result <- com2links(
    mit_matrix = ped2mit(ped, sparse = TRUE), ped = ped, matID = "matID",
    include_all_links = TRUE, write_to_disk = FALSE
  )
  expect_true(all(c("matID_k1", "matID_k2") %in% colnames(result)))
  row1 <- match(result$ID1, ped$ID)
  row2 <- match(result$ID2, ped$ID)
  expect_equal(result$matID_k1, ped$matID[row1])
  expect_equal(result$matID_k2, ped$matID[row2])
})

test_that("com2links writes pedigree variables to disk identically", {
  data(hazard)
  ped <- ped2paternal(ped2maternal(hazard))
  ad_ped_matrix <- ped2add(ped, sparse = TRUE)
  mit_ped_matrix <- ped2mit(ped, sparse = TRUE)

  in_memory <- com2links(
    add_matrix = ad_ped_matrix, mit_matrix = mit_ped_matrix, ped = ped,
    matID = "matID", patID = "patID", write_to_disk = FALSE
  )
  tmp <- withr::local_tempfile(fileext = ".csv")
  com2links(
    rel_pairs_file = tmp,
    add_matrix = ad_ped_matrix, mit_matrix = mit_ped_matrix, ped = ped,
    matID = "matID", patID = "patID", write_to_disk = TRUE, write_buffer_size = 7
  )
  on_disk <- utils::read.csv(tmp)
  expect_equal(colnames(on_disk), colnames(in_memory))
  expect_equal(nrow(on_disk), nrow(in_memory))
  expect_equal(on_disk$matID_k1, in_memory$matID_k1)
  expect_equal(on_disk$patID_k2, in_memory$patID_k2)
})

test_that("com2links validates pedigree variable arguments", {
  data(hazard)
  ad_ped_matrix <- ped2add(hazard, sparse = TRUE)

  expect_error(
    com2links(add_matrix = ad_ped_matrix, matID = "matID", write_to_disk = FALSE),
    "'ped' must be provided"
  )
  expect_error(
    com2links(add_matrix = ad_ped_matrix, ped = hazard, matID = "matID", write_to_disk = FALSE),
    "not columns in ped: matID"
  )
  expect_error(
    com2links(
      add_matrix = ad_ped_matrix, ped = hazard, personID = "personID",
      famID = "famID", write_to_disk = FALSE
    ),
    "personID 'personID' is not a column in ped"
  )
  expect_warning(
    result <- com2links(
      add_matrix = ad_ped_matrix, ped = hazard[hazard$ID != 1, ],
      famID = "famID", write_to_disk = FALSE
    ),
    "not found in ped"
  )
  expect_true(all(is.na(result$famID_k1[result$ID1 == 1])))
})

test_that("com2links attaches generation from gen_vector or a ped column in extra_vars", {
  data(hazard)
  ped <- hazard
  ped$gen <- ped2gen(ped)
  ad_ped_matrix <- ped2add(ped, sparse = TRUE)

  by_col <- com2links(
    add_matrix = ad_ped_matrix, ped = ped, extra_vars = "gen", write_to_disk = FALSE
  )
  by_vec <- com2links(
    add_matrix = ad_ped_matrix, gen_vector = ped2gen(ped), write_to_disk = FALSE
  )

  expect_equal(colnames(by_col), colnames(by_vec))
  expect_equal(colnames(by_vec), c("ID1", "ID2", "addRel", "gen_k1", "gen_k2"))
  expect_equal(by_vec$gen_k1, by_col$gen_k1)
  expect_equal(by_vec$gen_k2, by_col$gen_k2)

  row1 <- match(by_vec$ID1, ped$ID)
  row2 <- match(by_vec$ID2, ped$ID)
  expect_equal(by_vec$gen_k1, ped$gen[row1])
  expect_equal(by_vec$gen_k2, ped$gen[row2])

  # vector matched by name, not position
  shuffled <- ped2gen(ped)
  shuffled <- shuffled[rev(seq_along(shuffled))]
  expect_equal(
    com2links(add_matrix = ad_ped_matrix, gen_vector = shuffled, write_to_disk = FALSE),
    by_vec
  )

  # disk output matches
  tmp <- withr::local_tempfile(fileext = ".csv")
  com2links(
    rel_pairs_file = tmp, add_matrix = ad_ped_matrix, gen_vector = ped2gen(ped),
    write_to_disk = TRUE, write_buffer_size = 5
  )
  on_disk <- utils::read.csv(tmp)
  expect_equal(on_disk$gen_k1, by_vec$gen_k1)

  expect_error(
    com2links(add_matrix = ad_ped_matrix, gen_vector = unname(ped2gen(ped)), write_to_disk = FALSE),
    "'gen_vector' must be"
  )
  expect_warning(
    com2links(add_matrix = ad_ped_matrix, gen_vector = ped2gen(ped)[-1], write_to_disk = FALSE),
    "not found in names\\(gen_vector\\)"
  )
})

test_that("com2links deprecated argument names still work and warn", {
  data(hazard)
  add <- ped2add(hazard, sparse = TRUE)
  mit <- ped2mit(hazard, sparse = TRUE)
  cn <- ped2cn(hazard, sparse = TRUE)

  new <- com2links(add_matrix = add, mit_matrix = mit, cn_matrix = cn, write_to_disk = FALSE)

  expect_warning(
    expect_warning(
      expect_warning(
        expect_warning(
          old <- com2links(
            ad_ped_matrix = add, mit_ped_matrix = mit, cn_ped_matrix = cn, writetodisk = FALSE
          ),
          "'ad_ped_matrix' argument of 'com2links\\(\\)' is deprecated. Please use 'add_matrix'"
        ),
        "'mit_ped_matrix'.*deprecated.*'mit_matrix'"
      ),
      "'cn_ped_matrix'.*deprecated.*'cn_matrix'"
    ),
    "'writetodisk'.*deprecated.*'write_to_disk'"
  )
  expect_equal(old, new)

  # mt_ped_matrix alias
  expect_warning(
    old_mt <- com2links(mt_ped_matrix = mit, write_to_disk = FALSE),
    "'mt_ped_matrix'.*deprecated.*'mit_matrix'"
  )
  expect_equal(old_mt, com2links(mit_matrix = mit, write_to_disk = FALSE))

  # include_all_links_1ped alias
  expect_warning(
    old_all <- com2links(mit_matrix = mit, include_all_links_1ped = TRUE, write_to_disk = FALSE),
    "'include_all_links_1ped'.*deprecated.*'include_all_links'"
  )
  expect_equal(old_all, com2links(mit_matrix = mit, include_all_links = TRUE, write_to_disk = FALSE))

  # positional calls keep working: rel_pairs_file, then the additive matrix
  expect_equal(
    com2links("unused.csv", add, write_to_disk = FALSE),
    com2links(add_matrix = add, write_to_disk = FALSE)
  )

  # supplying both the new and deprecated name is an error
  expect_error(
    com2links(add_matrix = add, ad_ped_matrix = add, write_to_disk = FALSE),
    "Supply only one of 'add_matrix' and its deprecated alias 'ad_ped_matrix'"
  )
  expect_error(
    com2links(add_matrix = add, write_to_disk = FALSE, writetodisk = FALSE),
    "Supply only one of 'write_to_disk' and its deprecated alias 'writetodisk'"
  )
})

test_that("legacy positional matrix arguments expose compatibility failures", {
  ids <- c("1", "2")
  mit <- Matrix::sparseMatrix(
    i = c(1L, 2L, 1L, 2L), j = c(1L, 1L, 2L, 2L),
    x = rep(1, 4), dims = c(2L, 2L), dimnames = list(ids, ids)
  )
  cn <- mit
  cn@x <- c(1, 0.5, 0.5, 1)

  expect_warning(
    positional_mit <- com2links("unused.csv", NULL, NULL, mit, writetodisk = FALSE),
    "'writetodisk'.*deprecated"
  )

  expect_warning(
    positional_mit_cn <- com2links("unused.csv", NULL, cn, mit, writetodisk = FALSE),
    "'writetodisk'.*deprecated"
  )
  named_mit <- com2links(mit_matrix = mit, write_to_disk = FALSE)
  named_mit_cn <- com2links(mit_matrix = mit, cn_matrix = cn, write_to_disk = FALSE)

  expect_equal(positional_mit, com2links(cn_matrix = mit, write_to_disk = FALSE))
  expect_equal(positional_mit_cn,
               com2links(cn_matrix = mit, mit_matrix = cn, write_to_disk = FALSE))

  expect_failure(expect_equal(positional_mit, named_mit))
  expect_failure(expect_equal(positional_mit_cn, named_mit_cn))

  expect_error(
    com2links("unused.csv", NULL, NULL, mit, cn, write_to_disk = FALSE),
    "'gen_vector' must be the named numeric vector"
  )
})
