# ── Shared pedigrees ──────────────────────────────────────────────────────────

# A + B -> C, D (brothers). C + E -> F. Uncle D + niece F -> G.
# G is generation 3 through D but generation 4 through F.
uncle_niece_ped <- data.frame(
  ID = 1:7, # A   B   C  D  E   F   G
  momID = c(NA, NA, 2, 2, NA, 5, 6),
  dadID = c(NA, NA, 1, 1, NA, 3, 4)
)

# A + B -> C, D. C + E -> F. D + G -> H. Uncle D + niece F -> I. H + I -> J.
# Two married-in spouses (E, G) and a union across generations.
uncle_niece_ped_10 <- data.frame(
  ID = 1:10, #  A   B  C  D   E  F   G  H  I  J
  momID = c(NA, NA, 2, 2, NA, 5, NA, 7, 6, 9),
  dadID = c(NA, NA, 1, 1, NA, 3, NA, 4, 4, 8)
)

# A + B -> P. P + Q -> C. X + Y -> E (married in, with recorded parents).
# C + E -> F. E's line connects to the family only through F, so it is
# anchored by F: E sits in their spouse C's row, and X, Y in P and Q's row.
inlaw_ped <- data.frame(
  ID = 1:9, #  A   B   Q  P  C   X   Y  E  F
  momID = c(NA, NA, NA, 2, 3, NA, NA, 7, 8),
  dadID = c(NA, NA, NA, 1, 4, NA, NA, 6, 5)
)



mz_ped <- data.frame(
  ID = c(1, 2, 3, 4),
  momID = c(NA, NA, 2, 2),
  dadID = c(NA, NA, 1, 1),
  sex = c("M", "F", "M", "M"),
  twinID = c(NA, NA, 4, 3),
  zygosity = c(NA, NA, "MZ", "MZ")
)

dz_ped <- data.frame(
  ID = c(1, 2, 3, 4),
  momID = c(NA, NA, 2, 2),
  dadID = c(NA, NA, 1, 1),
  sex = c("M", "F", "M", "F"),
  twinID = c(NA, NA, 4, 3),
  zygosity = c(NA, NA, "DZ", "DZ")
)

# ── Shared test helpers ───────────────────────────────────────────────────────

# Run generation row, returning the result in ID order with warnings muffled
gen_method_quiet <- function(ped, sort = FALSE, component = "generation row") {
  g <- withCallingHandlers(
    ped2com(ped, component = component, sparse = FALSE),
    warning = function(w) {
      if (grepl("cannot be assigned to discrete generation rows", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
  if (sort) {
    g[as.character(sort(ped$ID))]
  } else {
    g
  }
}

gen_row_quiet <- function(ped) {
  gen_method_quiet(ped, sort = TRUE, component = "generation row")
}


gen_dis_quiet <- function(ped) {
  gen_method_quiet(ped, sort = TRUE, component = "generation distance")
}


# Row gap (child row - parent row) for every parent-child pair
parent_child_gaps <- function(ped, gen) {
  kids <- c(ped$ID, ped$ID)
  pars <- c(ped$momID, ped$dadID)
  keep <- !is.na(pars)
  unname(gen[as.character(kids[keep])] - gen[as.character(pars[keep])])
}

# Give everyone in `ped` a new ID, keeping the family the same
relabel_ped <- function(ped, new_ids) {
  map <- stats::setNames(new_ids, ped$ID)
  data.frame(
    ID = unname(map[as.character(ped$ID)]),
    momID = unname(map[as.character(ped$momID)]),
    dadID = unname(map[as.character(ped$dadID)])
  )
}

# Rows for each person of `ped`, in the order of ped$ID
gen_row_by_person <- function(ped) {
  g <- gen_row_quiet(ped)
  unname(g[as.character(ped$ID)])
}



# ── Internal helpers  check──────────────────────────────────────────────────────────

test_that(".assignParentValue works", {
  expect_equal(.assignParentValue("generation"), .5)
  expect_equal(.assignParentValue("additive"), .5)
  expect_equal(.assignParentValue("generation row"), .5)
  expect_equal(.assignParentValue("generation depth"), .5)
  expect_equal(.assignParentValue("common nuclear"), 1)
  expect_equal(.assignParentValue("mitochondrial"), 1)
  expect_equal(.assignParentValue("mtdna"), 1)
  expect_equal(.assignParentValue("mitochondria"), 1)

  expect_error(
    .assignParentValue("unknown component"),
    "Don't know how to set parental value"
  )
})



# ── MZ twins: basic behavior ──────────────────────────────────────────────────

test_that("MZ twins coded at relatedness 1 via twinID column (minimal data.frame)", {
  # Simple pedigree: two parents and two MZ twin children
  ped <- mz_ped

  # Without mz_twins: siblings get 0.5
  r_no_mz <- ped2add(ped, mz_twins = FALSE, sparse = FALSE)
  expect_equal(r_no_mz["3", "4"], 0.5)
  expect_equal(r_no_mz["4", "3"], 0.5)

  # With mz_twins: MZ twins get 1.0
  r_mz <- ped2add(ped, mz_twins = TRUE, sparse = FALSE)
  expect_equal(r_mz["3", "4"], 1.0)
  expect_equal(r_mz["4", "3"], 1.0)

  # Self-relatedness should still be 1
  expect_equal(r_mz["3", "3"], 1.0)
  expect_equal(r_mz["4", "4"], 1.0)

  # Parent-child relatedness unchanged
  expect_equal(r_mz["3", "1"], 0.5)
  expect_equal(r_mz["4", "1"], 0.5)
  expect_equal(r_mz["3", "2"], 0.5)
  expect_equal(r_mz["4", "2"], 0.5)
})

test_that("MZ twins without zygosity column assumes all twinID pairs are MZ", {
  ped <- mz_ped
  ped$zygosity <- NULL

  r_mz <- ped2add(ped, mz_twins = TRUE, sparse = FALSE)
  expect_equal(r_mz["3", "4"], 1.0)
  expect_equal(r_mz["4", "3"], 1.0)
})

test_that("DZ twins with zygosity column are NOT modified", {
  ped <- dz_ped
  r_dz <- ped2add(ped, mz_twins = TRUE, sparse = FALSE)
  # DZ twins remain at sibling relatedness = 0.5
  expect_equal(r_dz["3", "4"], 0.5)
  expect_equal(r_dz["4", "3"], 0.5)
})


# ── MZ twins: downstream relationships ────────────────────────────────────────

test_that("MZ twins: downstream child relatedness is correct", {
  # 3-generation pedigree: parents -> MZ twins -> twin2 has a child
  ped <- data.frame(
    ID = c(1, 2, 3, 4, 5, 6),
    momID = c(NA, NA, 2, 2, NA, 4),
    dadID = c(NA, NA, 1, 1, NA, 5),
    sex = c("M", "F", "M", "M", "F", "M"),
    twinID = c(NA, NA, 4, 3, NA, NA),
    zygosity = c(NA, NA, "MZ", "MZ", NA, NA)
  )

  r_mz <- ped2add(ped, mz_twins = TRUE, sparse = FALSE)

  # MZ twins at 1.0
  expect_equal(r_mz["3", "4"], 1.0)

  # Child of twin2 (ID=4) should be 0.5 to twin2 (parent)
  expect_equal(r_mz["6", "4"], 0.5)

  # Child of twin2 should ALSO be 0.5 to twin1 (genetically identical to parent)
  expect_equal(r_mz["6", "3"], 0.5)

  # Diagonal for both twins should be clean (no inflation)
  expect_equal(r_mz["3", "3"], 1.0)
  expect_equal(r_mz["4", "4"], 1.0)
})

test_that("MZ twins coded at relatedness 1 via twinID column", {
  # Simple pedigree: two parents and two MZ twin children
  ped <- potter

  mz_method_opts <- c("addtwins", "merging")

  for (mz_method in mz_method_opts) {
    #  mz_method <- "merging" # "addtwins"
    # Without mz_twins: siblings get 0.5
    r_no_mz <- ped2add(ped, mz_twins = FALSE, sparse = FALSE, mz_method = mz_method)
    expect_equal(r_no_mz["12", "13"], 0.5)
    expect_equal(r_no_mz["13", "12"], 0.5)

    # With mz_twins: MZ twins get 1.0
    r_mz <- ped2add(ped, mz_twins = TRUE, sparse = FALSE, mz_method = mz_method)
    expect_equal(r_mz["12", "13"], 1.0)
    expect_equal(r_mz["13", "12"], 1.0)

    # Self-relatedness should still be 1
    expect_equal(r_mz["12", "12"], 1.0)
    expect_equal(r_mz["13", "13"], 1.0)

    # Parent-child relatedness unchanged
    expect_equal(r_mz["12", "9"], 0.5)
    expect_equal(r_mz["13", "9"], 0.5)
    expect_equal(r_mz["12", "10"], 0.5)
    expect_equal(r_mz["13", "10"], 0.5)
  }
  ped_kids <- potter

  # Add a child to one of the MZ twins

  ped_kids <- BGmisc:::.addPersonToPed(ped_kids, sex = 0, momID = NA, dadID = NA, personID = 31)
  ped_kids <- BGmisc:::.addPersonToPed(ped_kids, sex = 0, momID = NA, dadID = NA, personID = 32)
  ped_kids <- BGmisc:::.addPersonToPed(ped_kids, sex = 0, momID = 31, dadID = 12, personID = 33)
  ped_kids <- BGmisc:::.addPersonToPed(ped_kids, sex = 0, momID = 32, dadID = 13, personID = 34)
  ped_kids <- BGmisc:::.addPersonToPed(ped_kids, sex = 0, momID = 31, dadID = 13, personID = 35)


  for (mz_method in mz_method_opts) {
    r_kids <- ped2add(ped_kids, mz_twins = TRUE, sparse = FALSE, mz_method = mz_method)
    # Child of twin1 (ID=31) should be 0.5 to twin1 (parent)
    expect_equal(r_kids["33", "12"], 0.5)
    # Child of twin1 should ALSO be 0.5 to twin2 (genetically identical to parent)
    expect_equal(r_kids["33", "13"], 0.5)
    # Child of twin2 (ID=32) should be 0.5 to twin
    expect_equal(r_kids["34", "13"], 0.5)
    # Child of twin2 should ALSO be 0.5 to twin1 (genetically identical to parent)
    expect_equal(r_kids["34", "12"], 0.5)

    # different moms should be 0.25 with different mz twin dads
    expect_equal(r_kids["34", "33"], 0.25)
    expect_equal(r_kids["34", "35"], 0.25)

    # same mom, different mz twin dads should be 0.5
    expect_equal(r_kids["33", "35"], 0.5)
  }

  r_mz1 <- ped2add(ped_kids, mz_twins = TRUE, sparse = FALSE, mz_method = mz_method_opts[1])

  r_mz2 <- ped2add(ped_kids, mz_twins = TRUE, sparse = FALSE, mz_method = mz_method_opts[2])

  expect_equal(r_mz1, r_mz2)
})


# ── MZ twins: complex pedigrees ───────────────────────────────────────────────

# ── MZ twins: complex pedigrees ───────────────────────────────────────────────

local({
  withr::local_seed(1667)

  # ── Construct base pedigree ────────────────────────────────────────────────

  # Simulate a five-generation pedigree with MZ twins in generation 3.
  # This allows us to introduce inbreeding above and below the twins
  # while holding the underlying pedigree structure constant.

  Ngen <- 5
  kpc <- 4
  sexR <- .50 # sometimes fails above .5
  marR <- 1

  gen_twin <- 3

  df_midgen_base <- simulatePedigree(kpc = kpc,
                                     Ngen = Ngen,
                                     sexR = sexR,
                                     marR = marR, beta = TRUE) |>
    makeTwins(gen_twin = gen_twin)

  # Identify the MZ twins
  twinIDS <- findMZtwins(df_midgen_base,
                         returnRows = FALSE,
                         returnIDs = TRUE, returnAsList = FALSE
  )

  # Identify the parents of the twins
  moms_of_twins <- df_midgen_base$momID[df_midgen_base$ID %in% c(twinIDS$twin1_id, twinIDS$twin2_id)] %>% unique()
  dads_of_twins <- df_midgen_base$dadID[df_midgen_base$ID %in% c(twinIDS$twin1_id, twinIDS$twin2_id)] %>% unique()
  parents_of_twins <- unique(c(moms_of_twins, dads_of_twins))

  # Identify the grandparents of the twins
  grandmothers_of_twins <- df_midgen_base$momID[df_midgen_base$ID %in% parents_of_twins] %>% unique()
  grandfathers_of_twins <- df_midgen_base$dadID[df_midgen_base$ID %in% parents_of_twins] %>% unique()
  grandfathers_of_twins <- grandfathers_of_twins[!is.na(grandfathers_of_twins)]
  grandmothers_of_twins <- grandmothers_of_twins[!is.na(grandmothers_of_twins)]
  grandparents_of_twins <- unique(c(grandmothers_of_twins, grandfathers_of_twins))

  # Identify the children of the twins
  female_children_of_twins <- df_midgen_base$ID[(df_midgen_base$momID %in% c(twinIDS$twin1_id, twinIDS$twin2_id) | df_midgen_base$dadID %in% c(twinIDS$twin1_id, twinIDS$twin2_id)) & df_midgen_base$sex == "F"] %>% unique()

  male_children_of_twins <- df_midgen_base$ID[(df_midgen_base$momID %in% c(twinIDS$twin1_id, twinIDS$twin2_id) | df_midgen_base$dadID %in% c(twinIDS$twin1_id, twinIDS$twin2_id)) & df_midgen_base$sex == "M"] %>% unique()

  children_of_twins <- c(male_children_of_twins, female_children_of_twins)

  # ── Construct pedigree with inbreeding below the twins ─────────────────────

  # Introduce a mating between two children of the twins.
  df_midgen_below <- df_midgen_base |>
    makeInbreeding(ID_mate1 = male_children_of_twins[1],
                   ID_mate2 = female_children_of_twins[length(female_children_of_twins)])

  # ── Construct pedigree with inbreeding above the twins ─────────────────────

  # Assign the same parents to both parents of the twins.
  df_midgen_above <- df_midgen_base

  df_midgen_above$momID[df_midgen_above$ID %in% parents_of_twins] <- grandmothers_of_twins[1]
  df_midgen_above$dadID[df_midgen_above$ID %in% parents_of_twins] <- grandfathers_of_twins[1]

  # Optional visualization for debugging
  if (FALSE) {
    df_midgen_below %>%
      rename(personID = ID) %>%
      ggpedigree::ggPedigreeInteractive(config = list(
        code_male = "M", focal_fill_personID = twinIDS$twin1_id,
        focal_fill_include = TRUE,
        sex_color_include = FALSE
      ))
  }

  # ── Shared expectations for complex MZ pedigrees ───────────────────────────

  expect_mz_relatedness <- function(df_midgen) {

    # Calculate additive relatedness using both MZ implementations
    # and a baseline treating twins as ordinary siblings.
    #
    # r_mz1: merging
    # r_mz2: addtwins
    # r_mz3: MZ adjustment disabled

    r_mz1 <- df_midgen |>
      ped2add(mz_method = "merging", mz_twins = TRUE)

    r_mz2 <- df_midgen |>
      ped2add(mz_method = "addtwins", mz_twins = TRUE)

    r_mz3 <- df_midgen |>
      ped2add(mz_twins = FALSE)

    # Identify the twins and their immediate children
    twin_rows <- which(!is.na(df_midgen$twinID))
    child_rows <- which(df_midgen$momID %in% df_midgen$ID[twin_rows] | df_midgen$dadID %in% df_midgen$ID[twin_rows])

    family_rows <- unique(c(twin_rows, child_rows))
    family_ids <- as.character(df_midgen$ID[family_rows])

    # ── Immediate family relatedness: indexed by row ─────────────────────────

    # Both MZ methods should produce equivalent family relatedness.
    expect_equal(as.matrix(r_mz1[family_rows, family_rows]),
                 as.matrix(r_mz2[family_rows, family_rows]), tolerance = 1e-10,
                 info = "Family relatedness differs between MZ methods by row")

    # Accounting for MZ twins should increase aggregate family relatedness.
    expect_gt(sum(as.matrix(r_mz1[family_rows, family_rows])), sum(as.matrix(r_mz3[family_rows, family_rows])))

    expect_gt(sum(as.matrix(r_mz2[family_rows, family_rows])), sum(as.matrix(r_mz3[family_rows, family_rows])))

    # ── Immediate family relatedness: indexed by ID ──────────────────────────

    # Verify the same relationships using individual IDs.
    expect_equal(as.matrix(r_mz1[family_ids, family_ids]),
                 as.matrix(r_mz2[family_ids, family_ids]), tolerance = 1e-10,
                 info = "Family relatedness differs between MZ methods by ID")

    expect_gt(sum(as.matrix(r_mz1[family_ids, family_ids])), sum(as.matrix(r_mz3[family_ids, family_ids])))

    expect_gt(sum(as.matrix(r_mz2[family_ids, family_ids])), sum(as.matrix(r_mz3[family_ids, family_ids])))

    # ── Full pedigree relatedness ────────────────────────────────────────────

    # Align individuals by ID before comparing the complete matrices.
    r_mz1_ordered <- r_mz1[order(rownames(r_mz1)), order(colnames(r_mz1))]
    r_mz2_ordered <- r_mz2[order(rownames(r_mz2)), order(colnames(r_mz2))]

    expect_equal(r_mz1_ordered, r_mz2_ordered, tolerance = 1e-10,
                 info = "Full pedigree relatedness differs between MZ methods")

    # ── Sparse matrix classes ────────────────────────────────────────────────

    # All three calculations should return sparse matrices.
    expect_s4_class(r_mz1, "sparseMatrix")
    expect_s4_class(r_mz2, "sparseMatrix")
    expect_s4_class(r_mz3, "sparseMatrix")

    # ── Sparse matrix storage ────────────────────────────────────────────────

    # Compare the lengths of the sparse matrix storage slots.
    # i: row indices
    # x: stored numerical values
    # p: column pointers

    for (s in c("i", "x", "p")) {
      expect_equal(length(methods::slot(r_mz1, s)), length(methods::slot(r_mz2, s)),
                   info = paste("Merging vs addtwins: slot", s))
      expect_equal(length(methods::slot(r_mz1, s)), length(methods::slot(r_mz3, s)),
                   info = paste("Merging vs no MZ adjustment: slot", s))
    }
  }

  # ── Complex pedigree tests ─────────────────────────────────────────────────

  test_that("MZ methods agree in a multigenerational pedigree", {
    expect_mz_relatedness(df_midgen_base)
  })

  test_that("MZ methods agree with inbreeding below the twins", {
    expect_mz_relatedness(df_midgen_below)
  })

  test_that("MZ methods agree with inbreeding above the twins", {
    expect_mz_relatedness(df_midgen_above)
  })
})


# ── Generation components: API ────────────────────────────────────────────────

test_that("generation component options are explicit", {
  data(hazard)

  expect_silent(ped2com(hazard, component = "generation"))
  expect_silent(ped2com(hazard, component = "generation row"))
  expect_silent(ped2com(hazard, component = "generation depth"))
})


test_that("generation alias matches generation row", {
  data(hazard)

  gen_default <- ped2com(
    hazard,
    component = "generation",
    sparse = FALSE
  )
  gen_row <- ped2com(
    hazard,
    component = "generation row",
    sparse = FALSE
  )

  expect_equal(gen_default, gen_row)
  expect_equal(ped2gen(hazard, sparse = FALSE), gen_row)
})


test_that("generation defaults to original ancestor-row behavior", {
  data(hazard)

  gen_default <- ped2gen(hazard, sparse = FALSE)
  gen_depth <- ped2com(
    hazard,
    component = "generation row",
    sparse = FALSE
  )

  founders <- is.na(hazard$momID) & is.na(hazard$dadID)

  expect_equal(gen_default, gen_depth)
  expect_false(all(gen_default[founders] == 1))
  expect_equal(
    unname(gen_default[!founders]),
    as.integer(hazard$gen[!founders])
  )
})


test_that("ped2gen defaults", {
  data(hazard)
  df_hazard <- hazard
  df_hazard$gen_og <- df_hazard$gen

  # Recalculate generations
  df_hazard$gen_default <- ped2gen(df_hazard, sparse = FALSE)
  df_hazard$gen_depth <- ped2com(df_hazard, component = "generation depth", sparse = FALSE)
  df_hazard$gen_row <- ped2com(df_hazard, component = "generation row", sparse = FALSE)
  df_hazard$gen <- df_hazard$gen_row
  expect_true(is.numeric(df_hazard$gen))
  expect_equal(df_hazard$gen_default, df_hazard$gen_row)
  expect_equal(df_hazard$gen_default, df_hazard$gen_og)


  # all differences should be 0 except for founders because the og data uses spouses to set generation for founders

  df_hazard$gen_diff <- abs(df_hazard$gen_og - df_hazard$gen)
  expect_false(all(df_hazard$gen[is.na(df_hazard$momID) & is.na(df_hazard$dadID)] == 1)) # shouldn't all be 1
  expect_true(all(df_hazard$gen_diff == 0)) # Non-founders match original

  # check min generation for children of founders
  founders <- df_hazard$ID[is.na(df_hazard$momID) & is.na(df_hazard$dadID)]
  expect_true(all(df_hazard$gen[df_hazard$momID %in% founders | df_hazard$dadID %in% founders] > 1)) # Children of founders > 1

  # get min generation for children of founders by founder
  for (f in founders) {
    children <- df_hazard$ID[df_hazard$momID == f | df_hazard$dadID == f]
    if (length(children) > 0) {
      df_hazard$min_gen_children[df_hazard$ID == f] <- min(df_hazard$gen[df_hazard$ID %in% children])
    }
  }

  expect_true(all(df_hazard$min_gen_children[df_hazard$ID %in% founders] > 1)) # Children of founders should be generation 2
  expect_true(all(is.na(df_hazard$min_gen_children[!df_hazard$ID %in% founders])))


  # reconstruct the orginal generation values from generated values of children
  expect_true(all(df_hazard$min_gen_children[df_hazard$ID %in% founders] - 1 == df_hazard$gen_og[df_hazard$ID %in% founders]))
})

# ── Generation depth ──────────────────────────────────────────────────────────

test_that("generation depth places hazard founders in generation 1 and preserves non-founder rows", {
  data(hazard)
  df_hazard <- hazard
  df_hazard$gen_og <- df_hazard$gen

  # Recalculate generations
  df_hazard$gen_default <- ped2gen(df_hazard, sparse = FALSE)
  df_hazard$gen_depth <- ped2com(df_hazard, component = "generation depth", sparse = FALSE)
  df_hazard$gen <- df_hazard$gen_depth

  expect_true(is.numeric(df_hazard$gen))

  # all differences should be 0 except for founders because the og data uses spouses to set generation for founders

  df_hazard$gen_diff <- abs(df_hazard$gen_og - df_hazard$gen)
  expect_true(all(df_hazard$gen[is.na(df_hazard$momID) & is.na(df_hazard$dadID)] == 1)) # Founders all be 1
  expect_true(all(df_hazard$gen_diff[!(is.na(df_hazard$momID) & is.na(df_hazard$dadID))] == 0)) # Non-founders match original

  # check min generation for children of founders
  founders <- df_hazard$ID[is.na(df_hazard$momID) & is.na(df_hazard$dadID)]
  expect_true(all(df_hazard$gen[df_hazard$momID %in% founders | df_hazard$dadID %in% founders] > 1)) # Children of founders > 1

  # get min generation for children of founders by founder
  for (f in founders) {
    children <- df_hazard$ID[df_hazard$momID == f | df_hazard$dadID == f]
    if (length(children) > 0) {
      df_hazard$min_gen_children[df_hazard$ID == f] <- min(df_hazard$gen[df_hazard$ID %in% children])
    }
  }

  expect_true(all(df_hazard$min_gen_children[df_hazard$ID %in% founders] > 1)) # Children of founders should be generation 2
  expect_true(all(is.na(df_hazard$min_gen_children[!df_hazard$ID %in% founders])))


  # reconstruct the orginal generation values from generated values of children
  expect_true(all(df_hazard$min_gen_children[df_hazard$ID %in% founders] - 1 == df_hazard$gen_og[df_hazard$ID %in% founders]))
})



# ── Generation row ────────────────────────────────────────────────────────────

test_that("generation row returns pedigree row generations for hazard", {
  data(hazard)
  gen <- ped2com(
    hazard,
    component = "generation row",
    sparse = FALSE
  )
  expect_true(is.numeric(gen))
  expect_equal(
    unname(gen),
    as.integer(hazard$gen)
  )
  expect_equal(
    names(gen),
    as.character(hazard$ID)
  )
})


test_that("generation row places later entrants from children and propagates the row", {
  ped <- data.frame(
    ID = 1:8,
    momID = c(
      NA, NA, 2, 2,
      4, 4, 6, NA
    ),
    dadID = c(
      NA, NA, 1, 1,
      3, 8, 5, NA
    )
  )

  gen_row <- ped2com(
    ped,
    component = "generation row",
    sparse = FALSE
  )

  expect_equal(
    unname(gen_row),
    c(1L, 1L, 2L, 2L, 3L, 3L, 4L, 2L)
  )
})


test_that("generation row anchors a married-in line with recorded parents by its child", {
  n_warn <- 0L
  gen <- withCallingHandlers(
    ped2com(inlaw_ped, component = "generation row", sparse = FALSE),
    warning = function(w) {
      n_warn <<- n_warn + 1L
      invokeRestart("muffleWarning")
    }
  )
  gen <- gen[as.character(inlaw_ped$ID)]

  # A B Q P C X Y E F
  expect_equal(unname(gen), c(1L, 1L, 2L, 2L, 3L, 2L, 2L, 3L, 4L))
  # No inbreeding here, so every child is exactly one row below each parent
  expect_true(all(parent_child_gaps(inlaw_ped, gen) == 1L))
  expect_equal(n_warn, 0L)
})

# ── Generation row: conflicting parent-child paths ───────────────────────────
#
# Some pedigrees have no consistent row layout, e.g. unions across
# generations. For these, generation row should warn and still return rows
# where every child sits below each of their parents.

test_that("generation row rejects pedigrees that cannot be placed in discrete rows", {
  ped <- data.frame(
    ID = 1:5,
    momID = c(NA, NA, 1, 2, 1),
    dadID = c(NA, NA, NA, 3, 2)
  )

  suppressWarnings(expect_warning(
    ped2com(
      ped,
      component = "generation row",
      sparse = FALSE
    ),
    "cannot be assigned to discrete generation rows"
  ))
})


test_that("generation row warns when rows conflict", {
  suppressWarnings(expect_warning(
    ped2com(uncle_niece_ped, component = "generation row", sparse = FALSE),
    "cannot be assigned to discrete generation rows"
  ))
})

test_that("generation row warns only once per call when rows conflict", {
  n_warn <- 0L
  withCallingHandlers(
    ped2com(uncle_niece_ped_10, component = "generation row", sparse = FALSE),
    warning = function(w) {
      n_warn <<- n_warn + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_equal(n_warn, 1L)
})

test_that("generation row keeps every child below their parents when rows conflict", {
  gen <- gen_row_quiet(uncle_niece_ped)
  expect_true(all(parent_child_gaps(uncle_niece_ped, gen) >= 1))

  ped <- data.frame(
    ID = 1:5,
    momID = c(NA, NA, 1, 2, 1),
    dadID = c(NA, NA, NA, 3, 2)
  )
  gen <- gen_row_quiet(ped)
  expect_true(all(parent_child_gaps(ped, gen) >= 1))
})

test_that("generation row places the inbred line by its longest path", {
  gen <- gen_row_quiet(uncle_niece_ped)
  # Founders A, B in row 1; brothers C, D together in row 2
  expect_equal(unname(gen[c("1", "2")]), c(1L, 1L))
  expect_equal(unname(gen[c("3", "4")]), c(2L, 2L))
  # Niece F below her father C; G below F (the longer path)
  expect_equal(unname(gen["6"]), 3L)
  expect_equal(unname(gen["7"]), 4L)
})

# ── Generation row: order comes from the tree, not the data ─────────────────
#
# Rows must not depend on the order of rows in `ped` or on the ID values.

test_that("generation row result does not depend on row order when rows conflict", {
  forward <- gen_row_quiet(uncle_niece_ped)
  reversed <- gen_row_quiet(uncle_niece_ped[nrow(uncle_niece_ped):1, ])
  expect_equal(reversed, forward)
})

test_that("generation row result does not depend on shuffled row order", {
  forward <- gen_row_quiet(uncle_niece_ped_10)
  withr::with_seed(2024, {
    for (i in 1:20) {
      shuffled <- uncle_niece_ped_10[sample(nrow(uncle_niece_ped_10)), ]
      expect_equal(gen_row_quiet(shuffled), forward)
    }
  })
})

test_that("generation row result does not depend on which person is the first row", {
  for (ped in list(uncle_niece_ped, uncle_niece_ped_10, inlaw_ped)) {
    expected <- gen_row_quiet(ped)
    for (k in seq_len(nrow(ped))) {
      first_k <- ped[c(k, setdiff(seq_len(nrow(ped)), k)), ]
      expect_equal(gen_row_quiet(first_k), expected)
    }
  }
})

test_that("generation row result does not depend on ID values", {
  withr::with_seed(2024, {
    for (ped in list(uncle_niece_ped, uncle_niece_ped_10, inlaw_ped)) {
      expected <- gen_row_by_person(ped)
      for (i in 1:20) {
        relabelled <- relabel_ped(ped, sample(nrow(ped)) + 1000L)
        expect_equal(gen_row_by_person(relabelled), expected)
      }
    }
  })
})

test_that("generation row is stable across row order and IDs in package data", {
  data(inbreeding, hazard, potter, package = "BGmisc", envir = environment())
  peds <- list(
    inbreeding = inbreeding[, c("ID", "momID", "dadID")],
    hazard = hazard[, c("ID", "momID", "dadID")],
    potter = data.frame(
      ID = potter$personID, momID = potter$momID, dadID = potter$dadID
    )
  )

  withr::with_seed(2024, {
    for (ped in peds) {
      expected <- gen_row_by_person(ped)

      # Every child sits below each of their parents
      gen <- stats::setNames(expected, ped$ID)
      expect_true(all(parent_child_gaps(ped, gen) >= 1L, na.rm = TRUE))

      for (i in 1:10) {
        shuffled <- ped[sample(nrow(ped)), ]
        expect_equal(
          unname(suppressWarnings(
            ped2com(shuffled, component = "generation row", sparse = FALSE)
          )[as.character(ped$ID)]),
          expected
        )
        relabelled <- relabel_ped(ped, sample(nrow(ped)) + 100000L)
        expect_equal(gen_row_by_person(relabelled), expected)
      }
    }
  })
})


# ── keep_ids: basic behavior ──────────────────────────────────────────────────

test_that("keep_ids = NULL returns full pedigree matrix", {
  data(hazard)
  r_full <- ped2com(hazard,
                    component = "additive", sparse = FALSE,
                    keep_ids = NULL
  )
  expect_equal(nrow(r_full), nrow(hazard))
})


test_that("keep_ids subset produces correct relatedness values", {
  data(hazard)
  keep <- as.character(hazard$ID[5:10])

  r_full <- ped2com(hazard,
                    component = "additive", sparse = FALSE,
                    keep_ids = NULL
  )
  r_sub <- ped2com(hazard,
                   component = "additive", sparse = FALSE,
                   keep_ids = keep
  )

  expect_equal(dim(r_sub), c(length(keep), length(keep)))
  expect_equal(rownames(r_sub), keep)

  # values in the subset must match the corresponding entries of the full matrix
  expect_equal(r_sub, r_full[keep, keep], tolerance = 1e-10)


  r_full <- ped2com(hazard,
                    component = "additive", sparse = TRUE,
                    keep_ids = NULL
  )
  r_sub <- ped2com(hazard,
                   component = "additive", sparse = TRUE,
                   keep_ids = keep
  )

  expect_equal(dim(r_sub), c(length(keep), length(keep)))
  expect_equal(rownames(r_sub), keep)

  # values in the subset must match the corresponding entries of the full matrix
  expect_equal(r_sub, r_full[keep, keep], tolerance = 1e-10)
})


test_that("keep_ids with unknown IDs warns and drops missing entries", {
  data(hazard)
  keep <- c(as.character(hazard$ID[1:3]), "BOGUS_ID")

  expect_warning(
    r_sub <- ped2com(hazard,
                     component = "additive", sparse = FALSE,
                     keep_ids = keep
    ),
    "keep_ids not found"
  )
  expect_equal(nrow(r_sub), 3L)
})

# ── keep_ids: larger pedigree regression tests ────────────────────────────────

test_that("keep_ids subset produces correct relatedness values across inbreeding families", {
  data(inbreeding)

  r_full_nosparse <- ped2com(inbreeding,
                             component = "additive", sparse = FALSE,
                             keep_ids = NULL
  )

  r_full_sparse <- ped2com(inbreeding,
                           component = "additive", sparse = TRUE,
                           keep_ids = NULL
  )
  for (i in unique(inbreeding$famID)) {
    keep <- as.character(sample(inbreeding$ID[inbreeding$famID == i], 6))

    r_sub <- ped2com(inbreeding,
                     component = "additive", sparse = FALSE,
                     keep_ids = keep
    )

    expect_equal(dim(r_sub), c(length(keep), length(keep)))
    expect_equal(rownames(r_sub), keep)
    r_full <- r_full_nosparse
    # values in the subset must match the corresponding entries of the full matrix
    expect_equal(r_sub, r_full[keep, keep], tolerance = 1e-10)

    r_full <- r_full_sparse
    r_sub <- ped2com(inbreeding,
                     component = "additive", sparse = TRUE,
                     keep_ids = keep
    )

    expect_equal(dim(r_sub), c(length(keep), length(keep)))
    expect_equal(rownames(r_sub), keep)

    # values in the subset must match the corresponding entries of the full matrix
    expect_equal(r_sub, r_full[keep, keep], tolerance = 1e-10)
  }
})


test_that("keep_ids subset produces correct relatedness values across ASOIAF families", {
  library(ggpedigree)
  data(ASOIAF)
  df <- ASOIAF |> dplyr::rename(ID = id)

  r_full_sparse <- ped2com(df,
                           component = "additive", sparse = TRUE,
                           keep_ids = NULL,
                           mz_twins = FALSE
  )
  for (i in unique(df$famID)) {
    n_rows <- sum(df$famID == i)
    if (n_rows < 3) {
      next
    }
    keep <- as.character(sample(df$ID[df$famID == i], min(15, n_rows)))


    r_full <- r_full_sparse
    r_sub <- ped2com(df,
                     component = "additive", sparse = TRUE,
                     keep_ids = keep,
                     mz_twins = FALSE
    )

    expect_equal(dim(r_sub), c(length(keep), length(keep)))
    expect_equal(rownames(r_sub), keep)

    # values in the subset must match the corresponding entries of the full matrix
    expect_equal(as.matrix(r_sub), as.matrix(r_full[keep, keep]),
                 tolerance = 1e-10, info = paste("Family", i)
    )

    # entirely random subset of IDs across the whole dataset (not just within family)
    keep <- as.character(sample(df$ID, 15))


    r_full <- r_full_sparse
    r_sub <- ped2com(df,
                     component = "additive", sparse = TRUE,
                     keep_ids = keep,
                     mz_twins = FALSE
    )

    expect_equal(dim(r_sub), c(length(keep), length(keep)))
    expect_equal(rownames(r_sub), keep)

    # values in the subset must match the corresponding entries of the full matrix
    expect_equal(r_sub, r_full[keep, keep], tolerance = 1e-10, info = paste(keep))
  }
})

# ── ram_checkpoint ────────────────────────────────────────────────────────────

test_that("resume loads ram_checkpoint and skips RAM loop when mid-loop files absent", {
  data(hazard)
  save_path <- file.path(tempdir(), "test_ram_checkpoint")
  dir.create(save_path, showWarnings = FALSE)
  on.exit(unlink(save_path, recursive = TRUE))

  # First run: save all checkpoints
  r_full <- ped2com(hazard,
                    component = "additive", sparse = FALSE,
                    saveable = TRUE, resume = FALSE,
                    save_rate_gen = 1, save_path = save_path
  )

  # Remove mid-loop files so only ram_checkpoint (and earlier) remain
  mid_loop_files <- c(
    "r_checkpoint.rds", "gen_checkpoint.rds",
    "mtSum_checkpoint.rds", "newIsPar_checkpoint.rds",
    "count_checkpoint.rds"
  )
  file.remove(file.path(save_path, mid_loop_files))

  expect_true(file.exists(file.path(save_path, "ram_checkpoint.rds")))
  expect_false(file.exists(file.path(save_path, "r_checkpoint.rds")))

  # Second run: should load ram_checkpoint, skip loop, and produce same result
  r_resumed <- ped2com(hazard,
                       component = "additive", sparse = FALSE,
                       saveable = FALSE, resume = TRUE,
                       save_path = save_path
  )

  expect_equal(r_full, r_resumed)
})

test_that("ram_checkpoint resume produces identical result to fresh run", {
  data(hazard)
  save_path <- file.path(tempdir(), "test_ram_idempotent")
  dir.create(save_path, showWarnings = FALSE)
  on.exit(unlink(save_path, recursive = TRUE))

  r_fresh <- ped2com(hazard,
                     component = "additive", sparse = FALSE,
                     saveable = TRUE, resume = FALSE,
                     save_rate_gen = 1, save_path = save_path
  )

  file.remove(file.path(save_path, "r_checkpoint.rds"))
  file.remove(file.path(save_path, "tcrossprod_checkpoint.rds"))

  r_resumed <- ped2com(hazard,
                       component = "additive", sparse = FALSE,
                       saveable = FALSE, resume = TRUE,
                       save_path = save_path
  )

  expect_equal(r_fresh, r_resumed, tolerance = 1e-10)
})
