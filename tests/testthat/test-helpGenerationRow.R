# Tests for the helpers in R/helpGenerationRow.R, used by
# ped2com(component = "generation row").
#
# The helpers work on integer positions: child[k] is a child of parent[k].

# Parent-child edge list (positions) for a pedigree with ID, momID, dadID
ped_edges <- function(ped) {
  kid <- c(seq_len(nrow(ped)), seq_len(nrow(ped)))
  par <- match(c(ped$momID, ped$dadID), ped$ID)
  keep <- !is.na(par)
  list(child = kid[keep], parent = par[keep], nr = nrow(ped))
}

# A + B -> C, D. C + E -> F. D + G -> H. Uncle D + niece F -> I. H + I -> J.
#   positions:     A=1 B=2 C=3 D=4 E=5 F=6 G=7 H=8 I=9 J=10
helper_ped_10 <- data.frame(
  ID = 1:10,
  momID = c(NA, NA, 2, 2, NA, 5, NA, 7, 6, 9),
  dadID = c(NA, NA, 1, 1, NA, 3, NA, 4, 4, 8)
)
e10 <- ped_edges(helper_ped_10)

# Founders 1 + 2 -> child 3
trio <- list(child = c(3L, 3L), parent = c(1L, 2L), nr = 3L)

# ── .lines_below ─────────────────────────────────────────────────────────────

test_that(".lines_below counts the longest line of descendants", {
  below <- .lines_below(child = e10$child, parent = e10$parent, nr = e10$nr)
  #          A  B  C  D  E  F  G  H  I  J
  expect_equal(below, c(4L, 4L, 3L, 2L, 3L, 2L, 2L, 1L, 1L, 0L))
})

test_that(".lines_below gives 0 to everyone when there are no children", {
  expect_equal(.lines_below(child = integer(), parent = integer(), nr = 3L), c(0L, 0L, 0L))
  expect_equal(.lines_below(child = trio$child, parent = trio$parent, nr = trio$nr), c(1L, 1L, 0L))
})

# ── .tree_rank ───────────────────────────────────────────────────────────────

test_that(".tree_rank renumbers by longest line below, then number of children", {
  rank <- .tree_rank(child = e10$child, parent = e10$parent, nr = e10$nr)
  expect_setequal(rank, seq_len(e10$nr))
  # A, B (4 below) first; C, E (3 below); D (2 below, 2 children) before F, G
  #          A  B  C  D  E  F  G  H  I   J
  expect_equal(rank, c(1L, 2L, 3L, 5L, 4L, 6L, 7L, 8L, 9L, 10L))
})

test_that(".tree_rank puts a founder of the deepest line first whatever the input order", {
  withr::with_seed(2024, {
    for (i in 1:10) {
      shuffled <- helper_ped_10[sample(nrow(helper_ped_10)), ]
      e <- ped_edges(shuffled)
      rank <- .tree_rank(child = e$child, parent = e$parent, nr = e$nr)
      first_id <- shuffled$ID[rank == 1L]
      expect_true(first_id %in% c(1L, 2L)) # A or B
    }
  })
})

# ── .edge_index ──────────────────────────────────────────────────────────────

test_that(".edge_index lists each link both ways, grouped by person", {
  edges <- .edge_index(child = trio$child, parent = trio$parent, nr = trio$nr)
  expect_equal(edges$degree, c(1L, 1L, 2L))
  expect_equal(edges$edge_start, c(1L, 2L, 3L))
  expect_equal(edges$edge_end, c(1L, 2L, 4L))
  # 1 -> 3 and 2 -> 3 go down a row; 3 -> 1 and 3 -> 2 go up
  expect_equal(edges$to, c(3L, 3L, 1L, 2L))
  expect_equal(edges$step, c(1L, 1L, -1L, -1L))
})

test_that(".edge_index gives each person exactly their parents and children", {
  edges <- .edge_index(child = e10$child, parent = e10$parent, nr = e10$nr)
  for (i in seq_len(e10$nr)) {
    if (edges$degree[i] == 0L) next
    idx <- edges$edge_start[i]:edges$edge_end[i]
    expect_setequal(edges$to[idx][edges$step[idx] == 1L], e10$child[e10$parent == i])
    expect_setequal(edges$to[idx][edges$step[idx] == -1L], e10$parent[e10$child == i])
  }
})

# ── .place_parentless ────────────────────────────────────────────────────────

test_that(".place_parentless moves founders to just above their highest child", {
  # Founders 1 and 2 placed too high above child 3
  gen <- .place_parentless(
    gen = c(1L, 4L, 5L), child = trio$child, parent = trio$parent, members = 1:3
  )
  expect_equal(gen, c(4L, 4L, 5L))

  # Founder 1 with children in rows 3 and 5 goes above the higher one
  gen <- .place_parentless(
    gen = c(1L, 3L, 5L), child = c(2L, 3L), parent = c(1L, 1L), members = 1:3
  )
  expect_equal(gen, c(2L, 3L, 5L))
})

test_that(".place_parentless only moves members of the family", {
  gen <- .place_parentless(
    gen = c(1L, 1L, 5L), child = trio$child, parent = trio$parent, members = c(1L, 3L)
  )
  expect_equal(gen, c(4L, 1L, 5L))
})

# ── .search_rows ─────────────────────────────────────────────────────────────

test_that(".search_rows places a trio without a conflict", {
  edges <- .edge_index(child = trio$child, parent = trio$parent, nr = trio$nr)
  found <- .search_rows(edges = edges, child = trio$child, parent = trio$parent, nr = trio$nr)
  expect_equal(found$gen, c(1L, 1L, 2L))
  expect_false(found$has_conflict)
})

test_that(".search_rows starts each family at row 1", {
  # Two separate trios: 1 + 2 -> 3 and 4 + 5 -> 6
  child <- c(3L, 3L, 6L, 6L)
  parent <- c(1L, 2L, 4L, 5L)
  edges <- .edge_index(child = child, parent = parent, nr = 6L)
  found <- .search_rows(edges = edges, child = child, parent = parent, nr = 6L)
  expect_equal(found$gen, c(1L, 1L, 2L, 1L, 1L, 2L))
})

test_that(".search_rows flags a conflict and keeps children below parents", {
  edges <- .edge_index(child = e10$child, parent = e10$parent, nr = e10$nr)
  found <- .search_rows(edges = edges, child = e10$child, parent = e10$parent, nr = e10$nr)
  expect_true(found$has_conflict)
  expect_true(all(found$gen[e10$child] > found$gen[e10$parent]))
})

# ── .generation_row ──────────────────────────────────────────────────────────

test_that(".generation_row names rows by ID", {
  gen <- .generation_row(
    child = trio$child, parent = trio$parent, nr = trio$nr, ids = c("x", "y", "z")
  )
  expect_equal(gen, c(x = 1L, y = 1L, z = 2L))
})

test_that(".generation_row puts everyone in row 1 when there are no parent links", {
  gen <- .generation_row(
    child = integer(), parent = integer(), nr = 3L, ids = c("a", "b", "c")
  )
  expect_equal(gen, c(a = 1L, b = 1L, c = 1L))
})

test_that(".generation_row warns once and gives the uncle-niece rows", {
  n_warn <- 0L
  gen <- withCallingHandlers(
    .generation_row(
      child = e10$child, parent = e10$parent, nr = e10$nr,
      ids = as.character(helper_ped_10$ID)
    ),
    warning = function(w) {
      n_warn <<- n_warn + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_equal(n_warn, 1L)
  #                 A  B  C  D  E  F  G  H  I  J
  expect_equal(unname(gen), c(1L, 1L, 2L, 2L, 2L, 3L, 2L, 3L, 4L, 5L))
})

test_that(".generation_row matches ped2com(component = 'generation row')", {
  via_ped2com <- suppressWarnings(
    ped2com(helper_ped_10, component = "generation row", sparse = FALSE)
  )
  direct <- suppressWarnings(.generation_row(
    child = e10$child, parent = e10$parent, nr = e10$nr,
    ids = as.character(helper_ped_10$ID)
  ))
  expect_equal(direct, via_ped2com[names(direct)])
})
