# Helpers for ped2com(component = "generation row").
#
# ped2com() calls .generation_row(), which runs these steps in order:
#   .lines_below()      longest line of descendants below each person
#   .tree_rank()        renumber people by the shape of the tree
#   .edge_index()       two-way parent-child link list, grouped by person
#   .search_rows()      assign rows family by family
#   .place_parentless() move people with no parents just above their highest child
#
# Every helper works on integer positions 1..nr. `child` and `parent` are the
# parent-child edge list: child[k] is a child of parent[k].

#' Assign pedigree rows for the "generation row" component
#'
#' Runs the steps of the generation row method in order and returns one row
#' per person, in the order of \code{ids}. Warns once if parent-child paths
#' imply different generations for the same person.
#'
#' @param child integer. Child position of each parent-child edge.
#' @param parent integer. Parent position of each parent-child edge.
#' @param nr integer. Number of people.
#' @param ids character. IDs used to name the result, one per person.
#' @return A named integer vector of rows, starting at 1 in each family.
#' @keywords internal
.generation_row <- function(child, parent, nr, ids) {
  gen <- rep.int(NA_integer_, nr)
  names(gen) <- ids

  if (length(child) > 0L) {
    # The search below must not depend on the order of rows in `ped` or on
    # IDs. Renumber people by the shape of the tree instead: the longest
    # line of descendants below them first, then number of children. The
    # first person is then a founder at the top of the deepest line, so the
    # search starts from the main lineage rather than a married-in line.
    rank <- .tree_rank(child = child, parent = parent, nr = nr)
    child <- rank[child]
    parent <- rank[parent]

    edges <- .edge_index(child = child, parent = parent, nr = nr)
    found <- .search_rows(edges = edges, child = child, parent = parent, nr = nr)

    # Back from tree order to the rows of `ped`.
    gen <- stats::setNames(found$gen[rank], ids)

    if (found$has_conflict) {
      warning(
        "Pedigree cannot be assigned to discrete generation rows: ",
        "conflicting parent-child paths imply different generations ",
        "for the same individual.",
        call. = FALSE
      )
    }
  } else {
    gen[] <- 1L
  }

  gen
}

#' Longest line of descendants below each person
#'
#' Counted from the youngest generation up: people with no children get 0,
#' and each parent gets 1 + the longest line below any of their children.
#'
#' @inheritParams .generation_row
#' @return An integer vector of length \code{nr}.
#' @keywords internal
.lines_below <- function(child, parent, nr) {
  below <- integer(nr)
  kids_left <- tabulate(parent, nbins = nr)
  layer <- kids_left == 0L
  done <- layer
  while (any(layer)) {
    e <- layer[child]
    if (!any(e)) {
      break
    }
    p <- parent[e]
    cand <- below[child[e]] + 1L
    o <- order(p, -cand, method = "radix")
    first <- o[!duplicated(p[o])]
    below[p[first]] <- pmax(below[p[first]], cand[first])
    kids_left <- kids_left - tabulate(p, nbins = nr)
    layer <- !done & kids_left == 0L
    done <- done | layer
  }
  below
}

#' Renumber people by the shape of the tree
#'
#' Orders people by the longest line of descendants below them, then by number
#' of children, and returns each person's position in that order. Ties keep
#' their input order.
#'
#' @inheritParams .generation_row
#' @return An integer vector of length \code{nr}: \code{rank[i]} is the new
#'   position of person \code{i}.
#' @keywords internal
.tree_rank <- function(child, parent, nr) {
  below <- .lines_below(child = child, parent = parent, nr = nr)
  tree_order <- order(-below, -tabulate(parent, nbins = nr),
    method = "radix"
  )
  rank <- integer(nr)
  rank[tree_order] <- seq_len(nr)
  rank
}

#' Two-way parent-child link list, grouped by person
#'
#' Each edge is listed in both directions: parent to child with \code{step}
#' +1, and child to parent with \code{step} -1. Links are sorted by person,
#' then by the person at the other end, so person \code{i}'s links are
#' \code{edge_start[i]:edge_end[i]}.
#'
#' @inheritParams .generation_row
#' @return A list with \code{to}, \code{step}, \code{degree},
#'   \code{edge_start} and \code{edge_end}.
#' @keywords internal
.edge_index <- function(child, parent, nr) {
  n_edges <- length(child)

  # Make each pedigree edge traversable in both directions.
  from <- c(parent, child)
  to <- c(child, parent)
  step <- c(
    rep.int(1L, n_edges),
    rep.int(-1L, n_edges)
  )

  # Group incident edges by source row. Radix ordering keeps this close to
  # linear for integer pedigree row indices.
  ord <- order(from, to, method = "radix")
  from <- from[ord]
  to <- to[ord]
  step <- step[ord]

  degree <- tabulate(from, nbins = nr)
  edge_end <- cumsum(degree)
  edge_start <- edge_end - degree + 1L

  list(
    to = to,
    step = step,
    degree = degree,
    edge_start = edge_start,
    edge_end = edge_end
  )
}

#' Assign rows family by family
#'
#' Searches each family from its first person, following links both ways:
#' parent to child is +1 row, child to parent is -1. When parent-child paths
#' disagree, children are pushed below their parents. People with no parents
#' are then placed with \code{.place_parentless()}, and each family is shifted
#' so its top row is 1.
#'
#' @inheritParams .generation_row
#' @param edges list. Output of \code{.edge_index()}.
#' @return A list with \code{gen}, the integer rows, and \code{has_conflict},
#'   TRUE if any parent-child paths disagreed.
#' @keywords internal
.search_rows <- function(edges, child, parent, nr) {
  to <- edges$to
  step <- edges$step
  degree <- edges$degree
  edge_start <- edges$edge_start
  edge_end <- edges$edge_end

  gen <- rep.int(NA_integer_, nr)

  # One reusable queue is enough for every connected component.
  queue <- integer(nr)
  has_conflict <- FALSE

  for (root in seq_len(nr)) {
    if (!is.na(gen[root])) {
      next
    }

    # The absolute starting value is arbitrary. Relative row differences
    # are fixed by the graph; the component is shifted to start at 1 below.
    gen[root] <- 0L
    head <- 1L
    tail <- 1L
    queue[1L] <- root

    while (head <= tail) {
      current <- queue[head]
      head <- head + 1L

      if (degree[current] == 0L) {
        next
      }

      edge_idx <- edge_start[current]:edge_end[current]
      neighbor <- to[edge_idx]
      proposed <- gen[current] + step[edge_idx]

      known <- !is.na(gen[neighbor])

      if (any(known) &&
        any(gen[neighbor[known]] != proposed[known])) {
        # Record the conflict; the warning is issued once after the loop.
        has_conflict <- TRUE

        # Case 1: a child of the current person is placed too high.
        # Push that child down, and re-queue them so their children follow.
        is_kid <- known & step[edge_idx] == 1L
        moved <- is_kid & proposed > gen[neighbor]
        if (any(moved)) {
          gen[neighbor[moved]] <- proposed[moved]
          queue[(tail + 1L):(tail + sum(moved))] <- neighbor[moved]
          tail <- tail + sum(moved)
        }

        # Case 2: a parent of the current person is not above them.
        # Push the current person down instead, and re-queue them.
        is_par <- known & step[edge_idx] == -1L
        too_low <- is_par & gen[neighbor] >= gen[current]
        if (any(too_low)) {
          gen[current] <- max(gen[neighbor[too_low]]) + 1L
          tail <- tail + 1L
          queue[tail] <- current
        }
      }

      new <- !known

      if (any(new)) {
        new_neighbor <- neighbor[new]
        new_gen <- proposed[new]

        # Avoid enqueueing the same row twice if duplicate edges are
        # present in the pedigree.
        keep <- !duplicated(new_neighbor)
        new_neighbor <- new_neighbor[keep]
        new_gen <- new_gen[keep]

        gen[new_neighbor] <- new_gen

        n_new <- length(new_neighbor)
        queue[(tail + 1L):(tail + n_new)] <- new_neighbor
        tail <- tail + n_new
      }
    } # <- the search for this family ends here

    component <- queue[seq_len(tail)] # everyone in this family

    gen <- .place_parentless(
      gen = gen, child = child, parent = parent, members = component
    )

    gen[component] <- gen[component] - min(gen[component]) + 1L
    # shift so top row is 1
  }

  list(gen = gen, has_conflict = has_conflict)
}

#' Place people with no parents just above their highest child
#'
#' People with no parents (founders, married-in spouses) are only constrained
#' by their children, so each one among \code{members} is moved to one row
#' above their highest child.
#'
#' @inheritParams .generation_row
#' @param gen integer. Current rows, one per person.
#' @param members integer. Positions of the people in this family.
#' @return \code{gen}, with the rows of people with no parents updated.
#' @keywords internal
.place_parentless <- function(gen, child, parent, members) {
  # People with no parents (founders, married-in spouses) are only
  # constrained by their children: place them just above their highest child.
  no_par <- members[!(members %in% child)]
  e <- parent %in% no_par
  if (any(e)) {
    top_kid <- tapply(gen[child[e]], parent[e], min)
    gen[as.integer(names(top_kid))] <- as.integer(top_kid) - 1L
  }
  gen
}
