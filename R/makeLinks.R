#' Convert Sparse Relationship Matrices to Kinship Links
#'
#' This function processes one or more sparse relationship components (additive, mitochondrial,
#' and common nuclear) and converts them into kinship link pairs. The resulting related pairs are
#' either returned as a data frame or written to disk in CSV format.
#'
#' @param rel_pairs_file File path to write related pairs to (CSV format).
#' @param add_matrix Matrix of additive genetic relatedness coefficients, e.g. from
#'   \code{\link{ped2add}}. Written as \code{addRel}.
#' @param mit_matrix Matrix of mitochondrial relatedness coefficients, e.g. from
#'   \code{\link{ped2mit}}. Written as \code{mitRel}.
#' @param mt_matrix Matrix of mitochondrial relatedness coefficients, e.g. from
#'   \code{\link{ped2mit}}. Written as \code{mitRel}.
#' @param cn_matrix Matrix of common nuclear relatedness coefficients, e.g. from
#'   \code{\link{ped2cn}}. Written as \code{cnuRel}.
#' @param gen_vector Named numeric vector of generations from \code{\link{ped2gen}}. Matched to
#'   the matrix IDs by name and attached as \code{gen_k1} and \code{gen_k2}; \code{ped} is not
#'   needed. To attach a generation column already in \code{ped}, use \code{extra_vars} instead.
#' @param write_buffer_size Number of related pairs to write to disk at a time.
#' @param gc Logical. If TRUE, performs garbage collection via \code{\link{gc}} to free memory.
#' @param write_to_disk Logical. If TRUE, writes the related pairs to disk; if FALSE, returns a data frame.
#' @param verbose Logical. If TRUE, prints progress messages.
#' @param update_rate Numeric. Frequency (in iterations) at which progress messages are printed.
#' @param legacy Logical. If TRUE, uses the legacy branch of the function.
#' @param outcome_name Character string representing the outcome name (used in file naming).
#' @param drop_upper_triangular Logical. If TRUE, drops the upper triangular portion of the matrix.
#' @param include_all_links Logical. If TRUE and only one relationship matrix is supplied,
#'   includes every pair in the output, not only pairs with a non-zero value.
#' @param ped Optional pedigree data frame. Required when any of \code{famID}, \code{momID},
#'   \code{dadID}, \code{matID}, \code{patID}, or \code{extra_vars} is supplied.
#' @param personID Character. Name of the column in \code{ped} for the person ID variable.
#'   Matched against the dimnames of the relationship matrices.
#' @param famID Character. Name of the family ID column in \code{ped} to attach to each link
#'   as \code{famID_k1} and \code{famID_k2}. If NULL (default), not attached.
#' @param momID Character. Name of the mother ID column in \code{ped} to attach to each link.
#'   If NULL (default), not attached.
#' @param dadID Character. Name of the father ID column in \code{ped} to attach to each link.
#'   If NULL (default), not attached.
#' @param matID Character. Name of the maternal line ID column in \code{ped} (see
#'   \code{\link{ped2maternal}}) to attach to each link. If NULL (default), not attached.
#' @param patID Character. Name of the paternal line ID column in \code{ped} (see
#'   \code{\link{ped2paternal}}) to attach to each link. If NULL (default), not attached.
#' @param extra_vars Character vector of any additional column names in \code{ped} to attach
#'   to each link. Each variable \code{x} is added as \code{x_k1} (value for \code{ID1}) and
#'   \code{x_k2} (value for \code{ID2}).
#' @param ... Additional arguments to be passed to \code{\link{com2links}}
#' @param ad_ped_matrix Deprecated. Use \code{add_matrix}.
#' @param mit_ped_matrix Deprecated. Use \code{mit_matrix}.
#' @param mt_ped_matrix Deprecated. Use \code{mit_matrix}.
#' @param cn_ped_matrix Deprecated. Use \code{cn_matrix}.
#' @param writetodisk Deprecated. Use \code{write_to_disk}.
#' @param include_all_links_1ped Deprecated. Use \code{include_all_links}.
#'
#' @return A data frame of related pairs if \code{write_to_disk} is FALSE; otherwise, writes the results to disk.
#'
#' @details Use only one source for \code{gen}. With \code{gen_vector}, keep the ID
#' names even if you reorder the vector. Missing IDs trigger a warning and
#' receive \code{NA}. The columns \code{gen_k1} and \code{gen_k2} correspond
#' to \code{ID1} and \code{ID2}, respectively.
#'
#' @examples
#' data(hazard)
#' add <- ped2add(hazard, sparse = TRUE)
#' gen <- ped2gen(hazard)
#' links <- com2links(
#'   add_matrix = add, gen_vector = gen, write_to_disk = FALSE
#' )
#' head(links[, c("ID1", "ID2", "gen_k1", "gen_k2")])
#'
#' # Alternatively, attach a column already present in the pedigree.
#' ped <- hazard
#' ped$gen <- unname(gen[as.character(ped$ID)])
#' links_from_ped <- com2links(
#'   add_matrix = add, ped = ped, extra_vars = "gen", write_to_disk = FALSE
#' )
#' @export com2links

com2links <- function(
  rel_pairs_file = "dataRelatedPairs.csv",
  add_matrix = NULL,
  mit_matrix = mt_matrix,
  mt_matrix = NULL, # Deprecated but needed for backwards compatibility
  cn_matrix = NULL,
  gen_vector = NULL,
  #  pat_ped_matrix = NULL,
  #  mat_ped_matrix = NULL,
  #  mapa_id_file = "data_mapaID.csv",
  write_buffer_size = 1000,
  update_rate = 1000,
  gc = TRUE,
  write_to_disk = TRUE,
  verbose = FALSE,
  legacy = FALSE,
  outcome_name = "data",
  drop_upper_triangular = TRUE,
  include_all_links = FALSE,
  ped = NULL,
  personID = "ID",
  famID = NULL,
  momID = NULL,
  dadID = NULL,
  matID = NULL,
  patID = NULL,
  extra_vars = NULL,
  ...,
  ad_ped_matrix = NULL,
  mit_ped_matrix = NULL,
  mt_ped_matrix = NULL,
  cn_ped_matrix = NULL,
  writetodisk = NULL,
  include_all_links_1ped = NULL
) {
  # --- Deprecated argument names (kept for backwards compatibility) ---
  if (!is.null(mit_ped_matrix) || !is.null(mt_ped_matrix)) {
    old_name <- if (!is.null(mit_ped_matrix)) "mit_ped_matrix" else "mt_ped_matrix"
    mit_matrix <- .resolve_deprecated_arg(
      new_value = mit_matrix, new_supplied = !missing(mit_matrix),
      old_value = if (!is.null(mit_ped_matrix)) mit_ped_matrix else mt_ped_matrix,
      old_name = old_name, new_name = "mit_matrix"
    )
  }
  if (!is.null(ad_ped_matrix)) {
    add_matrix <- .resolve_deprecated_arg(add_matrix, !missing(add_matrix), ad_ped_matrix, "ad_ped_matrix", "add_matrix")
  }
  if (!is.null(cn_ped_matrix)) {
    cn_matrix <- .resolve_deprecated_arg(cn_matrix, !missing(cn_matrix), cn_ped_matrix, "cn_ped_matrix", "cn_matrix")
  }
  if (!is.null(writetodisk)) {
    write_to_disk <- .resolve_deprecated_arg(write_to_disk, !missing(write_to_disk), writetodisk, "writetodisk", "write_to_disk")
  }
  if (!is.null(include_all_links_1ped)) {
    include_all_links <- .resolve_deprecated_arg(
      include_all_links, !missing(include_all_links), include_all_links_1ped,
      "include_all_links_1ped", "include_all_links"
    )
  }

  # --- Input Validations and Preprocessing ---

  # Ensure that at least one relationship matrix is provided.
  if (is.null(add_matrix) && is.null(mit_matrix) && is.null(cn_matrix)) {
    stop("At least one of 'add_matrix', 'mit_matrix', or 'cn_matrix' must be provided.")
  }
  # Validate and convert add_matrix to a sparse dgCMatrix if provided.
  if (!is.null(add_matrix)) {
    add_matrix <- validate_and_convert_matrix(
      mat = add_matrix,
      name = "add_matrix"
    )
  }

  # Validate and convert cn_matrix to a sparse dgCMatrix if provided.
  if (!is.null(cn_matrix)) {
    cn_matrix <- validate_and_convert_matrix(
      mat = cn_matrix,
      name = "cn_matrix",
      ensure_symmetric = TRUE
    )
  }

  # Validate and process mit_matrix: convert and ensure binary values.
  if (!is.null(mit_matrix)) {
    mit_matrix <- validate_and_convert_matrix(
      mat = mit_matrix,
      name = "mit_matrix", force_binary = TRUE,
      ensure_symmetric = TRUE
    )
  }

  # --- Build IDs and Prepare Matrix Pointers ---

  # Extract individual IDs from the first available matrix.
  ids <- NULL
  # Find the smallest matrix by ncol (avoids extracting IDs from large matrices).
  mat_refs <- list()
  if (!is.null(add_matrix)) mat_refs[["ad"]] <- ncol(add_matrix)
  if (!is.null(mit_matrix)) mat_refs[["mt"]] <- ncol(mit_matrix)
  if (!is.null(cn_matrix)) mat_refs[["cn"]] <- ncol(cn_matrix)

  if (length(mat_refs) == 0L) {
    stop("At least one relationship matrix must be provided.")
  }

  smallest <- names(which.min(unlist(mat_refs)))
  guide_mat <- switch(smallest,
    ad = add_matrix,
    mt = mit_matrix,
    cn = cn_matrix
  )

  # Extract IDs only from the smallest matrix.
  guide_ids <- dimnames(guide_mat)[[1]]

  if (is.null(guide_ids) || length(guide_ids) == 0L) {
    stop("Could not extract IDs from the smallest matrix.")
  }
  ids <- suppressWarnings(as.numeric(guide_ids))
  if (anyNA(ids)) {
    warning(
      "Matrix dimnames used as IDs should be strictly numeric for 'com2links()'. Found non-numeric or non-coercible IDs in the smallest matrix."
    )
  }
  nc <- length(ids)

  # --- Build pedigree variable lookup (aligned to ids) ---
  link_vars <- unique(c(famID, momID, dadID, matID, patID, extra_vars))
  if (!is.null(gen_vector)) {
    if (!is.numeric(gen_vector) || is.null(names(gen_vector))) {
      stop("'gen_vector' must be the named numeric vector returned by ped2gen().")
    }
    if ("gen" %in% link_vars) {
      stop("Supply generation through either 'gen_vector' or a 'gen' column in extra_vars, not both.")
    }
  }

  ped_lookup <- .build_ped_lookup(
    ped = ped,
    personID = personID,
    link_vars = link_vars,
    ids = guide_ids
  )

  # ped2gen() output is matched to the matrix IDs by name, not position.
  if (!is.null(gen_vector)) {
    gen_aligned <- unname(gen_vector[guide_ids])
    if (anyNA(gen_aligned)) {
      warning(
        sum(is.na(gen_aligned)), " ID(s) in the relationship matrices were not found in ",
        "names(gen_vector); their generation will be NA."
      )
    }
    ped_lookup <- c(ped_lookup, list(gen = gen_aligned))
  }

  # Subset only the larger matrices to match the smallest matrix's IDs and ordering.
  if (!is.null(add_matrix) && ncol(add_matrix) > nc) {
    if (verbose) message("Subsetting add_matrix from ", ncol(add_matrix), " to ", nc, " IDs.")
    add_matrix <- add_matrix[guide_ids, guide_ids, drop = FALSE]
  }
  if (!is.null(mit_matrix) && ncol(mit_matrix) > nc) {
    if (verbose) message("Subsetting mit_matrix from ", ncol(mit_matrix), " to ", nc, " IDs.")
    mit_matrix <- mit_matrix[guide_ids, guide_ids, drop = FALSE]
  }
  if (!is.null(cn_matrix) && ncol(cn_matrix) > nc) {
    if (verbose) message("Subsetting cn_matrix from ", ncol(cn_matrix), " to ", nc, " IDs.")
    cn_matrix <- cn_matrix[guide_ids, guide_ids, drop = FALSE]
  }


  # --- matrix_case construction and switch dispatch ---
  matrix_case <- paste(sort(c(
    if (!is.null(add_matrix)) "ad" else NULL,
    if (!is.null(mit_matrix)) "mt" else NULL,
    if (!is.null(cn_matrix)) "cn" else NULL
  )), collapse = "-")

  if (verbose == TRUE) {
    print(matrix_case)
  }

  switch(matrix_case,
    "ad" = process_one(
      matrix = add_matrix,
      rel_name = "addRel",
      ids = ids,
      nc = nc,
      rel_pairs_file = rel_pairs_file,
      writetodisk = write_to_disk,
      write_buffer_size = write_buffer_size,
      drop_upper_triangular = drop_upper_triangular,
      update_rate = update_rate,
      verbose = verbose,
      gc = gc,
      ped_lookup = ped_lookup,
      include_all_links = include_all_links,
      ...
    ),
    "mt" = process_one(
      matrix = mit_matrix,
      rel_name = "mitRel",
      ids = ids,
      nc = nc,
      rel_pairs_file = rel_pairs_file,
      writetodisk = write_to_disk,
      write_buffer_size = write_buffer_size,
      drop_upper_triangular = drop_upper_triangular,
      update_rate = update_rate,
      verbose = verbose,
      gc = gc,
      ped_lookup = ped_lookup,
      include_all_links = include_all_links,
      ...
    ),
    "cn" = process_one(
      matrix = cn_matrix,
      rel_name = "cnuRel",
      ids = ids,
      nc = nc,
      rel_pairs_file = rel_pairs_file,
      writetodisk = write_to_disk,
      write_buffer_size = write_buffer_size,
      drop_upper_triangular = drop_upper_triangular,
      update_rate = update_rate,
      verbose = verbose,
      gc = gc,
      ped_lookup = ped_lookup,
      include_all_links = include_all_links,
      ...
    ),
    "ad-mt" = process_two(
      matrix1 = add_matrix,
      name1 = "addRel",
      matrix2 = mit_matrix,
      name2 = "mitRel",
      ids = ids,
      nc = nc,
      rel_pairs_file = rel_pairs_file,
      writetodisk = write_to_disk,
      write_buffer_size = write_buffer_size,
      drop_upper_triangular = drop_upper_triangular,
      update_rate = update_rate,
      verbose = verbose,
      gc = gc,
      ped_lookup = ped_lookup,
      ...
    ),
    "ad-cn" = process_two(
      matrix1 = add_matrix,
      name1 = "addRel",
      matrix2 = cn_matrix,
      name2 = "cnuRel",
      ids = ids,
      nc = nc,
      rel_pairs_file = rel_pairs_file,
      writetodisk = write_to_disk,
      write_buffer_size = write_buffer_size,
      drop_upper_triangular = drop_upper_triangular,
      update_rate = update_rate,
      verbose = verbose,
      gc = gc,
      ped_lookup = ped_lookup,
      ...
    ),
    "cn-mt" = process_two(
      matrix1 = cn_matrix,
      name1 = "cnuRel",
      matrix2 = mit_matrix,
      name2 = "mitRel",
      ids = ids,
      nc = nc,
      rel_pairs_file = rel_pairs_file,
      writetodisk = write_to_disk,
      write_buffer_size = write_buffer_size,
      drop_upper_triangular = drop_upper_triangular,
      update_rate = update_rate,
      verbose = verbose,
      gc = gc,
      ped_lookup = ped_lookup,
      ...
    ),
    "ad-cn-mt" = process_all_three(
      mat1 = add_matrix,
      name1 = "addRel",
      mat2 = mit_matrix,
      name2 = "mitRel",
      mat3 = cn_matrix,
      name3 = "cnuRel",
      ids = ids,
      nc = nc,
      rel_pairs_file = rel_pairs_file,
      writetodisk = write_to_disk,
      write_buffer_size = write_buffer_size,
      drop_upper_triangular = drop_upper_triangular,
      update_rate = update_rate,
      verbose = verbose,
      gc = gc,
      ped_lookup = ped_lookup,
      ...
    ),
    stop("Unsupported matrix combination")
  )
}
#' Convert Sparse Relationship Matrices to Kinship Links for one Matrix
#' @inheritParams com2links
#' @param include_all_links Logical. If TRUE, all links are included in the output.
#' @param writetodisk Logical. If TRUE, writes the related pairs to disk; if FALSE, returns a data frame.
#' @param ped_lookup Named list of pedigree variables aligned to \code{ids}, from
#'   \code{.build_ped_lookup()}. NULL to attach nothing.
#' @keywords internal


process_one <- function(matrix, rel_name, ids, nc, rel_pairs_file, writetodisk,
                        write_buffer_size, drop_upper_triangular, update_rate, verbose, gc,
                        include_all_links = TRUE, ped_lookup = NULL, ...) {
  if (include_all_links == FALSE) {
    # Extract pointers and indices from the matrix.
    newColPos <- matrix@p + 1L
    iss <- matrix@i + 1L
    x <- matrix@x

    # Initialize the related pairs file with headers.
    df_relpairs <- initialize_empty_df(relNames = rel_name)

    if (writetodisk == TRUE) {
      utils::write.table(
        .attach_ped_vars(df_relpairs, ped_lookup, ids),
        file = rel_pairs_file, sep = ",", append = FALSE, row.names = FALSE
      )

      # Prepare an empty buffer for batching writes.
      write_buffer <- list()
      remove(df_relpairs)
    }

    # Process each column in the matrix.
    for (j in 1L:nc) {
      ID2 <- ids[j]

      # Extract column indices
      ncp <- newColPos[j]
      ncpp <- newColPos[j + 1L]
      cond <- ncp < ncpp
      if (cond) {
        vv <- ncp:(ncpp - 1L)
        issvv <- iss[vv]
      }

      # Create a unique set of row indices.
      u <- sort(issvv)

      # If any relationships exist for this individual, build the related pairs.
      if (cond) {
        # Create a data frame with unique pairs.
        ID1 <- ids[u]
        tds <- data.frame(ID1 = ID1, ID2 = ID2)
        tds[[rel_name]] <- 0
        if (cond) {
          tds[u %in% issvv, rel_name] <- x[vv]
        }
        if (drop_upper_triangular == TRUE) {
          tds <- tds[tds$ID1 <= tds$ID2, ] # or < if you want strictly lower triangle
        }

        # Write the batch to disk or accumulate in the data frame.
        if (nrow(tds) > 0) {
          if (writetodisk == TRUE) {
            write_buffer[[length(write_buffer) + 1]] <- tds

            if (length(write_buffer) >= write_buffer_size) { # Write in batches
              utils::write.table(.attach_ped_vars(do.call(rbind, write_buffer), ped_lookup, ids),
                file = rel_pairs_file,
                row.names = FALSE, col.names = FALSE, append = TRUE, sep = ","
              )
              write_buffer <- list()
            }
          } else {
            df_relpairs <- rbind(df_relpairs, tds)
          }
        }
      }
      if (verbose && (j %% update_rate == 0L)) {
        cat("Done with", j, "of", nc, "\n")
      }
    }
    # If not writing to disk, return the accumulated data frame.
    if (writetodisk == FALSE) {
      return(.attach_ped_vars(df_relpairs, ped_lookup, ids))
    } else {
      # Write any remaining buffered rows.
      if (length(write_buffer) > 0) {
        utils::write.table(.attach_ped_vars(do.call(rbind, write_buffer), ped_lookup, ids),
          file = rel_pairs_file,
          row.names = FALSE, col.names = FALSE, append = TRUE, sep = ","
        )
      } else {
        if (verbose) cat("No related pairs to write.\n")
      }
    }
    if (gc == TRUE) {
      remove(newColPos, iss, x)
    }
  } else {
    matrix2 <- matrix(rep(1, length(ids)^2),
      nrow = length(ids),
      dimnames = list(ids, ids)
    )
    process_two(
      matrix2 = matrix, name2 = rel_name,
      matrix1 = methods::as(matrix2, "CsparseMatrix"),
      name1 = "phantom",
      ids = ids,
      nc = nc,
      rel_pairs_file = rel_pairs_file,
      writetodisk = writetodisk,
      write_buffer_size = write_buffer_size,
      drop_upper_triangular = drop_upper_triangular,
      update_rate = update_rate,
      verbose = verbose,
      gc = gc,
      ped_lookup = ped_lookup
    )
  }
}

process_all_three <- function(
  mat1, name1,
  mat2, name2,
  mat3, name3,
  ids, nc,
  rel_pairs_file,
  writetodisk,
  write_buffer_size,
  drop_upper_triangular,
  update_rate,
  verbose,
  gc,
  ped_lookup = NULL,
  ...
) {
  # Extract matrix slots
  p1 <- mat1@p + 1L
  i1 <- mat1@i + 1L
  x1 <- mat1@x
  p2 <- mat2@p + 1L
  i2 <- mat2@i + 1L
  x2 <- mat2@x
  p3 <- mat3@p + 1L
  i3 <- mat3@i + 1L
  x3 <- mat3@x

  relNames <- c(name1, name2, name3)
  df_relpairs <- initialize_empty_df(relNames)

  if (writetodisk) {
    utils::write.table(.attach_ped_vars(df_relpairs, ped_lookup, ids), file = rel_pairs_file, sep = ",", append = FALSE, row.names = FALSE)
    write_buffer <- list()
    rm(df_relpairs)
  }

  for (j in seq_len(nc)) {
    ID2 <- ids[j]

    # Get index spans
    v1 <- if (p1[j] < p1[j + 1L]) {
      idx <- p1[j]:(p1[j + 1L] - 1L)
      list(i = i1[idx], x = x1[idx])
    } else {
      NULL
    }
    v2 <- if (p2[j] < p2[j + 1L]) {
      idx <- p2[j]:(p2[j + 1L] - 1L)
      list(i = i2[idx], x = x2[idx])
    } else {
      NULL
    }
    v3 <- if (p3[j] < p3[j + 1L]) {
      idx <- p3[j]:(p3[j + 1L] - 1L)
      list(i = i3[idx], x = x3[idx])
    } else {
      NULL
    }

    # Union of index positions
    u <- sort(unique(c(
      if (!is.null(v1)) v1$i else NULL,
      if (!is.null(v2)) v2$i else NULL,
      if (!is.null(v3)) v3$i else NULL
    )))
    if (length(u) > 0) {
      ID1 <- ids[u]
      tds <- data.frame(ID1 = ID1, ID2 = ID2)
      tds[[name1]] <- if (!is.null(v1)) {
        idx <- match(u, v1$i)
        ifelse(is.na(idx), 0, v1$x[idx])
      } else {
        0
      }
      tds[[name2]] <- if (!is.null(v2)) {
        idx <- match(u, v2$i)
        ifelse(is.na(idx), 0, v2$x[idx])
      } else {
        0
      }
      tds[[name3]] <- if (!is.null(v3)) {
        idx <- match(u, v3$i)
        ifelse(is.na(idx), 0, v3$x[idx])
      } else {
        0
      }
      #   tds[[name1]] <- if (!is.null(v1)) ifelse(u %in% v1$i, v1$x[match(u, v1$i)], 0) else 0
      #   tds[[name2]] <- if (!is.null(v2)) ifelse(u %in% v2$i, v2$x[match(u, v2$i)], 0) else 0
      #   tds[[name3]] <- if (!is.null(v3)) ifelse(u %in% v3$i, v3$x[match(u, v3$i)], 0) else 0


      if (drop_upper_triangular) {
        tds <- tds[tds$ID1 <= tds$ID2, ]
      }

      if (nrow(tds) > 0) {
        if (writetodisk) {
          write_buffer[[length(write_buffer) + 1L]] <- tds
          if (length(write_buffer) >= write_buffer_size) {
            utils::write.table(.attach_ped_vars(data.table::rbindlist(write_buffer), ped_lookup, ids),
              file = rel_pairs_file, row.names = FALSE,
              col.names = FALSE, append = TRUE, sep = ","
            )
            write_buffer <- list()
          }
        } else {
          df_relpairs <- rbind(df_relpairs, tds)
        }
      }
    }

    if (verbose && (j %% update_rate == 0L)) {
      cat("Done with", j, "of", nc, "\n")
    }
  }

  if (!writetodisk) {
    return(.attach_ped_vars(df_relpairs, ped_lookup, ids))
  } else if (length(write_buffer) > 0) {
    utils::write.table(.attach_ped_vars(do.call(rbind, write_buffer), ped_lookup, ids),
      file = rel_pairs_file, row.names = FALSE,
      col.names = FALSE, append = TRUE, sep = ","
    )
  }

  invisible(NULL)
}

process_two <- function(
  matrix1, name1,
  matrix2, name2,
  ids, nc,
  rel_pairs_file,
  writetodisk,
  write_buffer_size,
  drop_upper_triangular,
  update_rate,
  verbose,
  gc,
  ped_lookup = NULL,
  ...
) {
  # Extract internal slots
  p1 <- matrix1@p + 1L
  i1 <- matrix1@i + 1L
  x1 <- matrix1@x
  p2 <- matrix2@p + 1L
  i2 <- matrix2@i + 1L
  x2 <- matrix2@x

  relNames <- c(name1, name2)
  df_relpairs <- initialize_empty_df(relNames)

  if (writetodisk) {
    utils::write.table(.attach_ped_vars(df_relpairs, ped_lookup, ids), file = rel_pairs_file, sep = ",", append = FALSE, row.names = FALSE)
    write_buffer <- list()
    rm(df_relpairs)
  }

  for (j in seq_len(nc)) {
    ID2 <- ids[j]

    # Get index/value slices
    v1 <- if (p1[j] < p1[j + 1L]) {
      idx <- p1[j]:(p1[j + 1L] - 1L)
      list(i = i1[idx], x = x1[idx])
    } else {
      NULL
    }
    v2 <- if (p2[j] < p2[j + 1L]) {
      idx <- p2[j]:(p2[j + 1L] - 1L)
      list(i = i2[idx], x = x2[idx])
    } else {
      NULL
    }

    # Union of indices from both matrices
    u <- sort(unique(c(
      if (!is.null(v1)) v1$i else NULL,
      if (!is.null(v2)) v2$i else NULL
    )))

    if (length(u) > 0) {
      ID1 <- ids[u]
      tds <- data.frame(ID1 = ID1, ID2 = ID2)
      tds[[name1]] <- if (!is.null(v1)) {
        idx <- match(u, v1$i)
        ifelse(is.na(idx), 0, v1$x[idx])
      } else {
        0
      }
      tds[[name2]] <- if (!is.null(v2)) {
        idx <- match(u, v2$i)
        ifelse(is.na(idx), 0, v2$x[idx])
      } else {
        0
      }
      #  tds[[name1]] <- if (!is.null(v1)) ifelse(u %in% v1$i, v1$x[match(u, v1$i)], 0) else 0
      #  tds[[name2]] <- if (!is.null(v2)) ifelse(u %in% v2$i, v2$x[match(u, v2$i)], 0) else 0


      if (drop_upper_triangular) {
        tds <- tds[tds$ID1 <= tds$ID2, ]
      }

      if (nrow(tds) > 0) {
        if (writetodisk) {
          write_buffer[[length(write_buffer) + 1L]] <- tds
          if (length(write_buffer) >= write_buffer_size) {
            utils::write.table(.attach_ped_vars(do.call(rbind, write_buffer), ped_lookup, ids),
              file = rel_pairs_file, row.names = FALSE,
              col.names = FALSE, append = TRUE, sep = ","
            )
            write_buffer <- list()
          }
        } else {
          df_relpairs <- rbind(df_relpairs, tds)
        }
      }
    }

    if (verbose && (j %% update_rate == 0L)) {
      cat("Done with", j, "of", nc, "\n")
    }
  }

  if (!writetodisk) {
    return(.attach_ped_vars(df_relpairs, ped_lookup, ids))
  } else if (length(write_buffer) > 0) {
    utils::write.table(.attach_ped_vars(do.call(rbind, write_buffer), ped_lookup, ids),
      file = rel_pairs_file, row.names = FALSE,
      col.names = FALSE, append = TRUE, sep = ","
    )
  }

  invisible(NULL)
}


#' @title validate_and_convert_matrix
#' @description
#' This function validates and converts a matrix to a specific format.
#'
#' @param mat The matrix to be validated and converted.
#' @param name The name of the matrix for error messages.
#' @param ensure_symmetric Logical indicating whether to ensure the matrix is symmetric.
#' @param force_binary Logical indicating whether to force the matrix to be binary.
#'
#' @return The validated and converted matrix.
validate_and_convert_matrix <- function(mat, name, ensure_symmetric = FALSE, force_binary = FALSE) {
  if (!inherits(mat, c(
    "matrix", "dgCMatrix", "dsCMatrix", "generalMatrix",
    "symmetricMatrix", "triangularMatrix", "dsyMatrix", "dspMatrix", "dsyMatrix", "CsparseMatrix"
  ))) {
    stop(paste0("The '", name, "' must be a matrix or generalMatrix"))
  }
  if (!inherits(mat, "generalMatrix")) {
    mat <- methods::as(mat, if (ensure_symmetric) "symmetricMatrix" else "generalMatrix")
  }
  if (force_binary) {
    mat@x[mat@x > 0] <- 1
  }
  return(mat)
}

#' @title initialize_empty_df
#' @description
#' This function initializes an empty data frame with specified column names.
#'
#' @param relNames A vector of column names to be included in the data frame.
#'
#' @return An empty data frame with specified column names.
#' @keywords internal

initialize_empty_df <- function(relNames) {
  df <- data.frame(ID1 = numeric(0), ID2 = numeric(0))
  for (r in relNames) {
    df[[r]] <- numeric(0)
  }
  return(df)
}

#' Resolve a deprecated com2links() argument name
#'
#' @param new_value Value of the new argument.
#' @param new_supplied Logical. Whether the caller supplied the new argument explicitly.
#' @param old_value Value of the deprecated argument (non-NULL).
#' @param old_name,new_name Argument names, for the messages.
#'
#' @return The value to use for the new argument.
#' @keywords internal
.resolve_deprecated_arg <- function(new_value, new_supplied, old_value, old_name, new_name) {
  if (new_supplied) {
    stop("Supply only one of '", new_name, "' and its deprecated alias '", old_name, "'.", call. = FALSE)
  }
  warning(
    "The '", old_name, "' argument of 'com2links()' is deprecated. Please use '", new_name, "' instead.",
    call. = FALSE
  )
  old_value
}

#' Build a lookup of pedigree variables aligned to matrix IDs
#'
#' @param ped A pedigree data frame.
#' @param personID Character. Name of the person ID column in \code{ped}.
#' @param link_vars Character vector of column names in \code{ped} to look up.
#' @param ids Character vector of matrix dimnames, in matrix column order.
#'
#' @return NULL if \code{link_vars} is empty; otherwise a named list with one vector per
#'   variable, where element \code{k} is the value for \code{ids[k]}.
#' @keywords internal
.build_ped_lookup <- function(ped, personID, link_vars, ids) {
  if (length(link_vars) == 0L) {
    return(NULL)
  }
  if (is.null(ped)) {
    stop("'ped' must be provided when famID, momID, dadID, matID, patID, or extra_vars are set.")
  }
  if (!personID %in% names(ped)) {
    stop("personID '", personID, "' is not a column in ped.")
  }
  missing_vars <- setdiff(link_vars, names(ped))
  if (length(missing_vars) > 0L) {
    stop("The following variables are not columns in ped: ", paste(missing_vars, collapse = ", "))
  }

  row_idx <- match(ids, as.character(ped[[personID]]))
  if (anyNA(row_idx)) {
    warning(
      sum(is.na(row_idx)), " ID(s) in the relationship matrices were not found in ped; ",
      "their pedigree variables will be NA."
    )
  }

  lookup <- lapply(link_vars, function(v) ped[[v]][row_idx])
  names(lookup) <- link_vars
  lookup
}

#' Attach pedigree variables to a batch of kinship links
#'
#' Called once per write-buffer flush (or once on the final in-memory result), not per
#' matrix column, so the per-column loop in \code{com2links()} is unchanged.
#'
#' @param df Data frame (or data.table) of links with \code{ID1} and \code{ID2} columns.
#' @param ped_lookup Named list from \code{.build_ped_lookup()}, or NULL to return \code{df} unchanged.
#' @param ids Vector of IDs in matrix column order; \code{ped_lookup} is aligned to it.
#'
#' @return \code{df} with \code{<var>_k1} and \code{<var>_k2} columns added.
#' @keywords internal
.attach_ped_vars <- function(df, ped_lookup, ids) {
  if (is.null(ped_lookup)) {
    return(df)
  }
  df <- as.data.frame(df)
  pos1 <- match(df$ID1, ids)
  pos2 <- match(df$ID2, ids)
  for (v in names(ped_lookup)) {
    df[[paste0(v, "_k1")]] <- ped_lookup[[v]][pos1]
    df[[paste0(v, "_k2")]] <- ped_lookup[[v]][pos2]
  }
  df
}
