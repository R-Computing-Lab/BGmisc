# Benchmark: how expensive are the generation methods in ped2com()?
#
# Every combination of the values in `factors` is timed on every pedigree in
# `sizes`. To compare something new, add a ped2com() argument to `factors`.
#
# Run from the package root:
#   devtools::load_all(); source("data-raw/benchmark_generation.R")

library(microbenchmark)
library(ggplot2)
library(tidyverse)
devtools::load_all(quiet = TRUE)


## Obversations

## row method only fails when the founder parent doesn't have children (a.k.a. marriage rate not 100%
## number of families seems ot be fine)


# ---- Settings ---------------------------------------------------------------
times <- 10 # repetitions per cell

# Factors to cross. Each name must be a ped2com() argument; each value is a
# level to test. Add or remove lines here. Nothing else needs to change.
factors <- list(
  component = c("generation row"
                ,"generation depth"
           #     , "additive"
                #,"distance"
                ),
  sparse    = c(TRUE, FALSE)
  # adjacency_method = c("direct", "indexed"),
  # transpose_method = c("tcrossprod", "crossprod"),
  # max_gen          = c(Inf, 5)
)

# Arguments held constant for every run (a factor of the same name overrides).
fixed_args <- list(
  adjacency_method = "direct",
  max_gen = Inf,
  saveable = FALSE,
  resume = FALSE
)

# Pedigree sizes to test. Ngen drives depth's iteration count; kpc/n_fam drive N.
sizes <- data.frame(
  label = c("small", "medium", "large", "deep")
#  ,n_fam = rep(1, 4),
  , n_fam = c(2, 5, 10, 2)
  , kpc   = c(3, 4, 4, 2)
  , Ngen  = c(4, 5, 6, 10)
  ,marR = rep(1, 4)
#  ,marR  = c(.7, .7, .7, .8)
)

# How to turn each component's output into one generation number per person,
# for comparison with the simulated `gen` column. Components not listed here
# are timed but not scored.
gen_extractors <- list(
  "generation row"   = function(out) out,
  "generation depth" = function(out) out,
  # distance returns an N x N ancestor-distance matrix (NA = not an ancestor);
  # generation = steps to the furthest ancestor + 1
  "distance" = function(out) {
    m <- as.matrix(out)
    d <- suppressWarnings(apply(m, 1, max, na.rm = TRUE))
    d[!is.finite(d)] <- 0
    stats::setNames(d + 1, rownames(m))
  }
)

# Compare an estimated generation vector to the simulated truth
score_generation <- function(est, truth) {
  diff <- est - truth
  data.frame(
    prop_exact = mean(diff == 0, na.rm = TRUE),
    mean_abs_diff = mean(abs(diff), na.rm = TRUE),
    max_abs_diff = max(abs(diff), na.rm = TRUE),
    n_missing = sum(is.na(est))
  )
}

# ---- Build the design -------------------------------------------------------
grid <- expand.grid(factors, stringsAsFactors = FALSE)
grid$expr <- do.call(paste, c(
  lapply(names(factors), function(f) paste0(f, "=", grid[[f]])),
  sep = " | "
))

# One unevaluated ped2com(ped, ...) call per grid row
exprs <- lapply(seq_len(nrow(grid)), function(i) {
  args <- utils::modifyList(fixed_args, as.list(grid[i, names(factors), drop = FALSE]))
  as.call(c(list(quote(ped2com), ped = quote(ped)), args))
})
names(exprs) <- grid$expr

# ---- Run --------------------------------------------------------------------
results <- list()
accuracy <- list()

for (s in seq_len(nrow(sizes))) {
  sz <- sizes[s, ]
  set.seed(2024 + s)
  ped <- simulatePedigrees(
    n_fam = sz$n_fam, kpc = sz$kpc, Ngen = sz$Ngen,
    sexR = .5, marR = sz$marR, beta = TRUE
  ) %>%
    rename(gen_row = gen) %>%
    mutate(gen_depth = case_when(
      is.na(momID) & is.na(dadID) ~ 1,
      TRUE ~ gen_row
    ))


  message(sprintf("[%s] N = %d, %d conditions", sz$label, nrow(ped), length(exprs)))

  df <- as.data.frame(microbenchmark(list = exprs, times = times))
  df$size <- sz$label
  df$N <- nrow(ped)
  df$max_gen_row <- max(ped$gen_row)
  df$min_gen_row <- min(ped$gen_row)
  df$max_gen_depth <- max(ped$gen_depth)
  df$min_gen_depth <- min(ped$gen_depth)
  df$kpc <- sz$kpc
  results[[s]] <- df

  # Accuracy: run each scorable condition once and compare to ped$gen
  for (i in seq_len(nrow(grid))) {
    extract_com <- gen_extractors[[grid$component[i]]]
    gen_component <- grid$component[i]

    if (is.null(extract_com)) next
    gen_df <- data.frame(est = NA, truth = NA, ID = ped$ID, gen_row = ped$gen_row, gen_depth = ped$gen_depth)
    gen_df$est <- extract_com(eval(exprs[[i]]))[as.character(ped$ID)]
    if(gen_component == "generation row") {
      gen_df$truth <- gen_df$gen_row
    } else if(gen_component == "generation depth") {
      gen_df$truth <- gen_df$gen_depth
    } else {
      gen_df$truth <- NA
    }
    accuracy[[length(accuracy) + 1]] <- cbind(
      size = sz$label, N = nrow(ped), grid[i, names(factors), drop = FALSE],
      score_generation(as.numeric(gen_df$est),
      truth = as.numeric(gen_df$truth)
                       ))

  }
}

timing <- do.call(rbind, results)
accuracy_tbl <- do.call(rbind, accuracy)
timing <- merge(timing, grid, by = "expr")
timing$ms <- timing$time / 1e6
timing$size <- factor(timing$size, levels = sizes$label)

# ---- Summaries --------------------------------------------------------------
by_cols <- c("size", "N", names(factors))
summary_tbl <- aggregate(timing["ms"], by = timing[by_cols], FUN = median)
summary_tbl <- summary_tbl[do.call(order, summary_tbl[by_cols]), ]
print(summary_tbl, row.names = FALSE)

# Agreement with the simulated `gen` column
print(accuracy_tbl, row.names = FALSE)

# First factor = fill colour;
# 2nd factor is colour;
# any remaining factors = facets

fill_by <- names(factors)[1]
if(length(factors) > 1){
color_by <- names(factors)[2]
} else {
  color_by <- NULL
}
if(length(factors) > 2){
  facet_by <- names(factors)[-1]
} else {
  facet_by <- NULL
}


p <- ggplot(timing, aes(x = size, y = ms, fill = factor(.data[[fill_by]]),
            color = factor(.data[[color_by]]))) +
  geom_boxplot(alpha = .6, outlier.size = .5) +
  scale_y_log10() +
  labs(
    title = "ped2com() generation benchmark",
    x = "Pedigree size", y = "Time (ms, log scale)", fill = fill_by, color = color_by
  ) +
  theme_minimal() +
  # nicer colors
  scale_fill_brewer(palette = "Set2") +
  scale_color_brewer(palette = "Set1")
if (length(facet_by) > 0) {
  p <- p + facet_wrap(facet_by, labeller = label_both)
}
print(p+ theme(legend.position = "bottom"))

summary_tbl
accuracy_tbl
write.csv(summary_tbl, "data-raw/benchmark_generation_results.csv", row.names = FALSE)
write.csv(accuracy_tbl, "data-raw/benchmark_generation_accuracy.csv", row.names = FALSE)
