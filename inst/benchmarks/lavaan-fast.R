# Benchmark of the lavaan post-estimation switches (not run by R CMD check).
#
# Compares three configurations, alternated within one process:
#   "none"     no lavaan switches at all (behaviour before this change)
#   "default"  helper fits skip se/test/baseline (lavaan.fast = FALSE)
#   "fast"     default + node models skip test/baseline/post-checks
#
# Run from the package root:
#   OPENBLAS_NUM_THREADS=1 Rscript inst/benchmarks/lavaan-fast.R
# Reports the median of `reps` elapsed and CPU (user + system) seconds.

Sys.setenv(OPENBLAS_NUM_THREADS = "1")
suppressMessages({
  devtools::load_all(".", quiet = TRUE)
  library(lavaan)
})

reps <- 5
configs <- c("none", "default", "fast")

benchmark <- function() {
  data <- benchmark_data()
  rbind(
    per_fit_rows(data),
    tree_rows_for(data, "naive", "complete"),
    tree_rows_for(data, "naive", "fiml"),
    tree_rows_for(data, "score", "complete"),
    tree_rows_for(data, "score", "fiml"),
    forest_rows(data)
  )
}

# lgcm with factor covariates, plus a 5% MCAR copy fitted with FIML
benchmark_data <- function() {
  data(lgcm, package = "semtree", envir = environment())
  for (v in c("agegroup", "training", "noise")) {
    lgcm[[v]] <- as.factor(lgcm[[v]])
  }
  syntax <- "I=~1*o1+1*o2+1*o3+1*o4+1*o5; S=~0*o1+1*o2+2*o3+3*o4+4*o5"
  miss <- lgcm
  set.seed(1234)
  for (v in paste0("o", 1:5)) {
    miss[[v]][stats::runif(nrow(miss)) < 0.05] <- NA
  }
  list(
    complete = list(
      data = lgcm,
      fit = growth(syntax, data = lgcm[, 1:5])
    ),
    fiml = list(
      data = miss,
      fit = growth(syntax, data = miss[, 1:5], missing = "ml")
    )
  )
}

# one lavaan refit with each option set, from the same parTable
per_fit_rows <- function(data) {
  sets <- list(
    default = list(),
    discarded = lavaan_fit_options("discarded"),
    node = lavaan_fit_options("node", fast = TRUE)
  )
  rows <- lapply(names(data), function(case) {
    fit <- data[[case]]$fit
    d <- data[[case]]$data[, 1:5]
    pt <- parTable(fit)
    one_fit <- function(set) {
      function() {
        do.call(
          growth,
          c(
            list(quote(pt), data = quote(d), missing = fit@Options$missing),
            sets[[set]]
          )
        )
      }
    }
    timings <- alternate(
      lapply(names(sets) |> setNames(nm = names(sets)), one_fit),
      reps = 25
    )
    timings$task <- paste0("single fit, ", case)
    timings
  })
  do.call(rbind, rows)
}

tree_rows_for <- function(data, method, case) {
  grow <- function(config) {
    function() {
      with_config(config, {
        ctl <- semtree_control(
          method = method,
          max.depth = 2,
          progress.bar = FALSE,
          lavaan.fast = config == "fast"
        )
        semtree(data[[case]]$fit, data[[case]]$data, control = ctl)
      })
    }
  }
  timings <- alternate(lapply(configs |> setNames(nm = configs), grow), reps)
  timings$task <- paste0(method, " tree depth 2, ", case)
  timings
}

forest_rows <- function(data) {
  forest_ctl <- function(config) {
    semforest_control(
      num.trees = 10,
      control = semtree_control(
        method = "score",
        alpha = 1,
        max.depth = 2,
        progress.bar = FALSE,
        lavaan.fast = config == "fast"
      )
    )
  }
  grow_forest <- function(config) {
    with_config(config, {
      set.seed(7)
      suppressWarnings(semforest(
        data$complete$fit,
        data$complete$data,
        control = forest_ctl(config)
      ))
    })
  }
  forests <- lapply(configs |> setNames(nm = configs), grow_forest)
  fit_forest <- lapply(configs |> setNames(nm = configs), function(config) {
    function() grow_forest(config)
  })
  model_varimp <- lapply(configs |> setNames(nm = configs), function(config) {
    function() {
      with_config(config, {
        forest <- forests[[config]]
        forest$control$semtree.control$loglik <- "model"
        set.seed(8)
        suppressWarnings(varimp(forest))
      })
    }
  })
  f <- alternate(fit_forest, reps)
  f$task <- "score forest, 10 trees"
  v <- alternate(model_varimp, reps)
  v$task <- "varimp, loglik = model"
  rbind(f, v)
}

# "none" restores the pre-change behaviour by emptying every option set
with_config <- function(config, expr) {
  if (config == "none") {
    ns <- asNamespace("semtree")
    original <- get("lavaan_fit_options", envir = ns)
    utils::assignInNamespace(
      "lavaan_fit_options",
      function(...) list(),
      "semtree"
    )
    on.exit(utils::assignInNamespace(
      "lavaan_fit_options",
      original,
      "semtree"
    ))
  }
  expr
}

# run each function `reps` times, interleaved, and return medians
alternate <- function(funs, reps) {
  elapsed <- matrix(
    NA_real_,
    reps,
    length(funs),
    dimnames = list(NULL, names(funs))
  )
  cpu <- elapsed
  for (r in seq_len(reps)) {
    for (k in names(funs)) {
      t <- system.time(funs[[k]]())
      elapsed[r, k] <- t[["elapsed"]]
      cpu[r, k] <- t[["user.self"]] + t[["sys.self"]]
    }
  }
  data.frame(
    config = names(funs),
    elapsed = apply(elapsed, 2, stats::median),
    cpu = apply(cpu, 2, stats::median),
    row.names = NULL
  )
}

results <- benchmark()
results <- results[, c("task", "config", "elapsed", "cpu")]
print(results, digits = 3, row.names = FALSE)
