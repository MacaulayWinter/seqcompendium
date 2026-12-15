# V-E10c (validation/PREREGISTRATION.md section 15): leave-one-out refits run side by side. Arm V-E10c-4 (unit tests) and the
# rules of section 15.2 that a unit test can show. The identity of whole runs at 1, 2 and 4 cores is the mark's arms 0-3.
# Written before the mark is run. Invented data only. Names are used bare: the package namespace is the test environment.

ram <- function() { options(seqcompendium.ram_gb = 64); withr::defer(options(seqcompendium.ram_gb = NULL), envir = parent.frame()) }

test_that("V-E10c-4: a slow first task and slow later tasks still join in task order, at 1 and more cores", {
  skip_on_os("windows"); ram(); me <- Sys.getpid()
  fn <- function(i) { if (i == 1 || (Sys.getpid() != me && i == 4)) Sys.sleep(1); i^2 }
  want <- as.list((1:9)^2)
  expect_identical(loo_run(as.list(1:9), fn, cores = 1L, label = "test"), want)
  expect_identical(loo_run(as.list(1:9), fn, cores = 3L, label = "test"), want)
})

test_that("V-E10c-4: a worker that dies stops the run with a message naming `cores`, and says refits, not simulated data sets", {
  skip_on_os("windows"); ram(); me <- Sys.getpid()
  die <- function(i) { if (Sys.getpid() != me && i == 3) tools::pskill(Sys.getpid(), tools::SIGKILL); i }
  e <- expect_error(loo_run(as.list(1:6), die, cores = 3L, label = "leave-one-out test"), "cores")
  expect_match(conditionMessage(e), "leave-one-out refits"); expect_false(grepl("simulated data sets", conditionMessage(e)))
  expect_s3_class(e, "seqcompendium_stop")
})

test_that("V-E10c-4 and rules 4, 5: a refit that stops with an error gives the same error and the same errors.csv at 1 and more cores", {
  skip_on_os("windows"); ram()
  fn <- function(i) {
    note_error("test place", sprintf("task %d", i), sprintf("note from task %d", i))
    if (i == 4) stop_engine("refit four stopped")
    if (i == 6) stop("a later error that must not be reached")
    i
  }
  run <- function(cores) {
    o <- tempfile("out"); errors_start(o); on.exit(errors_stop())
    e <- tryCatch(loo_run(as.list(1:8), fn, cores = cores, label = "test"), error = function(e) e)
    list(class = class(e), msg = conditionMessage(e), csv = readLines(file.path(o, "provenance", "errors.csv")))
  }
  one <- run(1L); many <- run(3L)
  expect_identical(one$class[1], "seqcompendium_stop"); expect_match(one$msg, "refit four stopped")
  expect_identical(many, one)
  expect_identical(length(one$csv), 1L + 4L)   # the header and the notes of tasks 1 to 4 only
})

test_that("rule 5: caught errors that do not stop a task are written in task order whatever order the tasks finish in", {
  skip_on_os("windows"); ram(); me <- Sys.getpid()
  fn <- function(i) { if (Sys.getpid() != me && i == 3) Sys.sleep(1); note_error("p", i, paste("m", i)); i }
  run <- function(cores) { o <- tempfile("out"); errors_start(o); on.exit(errors_stop()); loo_run(as.list(1:7), fn, cores = cores, label = "test"); readLines(file.path(o, "provenance", "errors.csv")) }
  expect_identical(run(3L), run(1L)); expect_identical(length(run(1L)), 8L)
})

test_that("rule 6: a stage leaves the random stream as it found it, at 1 and more cores", {
  skip_on_os("windows"); ram()
  set.seed(42); before <- get(".Random.seed", globalenv())
  fn <- function(i) { set.seed(i); stats::runif(1) }
  a <- loo_run(as.list(1:6), fn, cores = 1L, label = "test"); expect_identical(get(".Random.seed", globalenv()), before)
  b <- loo_run(as.list(1:6), fn, cores = 3L, label = "test"); expect_identical(get(".Random.seed", globalenv()), before)
  expect_identical(a, b)
})

test_that("rule 7: each stage records its own label, workers used and the reason", {
  skip_on_os("windows"); ram(); par_log_reset()
  invisible(loo_run(as.list(1:6), identity, cores = 2L, label = "leave-one-out A"))
  invisible(loo_run(as.list(1:6), identity, cores = 1L, label = "leave-one-out B"))
  s <- par_log_get(); expect_equal(names(s), c("leave-one-out A", "leave-one-out B"))
  expect_equal(s[["leave-one-out A"]]$workers_used, 2); expect_equal(s[["leave-one-out B"]]$workers_used, 1)
  expect_match(s[["leave-one-out B"]]$reason, "as asked")
  expect_match(s[["leave-one-out A"]]$reason, "6 tasks, 5 handed to workers"); expect_match(s[["leave-one-out B"]]$reason, "6 tasks, 0 handed to workers")
})

test_that("a method that is not shown stays in this process; the other tasks go to workers", {
  skip_on_os("windows"); ram(); me <- Sys.getpid()
  fn <- function(i) Sys.getpid()
  got <- unlist(loo_run(as.list(1:8), fn, cores = 3L, label = "test", serial = c(FALSE, FALSE, TRUE, FALSE, TRUE, FALSE, FALSE, FALSE)))
  expect_true(all(got[c(3, 5)] == me)); expect_true(any(got[-c(1, 3, 5)] != me))
  expect_identical(LOO_NOT_SHOWN, c("D04", "D17"))
})

test_that("no tasks gives an empty list and writes no log entry", {
  par_log_reset(); expect_identical(loo_run(list(), identity, cores = 3L, label = "test"), list()); expect_length(par_log_get(), 0)
})

# The stage that needs only vegan and a longitudinal toy: cores 1 and 2 give the same table, with the per-lead and per-sample order.
long_input <- function(variant) {
  b <- toy(variant); bb <- read_bundle(b); g <- check_guide(bb$md, bb$guide); lc <- check_layers(bb$layers, g$md); des <- read_design(g$md, bb$guide, g$info)
  list(lus = long_units(lc$layers, des, design_cells(des)), layers = lc$layers)
}

test_that("Q6 composition leave-one-out gives the same table at cores = 1 and 2", {
  skip_on_os("windows"); skip_if_not_installed("vegan"); ram()
  x <- long_input("long4tp"); r <- q6_composition(x$lus, x$layers); expect_gt(nrow(r), 1); r$status <- "lead"
  one <- loo_q6_composition(r, x$lus, x$layers, cores = 1L); two <- loo_q6_composition(r, x$lus, x$layers, cores = 2L)
  expect_identical(serialize(two, NULL), serialize(one, NULL))
  expect_identical(one, loo_q6_composition(r, x$lus, x$layers))   # the default is one core
})
