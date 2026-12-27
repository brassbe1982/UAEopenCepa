small_model <- function() {
  file <- withr::local_tempfile(fileext = ".tab")
  writeLines(c(
    "File GDATA # data #;",
    "Set REG (a,b,c);",
    "Coefficient (all,r,REG) V(r) # value #;",
    "Read V from file GDATA header \"V\";",
    "Coefficient (all,r,REG) LARGE(r);",
    "Formula (all,r,REG) LARGE(r) = IF[V(r) gt 10, V(r)];",
    "Variable (all,r,REG) x(r);",
    "Variable (all,r,REG) p(r);",
    "Variable (change) total;",
    "Update (all,r,REG) V(r) = x(r);",
    "! Large regions respond twice as much !",
    "Equation E_x (all,r,REG) x(r) = IF[V(r) gt 10, 2 * p(r)] + IF[V(r) le 10, p(r)];",
    "Equation E_total total = sum{r,REG: V(r) gt 10, V(r) / 100 * x(r)};"), file)
  tablo_read(file)
}

solve_small <- function(value, memory = new_memory()) {
  m <- tablo_load(small_model(), list(gdata = list(V = value)), memory)
  solution <- tablo_solve(m, tablo_closure(m, "p"), list(at = var_index(m, "p"), value = rep(10, 3)), steps = c(2, 4, 6))
  list(large = m$data$large, x = as.vector(get_result(m, solution, "x")), total = get_result(m, solution, "total"))
}

test_that("a small model gives the exact answer", {
  out <- solve_small(c(5, 20, 30))
  # Twice the response to a price 10% higher is 1.1 squared
  expect_equal(out$x, c(10, 21, 21), tolerance = 1e-5)
  expect_equal(out$total, 0.21 * 50, tolerance = 1e-5)
  expect_equal(out$large, c(0, 20 * 1.21, 30 * 1.21), tolerance = 1e-5)
})

test_that("prepared equations are made again when a condition on the data changes", {
  memory <- new_memory()
  solve_small(c(5, 20, 30), memory)
  kept <- memory$versions
  expect_equal(solve_small(c(6, 21, 31), memory)$x, c(10, 21, 21), tolerance = 1e-5)
  expect_equal(memory$versions, kept)

  changed <- solve_small(c(50, 2, 30), memory)
  expect_gt(memory$versions, kept)
  expect_equal(changed, solve_small(c(50, 2, 30)))
  expect_equal(changed$x, c(21, 10, 21), tolerance = 1e-5)
  # The value passes 10 in the middle of a solution
  expect_equal(solve_small(c(9.5, 20, 30), memory), solve_small(c(9.5, 20, 30)))
})

test_that("solve_sparse gives the same answer as a full solve, also when numbers become zero", {
  set.seed(3)
  n <- 300
  A <- Matrix::rsparsematrix(n, n, 0.006) + Matrix::Diagonal(n, 3)
  A <- as(A[sample(n), sample(n)], "CsparseMatrix")
  b <- rnorm(n)
  memory <- new.env()
  same <- function(A) expect_equal(as.vector(solve_sparse(A, b, memory)), as.vector(solve(as.matrix(A), b)), tolerance = 1e-9)
  same(A)
  order <- memory$order
  A@x <- A@x * 1.01
  same(A)
  expect_identical(memory$order, order)
  small <- which(abs(A@x) < 2)[1:40]
  A@x[small] <- 0
  same(A)
  expect_false(identical(memory$order, order))
})
