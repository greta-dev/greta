test_that("tf_function_weakly() traces a function with no arguments", {
  skip_if_not(check_tf_version())
  traced <- tf_function_weakly(\() tf$constant(1))
  expect_equal(as.numeric(traced()), 1)
})

test_that("tf_function_weakly() keeps f alive while its handle is kept", {
  skip_if_not(check_tf_version())
  traced <- tf_function_weakly(\(x) x * 2)
  collect_garbage()
  expect_equal(as.numeric(traced(tf$constant(2))), 4)
})

test_that("a traced function whose R function was freed errors clearly", {
  reference <- new.env(parent = emptyenv())
  reference$f <- rlang::new_weakref(new.env(), value = identity)
  gc()
  stand_in <- make_stand_in(reference, formals(identity))
  expect_error(stand_in(1), "after the R function it traces was freed")
})
