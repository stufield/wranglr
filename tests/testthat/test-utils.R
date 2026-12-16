test_that("`is_interactive()` is `interactive()`, and can be mocked", {
  expect_equal(is_interactive(), interactive())
  testthat::local_mocked_bindings(is_interactive = function() TRUE)
  expect_true(is_interactive())
})
