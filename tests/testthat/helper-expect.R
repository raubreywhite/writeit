# expect_error_full(): an error assertion on the whole message. The
# argument `regexp` of expect_error() matches a part of the message, also
# with fixed = TRUE, so it cannot assert a message in full.

# Expects `expr` to stop with the message `message`, character for
# character.
expect_error_full <- function(expr, message) {
  err <- expect_error(expr)
  expect_identical(conditionMessage(err), message)
  return(invisible(err))
}
