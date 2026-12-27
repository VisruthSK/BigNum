rmpfr_test_multiplication <- function(string_num_1, string_num_2) {
  # using Rmpfr to verify big_num's accuracy
  num <- Rmpfr::mpfr(string_num_1, 200) * Rmpfr::mpfr(string_num_2, 200)
  string_num_solution <- as(num, "character")

  expect_equal(
    big_num(string_num_1) * big_num(string_num_2),
    big_num(string_num_solution)
  )
}

test_that("multiplication commutes", {
  expect_equal((big_num(2) * big_num(2)), big_num(4))

  expect_equal(big_num(2) * big_num(5), big_num(10))
  expect_equal(big_num(5) * big_num(2), big_num(10))

  expect_equal(big_num(148) * big_num(997), big_num(147556))
  expect_equal(big_num(997) * big_num(148), big_num(147556))

  rmpfr_test_multiplication("11111111", "122333444455555")
  rmpfr_test_multiplication("122333444455555", "11111111")
})

test_that("multiplication big", {
  string_1 <- "321474836474"
  string_2 <- "46548999646551237776"
  string_3 <- "21471047128412996458887978163"

  rmpfr_test_multiplication(string_1, string_2)
  rmpfr_test_multiplication(string_3, string_2)
})


test_that("multiplication zero", {
  string_1 <- "321474836474"
  string_2 <- "46548999646551237776"
  string_3 <- "21471047128412996458887978163"

  rmpfr_test_multiplication(string_1, "0")
  rmpfr_test_multiplication(string_2, "0")
  rmpfr_test_multiplication(string_3, "0")
})

test_that("multiplication one", {
  string_1 <- "321474836474"
  string_2 <- "46548999646551237776"
  string_3 <- "21471047128412996458887978163"

  rmpfr_test_multiplication(string_1, "1")
  rmpfr_test_multiplication(string_2, "1")
  rmpfr_test_multiplication(string_3, "1")
})

test_that("exponentiation works", {
  expect_equal(big_num(2)^0, big_num(1))
  expect_equal(big_num(2)^1, big_num(2))
  expect_equal(big_num(2)^2, big_num(4))

  expect_equal(big_num(11)^20, big_num("672749994932560009201"))
})

test_that("invalid input is rejected", {
  expect_error(big_num("12.5"))
  expect_error(big_num(-12))
  expect_error(big_num("abc"))
  expect_error(big_num(2)^1.5)
  expect_equal(big_num(1e10), big_num("10000000000"))
  expect_true(big_num("123") == 123)
  expect_false(big_num("123") == 12.5)
})

test_that("addition normalizes without modifying operands", {
  a <- big_num("001")
  b <- big_num("002")
  expect_equal(a + b, big_num("3"))
  expect_equal(a, big_num("001"))
  expect_equal(b, big_num("002"))
  expect_equal(big_num() + big_num(), big_num("0"))
})

test_that("empty values and equality do not mutate inputs", {
  expect_true(linked_list() == linked_list())
  expect_true(is_even(big_num()))
  a <- big_num("001")
  expect_true(a == big_num("1"))
  expect_equal(a, big_num("001"))
  expect_true(big_num() == big_num("0"))
})

test_that("big_num equality compares numeric values", {
  expect_true(big_num("123") == big_num("123"))
  expect_true(big_num("00123") == big_num("123"))
  expect_true(big_num("123") == big_num("00123"))
  expect_true(big_num("000") == big_num("0"))

  expect_false(big_num("123") == big_num("124"))
  expect_false(big_num("123") == big_num("1230"))
  expect_false(big_num("0") == big_num("1"))
})
