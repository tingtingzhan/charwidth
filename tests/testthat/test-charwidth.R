
(x = c('tea\u8336\ub2e4\ub3c4\U1f375\u207a'))

expect_equal(
  object = x |>
    charwidth(), 
  expected = x |>
    cli::col_red() |>
    charwidth()
)

x1 = c('tea\u8336\ub2e4\n\ub3c4\U1f375\u207a')
cat(x1)

expect_lt(
  object = x1 |>
    charwidth(),
  expected = x |>
    charwidth()
)

