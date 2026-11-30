
expect_equal(
  object = c('a', 'abc', 'ab') |> 
    ws_fmt(),
  expected = c('a  ', 'abc', 'ab ')
)

expect_equal(
  object = c('a', 'abc', 'ab') |> 
    ws_fmt(justify = 'right'),
  expected = c('  a', 'abc', ' ab')
)

