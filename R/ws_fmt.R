

# @title Whitespace-Padded for Left/Right Justification
# @param x an R object of \link[base]{mode} \link[base]{character}
# @param justify \link[base]{character} scalar, only options are `'left'` and `'right'`, see the function \link[base]{format.default}
# 
# @seealso \link[base]{format.default}
# 
# @returns
# The function [ws_fmt()] returns an object with the same \link[base]{attributes} and \link[base]{typeof} with the input `x`.
# @keywords whitespace format justify
#' @importFrom stringi stri_dup
ws_fmt <- \(x, justify = c('left', 'right')) {
  n_ <- charwidth(x)
  ws <- stri_dup(str = ' ', times = round(max(n_) - n_))
  x[] <- switch(match.arg(justify), left = {
    paste0(x, ws)
  }, right = {
    paste0(ws, x)
  })
  return(x)
}



if (FALSE) {
  library(microbenchmark)
  packageDate('stringr') # 2025-11-03
  packageDate('stringi') # 2026-07-30
  library(stringr) # stringr::str_dup
  library(stringi) # stringi::stri_dup
  n = 1e3L
  microbenchmark(
    paste(rep(' ', times = n), collapse = ''), 
    str_dup(' ', times = n), 
    stri_dup(' ', times = n)
  )
}
