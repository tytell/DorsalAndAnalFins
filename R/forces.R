thrust_lateral <- function(ang, fx, fy, units = 'degrees', suffix = NULL) {
  if (units == 'degrees') {
    unitscale = pi / 180
  } else {
    unitscale = 1
  }

  if (is.null(suffix)) {
    suffix <- ''
  } else {
    suffix <- str_c('_', suffix)
  }

  tibble(
    'thrust{suffix}.N' := -fy *
      cos(ang * unitscale) +
      fx * sin(ang * unitscale),
    'lateral{suffix}.N' := -fy *
      sin(ang * unitscale) -
      fx * cos(ang * unitscale),
    .keep = 'none'
  )
}

signed_max <- function(x, pctile = 1) {
  if (pctile != 1) {
    maxfn <- \(x) quantile(x, pctile)
    minfn <- \(x) quantile(x, 1 - pctile)
  } else {
    maxfn <- \(x) max(x)
    minfn <- \(x) min(x)
  }

  hi <- maxfn(x)
  lo <- minfn(x)

  if_else(abs(hi) > abs(lo), hi, lo)
}
