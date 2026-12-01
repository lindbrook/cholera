#'  Extract numeric case IDs by pump neighborhood.
#'
#' @param x An object created by \code{neighborhoodEuclidean()}, \code{neighborhoodVoronoi()} or \code{neighborhoodWalking()}.
#' @param case Character. "anchor" or "fatality"
#' @return An R list of numeric ID of cases by pump neighborhoods.
#' @export
#' @examples
#' \dontrun{
#' pumpCase(neighborhoodEuclidean())
#' pumpCase(neighborhoodVoronoi())
#' pumpCase(neighborhoodWalking())
#' }

pumpCase <- function(x, case) UseMethod("pumpCase", x)

#' @export
pumpCase.default <- function(x, case) NULL

#' @export
pumpCase.euclidean <- function(x, case = "anchor") {
  pumps <- sort(unique(x$nearest.pump))
  out <- lapply(pumps, function(p) {
    cholera::fatalities$case[x$nearest.pump == p]
  })
  if (case == "anchor") {
    out <- lapply(out, function(x) {
      x[x %in% cholera::fatalities.anchor$anchor]
    })
  } else if (!case %in% c("anchor", "fatality")) {
    stop('case must be "anchor" or "fatality".', call. = FALSE)
  }
  stats::setNames(out, paste0("p", pumps))
}

#' @export
pumpCase.euclideanLatlong <- function(x, case = "anchor") {
  out <- lapply(x$statistic.data, function(x) which(x == 1))
  out <- out[vapply(out, length, integer(1L)) > 0]
  if (case == "anchor") {
    out <- lapply(out, function(x) {
      x[x %in% cholera::fatalities.anchor$anchor]
    })
  } else if (!case %in% c("anchor", "fatality")) {
    stop('case must be "anchor" or "fatality".', call. = FALSE)
  }
  out
}

#' @export
pumpCase.snow <- function(x, case = "anchor") {
  if (case == "anchor") {
    list(inside = x$snow.anchors,
         outside = setdiff(cholera::fatalities.anchor$anchor, x$snow.anchors))
  } else if (case == "fatality") {
    sel <- cholera::anchor.case$anchor %in% x$snow.anchors
    list(inside = sort(cholera::anchor.case[sel, "case"]),
         outside = sort(cholera::anchor.case[!sel, "case"]))
  } else if (!case %in% c("anchor", "fatality")) {
    stop('case must be "anchor" or "fatality".', call. = FALSE)
  }
}

#' @export
pumpCase.voronoi <- function(x, case = "anchor") {
  output <- x$statistic.data
  if (case == "orthogonal") {
    lapply(output, function(x) cholera::ortho.proj$case[x == 1])
  } else if (case == "anchor") {
    lapply(output, function(x) cholera::fatalities.anchor$anchor[x == 1])
  } else if (case == "fatality") {
    case.pump <- lapply(output, function(x) cholera::fatalities$case[x == 1])
    lapply(case.pump, function(vec) {
      sort(cholera::anchor.case[cholera::anchor.case$anchor %in% vec, "case"])
    })
  }
}

#' @export
pumpCase.walking <- function(x, case = "anchor") {
  if (case == "fatality") {
    lapply(x$case.pump, function(vec) {
      sort(cholera::anchor.case[cholera::anchor.case$anchor %in% vec, "case"])
    })
  } else if (case == "anchor") {
    x$case.pum
  } else stop('case must either be "anchor" or "fatality"', call. = FALSE)
}
