#' Compute normalized Cartesian coordiantes of regular (expected/simulated) case data.
#'
#' Compute normalized distance from origin to case and translate into
#` horizontal (East-West) and vertical (North-South) components.
#' @param latlong Logical. Use latlong regular cases.
#' @importFrom geosphere distGeo
#' @noRd

cartesianCoordinates <- function(latlong = FALSE) {
	if (latlong) {
	  dat <- cholera::latlong.regular.cases

		origin <- data.frame(lon = min(cholera::roads$lon),
	                       lat = min(cholera::roads$lat))

		max.max <- data.frame(lon = max(cholera::roads$lon),
			                    lat = max(cholera::roads$lat))
		
		x.len <- geosphere::distGeo(c(max.max$lon, origin$lat), origin)
		y.len <- geosphere::distGeo(c(origin$lon, max.max$lat), origin)

		id <- match(dat$case, unique(dat$case))
	  f <- structure(id, levels = as.character(seq_along(id)), class = "factor")
	  	  
	  lons <- split.default(dat$lon, f)
	  lats <- split.default(dat$lat, f)
	  coords <- lapply(seq_along(lons), function(i) c(lons[[i]], lats[[i]]))
	  
	  lon.cartesian <- vapply(seq_along(lats), function(i) {
	    y.proj <- c(origin$lon, lats[[i]])
	    100 * geosphere::distGeo(y.proj, coords[[i]]) / x.len
	  }, numeric(1L))
	  
	  lat.cartesian <- vapply(seq_along(lons), function(i) {
	    x.proj <- c(lons[[i]], origin$lat)
	    100 * geosphere::distGeo(x.proj, coords[[i]]) / y.len
	  }, numeric(1L))
	  
	  out <- data.frame(id = dat$case, x = lon.cartesian, y = lat.cartesian)
	
	} else {
	  dat <- cholera::regular.cases
		origin <- data.frame(x = min(cholera::roads$x), y = min(cholera::roads$y))
		max.max <- data.frame(x = max(cholera::roads$x), y = max(cholera::roads$y))
		
		D <- rbind(origin, max.max)
		x.len <- max(D$x) - min(D$x)
		y.len <- max(D$y) - min(D$y)
		
	  id <- match(dat$case, unique(dat$case))
	  f <- structure(id, levels = as.character(seq_along(id)), class = "factor")
	  
	  xs <- split.default(dat$x, f)
	  ys <- split.default(dat$y, f)
	  
	  x.cartesian <- vapply(xs, function(coord) {
	    100 * (coord - origin$x) / x.len
	  }, numeric(1L))

	  y.cartesian <- vapply(ys, function(coord) {
	    100 * (coord - origin$y) / y.len
	  }, numeric(1L))
	  
	  out <- data.frame(id = dat$case, x = x.cartesian, y = y.cartesian)
	}
  out
}

#' @param multi.core Logical or Numeric. \code{TRUE} uses \code{parallel::detectCores()}. \code{FALSE} uses one, single core. You can also specify the number logical cores. See \code{vignette("Parallelization")} for details.
#' @noRd

nominal_latlong <- function(multi.core = 4L) {
	cores <- multiCore(multi.core)
	nom <- cartesianCoordinates()
	geo <- cartesianCoordinates(latlong = TRUE)

	nom.id <- match(nom$id, unique(nom$id))
	geo.id <- match(geo$id, unique(geo$id))

	nom.f <- structure(nom.id, levels = as.character(seq_along(nom.id)),
		class = "factor")
	geo.f <- structure(geo.id, levels = as.character(seq_along(geo.id)),
		class = "factor")

	nom.xs <- split.default(nom$x, nom.f)
	nom.ys <- split.default(nom$y, nom.f)
	geo.xs <- split.default(geo$x, geo.f)
	geo.ys <- split.default(geo$y, geo.f)

	nom.coords <- lapply(seq_along(nom.xs), function(i) {
	  c(nom.xs[[i]], nom.ys[[i]])
	})

	geo.coords <- lapply(seq_along(geo.xs), function(i) {
	  c(geo.xs[[i]], geo.ys[[i]])
	})

	ds <- parallel::mclapply(nom.coords, function(noms) {
		vapply(geo.coords, function(geos) {
	    stats::dist(rbind(noms, geos))
	  }, numeric(1L))
	}, mc.cores = cores)

	min.id <- vapply(ds, function(d) which.min(d), integer(1L))

	min.id.dist <- vapply(seq_along(ds), function(i) {
	  ds[[i]][min.id[i]]
	}, numeric(1L))

	data.frame(nom.case = nom$id, geo.case = geo$id[min.id], d = min.id.dist)
}

# nominal.latlong <- cholera:::nominal_latlong(multi.core = TRUE)
#     user   system  elapsed
# 3150.989   15.402  325.992
# usethis::use_data(nominal.latlong)
# usethis::use_data(nominal.latlong, overwrite = TRUE)

#' Plot normalized Cartesian coordinate map.
#'
#' @param add.landmarks Logical. Add landmarks.
#' @return A base R graphics plot.
#' @noRd

cartesianCoordinateMap <- function(road.col = "black") {
  dat <- cholera::roads[cholera::roads$name != "Map Frame", ]
  # dat <- cholera::roads # range same as above
  
  origin <- data.frame(x = min(cholera::roads$x), y = min(cholera::roads$y))
  max.max <- data.frame(x = max(cholera::roads$x), y = max(cholera::roads$y))
  
  D <- rbind(origin, max.max)
  x.len <- max(D$x) - min(D$x)
  y.len <- max(D$y) - min(D$y)
  
  id <- match(dat$id, unique(dat$id))
  f <- structure(id, levels = as.character(seq_along(id)), class = "factor")
  
  xs <- split.default(dat$x, f)
  ys <- split.default(dat$y, f)
  
  x.cartesian <- vapply(xs, function(coord) {
    100 * (coord - origin$x) / x.len
  }, numeric(1L))
  
  y.cartesian <- vapply(ys, function(coord) {
    100 * (coord - origin$y) / y.len
  }, numeric(1L))
  
  # 100 * (max.max$x - origin$x) / x.len
  # 100 * (max.max$y - origin$y) / y.len
  
  rds <- data.frame(id = dat$id, street = dat$street, x = x.cartesian,
    y = y.cartesian)
  
  vars <- c("x", "y")
  
  plot(rds[, vars], pch = NA, asp = 1)
  points(0, 0, pch = 0, col = "red")
  points(100, 100, pch = 0, col = "red")
  invisible(lapply(rds$street, function(s) {
    lines(rds[rds$street == s, vars], col = road.col)
  }))
}
