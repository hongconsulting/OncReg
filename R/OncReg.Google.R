# R CMD check kludge due to memoization
#' @importFrom cachem cache_disk
#' @importFrom curl curl_fetch_memory
#' @importFrom jsonlite fromJSON
#' @importFrom memoise memoise
NULL

.OR.Google.address <- function(address, key) {
  url <- sprintf("https://maps.googleapis.com/maps/api/geocode/json?address=%s&key=%s",
                 utils::URLencode(address, reserved = TRUE), key)
  output <- jsonlite::fromJSON(url)
  if (output$status != "OK") return(NA)
  return(output$results$formatted_address[1])
}

#' Resolve address using Google Geocoding API
#'
#' Returns the formatted address for a given input string. To reduce API calls,
#' addresses are case-insensitive and whitespace-trimmed, empty addresses after
#' processing return `NA` early, and results are memoized to disk.
#' @param address String input address.
#' @param key String Google API key.
#' @param cache String path to a `cachem` disk cache directory.
#' @return String formatted address or `NA` if no match is found.
#' @family GoogleMapsPlatform
#' @export
OR.Google.address <- function(address, key, cache) {
  if (!is.character(address)) stop("[OR.Google.address] non-string address")
  address <- tolower(trimws(address))
  if (address == "") return(NA)
  f <- memoise::memoise(.OR.Google.address,
                        cache = cachem::cache_disk(cache, max_size = Inf,
                                                   max_age = Inf, evict = "fifo"))
  return(f(address, key))
}

.OR.Google.distance <- function(a, b, key, raw = FALSE) {
  url <- "https://routes.googleapis.com/directions/v2:computeRoutes"
  body <- jsonlite::toJSON(list(
    origin = list(address = a),
    destination = list(address = b),
    travelMode = "DRIVE",
    routingPreference = "TRAFFIC_UNAWARE",
    requestedReferenceRoutes = list("SHORTER_DISTANCE")
  ), auto_unbox = TRUE)
  handle <- curl::new_handle()
  curl::handle_setheaders(handle, "Content-Type" = "application/json",
                          "X-Goog-Api-Key" = key,
                          "X-Goog-FieldMask" = "routes.distanceMeters") # "*"
  curl::handle_setopt(handle, post = TRUE, postfields = body)
  response <- curl::curl_fetch_memory(url, handle = handle)
  if (raw) return(response)
  output <- jsonlite::fromJSON(rawToChar(response$content))
  if (is.null(output$routes)) return(NA)
  return(OR.min(output$routes$distanceMeters)/1000)
}

#' Road distance between two addresses using Google Routes API
#'
#' Returns the road distance in km between two addresses. To reduce API calls,
#' addresses are case-insensitive and whitespace-trimmed, empty addresses after
#' processing return `NA` early, processed addresses are internally sorted, and
#' results are memoized to disk.
#'
#' If no route is found, input addresses are compared via Google Geocoding API;
#' identical resolved addresses return `0`, otherwise return `NA`.
#' @param a String address A.
#' @param b String address B.
#' @param key String Google API key.
#' @param cache String path to a `cachem` disk cache directory.
#' @return Numeric distance in kilometres or `NA` if no route is found.
#' @family GoogleMapsPlatform
#' @export
OR.Google.distance <- function(a, b, key, cache) {
  if (!is.character(a)) stop("[OR.Google.distance] non-string address")
  if (!is.character(b)) stop("[OR.Google.distance] non-string address")
  a <- tolower(trimws(a))
  if (a == "") return(NA)
  b <- tolower(trimws(b))
  if (b == "") return(NA)
  sorted <- sort(c(a, b))
  f <- memoise::memoise(.OR.Google.distance,
                        cache = cachem::cache_disk(cache, max_size = Inf,
                                                   max_age = Inf, evict = "fifo"))
  output <- f(sorted[1], sorted[2], key)
  if (is.na(output)) {
    if (OR.NA.to.F(OR.Google.address(a, key, cache) ==
                   OR.Google.address(b, key, cache))) return(0)
    else return(NA)
  }
  return(output)
}

#' Travelling salesman distance via Google Routes API using 2-opt heuristic
#'
#' Computes an approximately shortest round-trip distance in km starting and
#' ending at the origin, visiting each destination exactly once, via 2-opt¹
#' local search from multiple random starting tours. Distances are computed via
#' `OR.Google.distance()`. Unlike `OR.Google.TSP.bruteforce()`, scales to large
#' numbers of destinations but does not guarantee the shortest route.
#' @param origin String starting and ending address.
#' @param destinations String vector of addresses to visit.
#' @param key String Google API key.
#' @param cache String path to a `cachem` disk cache directory.
#' @param rep Integer number of random starting tours. Default = `20`.
#' @return Numeric scalar approximately shortest round-trip distance in km.
#' @family GoogleMapsPlatform
#' @references
#' 1. Croes, G.A., 1958. A method for solving traveling-salesman problems.
#' *Operations Research*, 6(6), pp. 791–812.
#' @export
OR.Google.TSP.2opt <- function(origin, destinations, key, cache, rep = 20) {
  addresses <- c(origin, unique(destinations))
  n <- length(addresses)
  distance.matrix <- matrix(0, n, n)
  for (i in 1:(n - 1)) {
    for (j in (i + 1):n) {
      distance.matrix[i, j] <- OR.Google.distance(addresses[i], addresses[j], key, cache)
      distance.matrix[j, i] <- distance.matrix[i, j]
    } # OR.Google.distance() sorts its inputs, so the matrix is symmetric
  }
  if (sum(is.na(distance.matrix)) > 0) stop("[OR.Google.TSP.2opt] unresolved distance")
  # 2-opt from rep random starting tours, keeping the shortest
  tour <- TSP::solve_TSP(TSP::TSP(distance.matrix), method = "two_opt", rep = rep)
  return(TSP::tour_length(tour))
}

#' Travelling salesman distance via Google Routes API using brute force
#'
#' Computes the shortest round-trip distance in km starting and ending at the
#' origin, visiting each destination exactly once, via brute-force enumeration
#' of all permutations. Distances are computed via `OR.Google.distance()`.
#' @param origin String starting and ending address.
#' @param destinations String vector of addresses to visit.
#' @param key String Google API key.
#' @param cache String path to a `cachem` disk cache directory.
#' @param echo Boolean indicating whether to print progress and summary to
#' console. Default = `FALSE`.
#' @return Numeric scalar shortest round-trip distance in km.
#' @family GoogleMapsPlatform
#' @export
OR.Google.TSP.bruteforce <- function(origin, destinations, key, cache, echo = FALSE) {
  n <- length(destinations)
  permutation.matrix <- OR.permutations(n, n)
  addresses <- c(origin, destinations)
  permutation.matrix <- cbind(1, permutation.matrix + 1, 1)
  distance.matrix <- matrix(NA, nrow = nrow(permutation.matrix),
                            ncol = ncol(permutation.matrix) - 1)
  colnames(permutation.matrix) <- paste0("a", 0:(ncol(permutation.matrix) - 1))
  colnames(distance.matrix) <- paste0("d", 1:ncol(distance.matrix))
  if (echo) cat("permutations =", nrow(distance.matrix), "\n")
  for (i in 1:nrow(distance.matrix)) {
    if (echo) cat(i, "")
    for (j in 1:ncol(distance.matrix)) {
      address1 <- addresses[permutation.matrix[i, j]]
      address2 <- addresses[permutation.matrix[i, j + 1]]
      distance.matrix[i, j] <- OR.Google.distance(address1, address2, key, cache)
    }
  }
  dsum <- rowSums(distance.matrix)
  results <- cbind(dsum, permutation.matrix - 1, distance.matrix)
  shortest.index <- which.min(dsum)
  shortest <- results[shortest.index,]
  if (echo) {
    cat("\nmin = ", min(dsum), " km, max = ", max(dsum), " km\n", sep = "")
    for (j in 1:ncol(distance.matrix)) {
      address <- addresses[permutation.matrix[shortest.index, j + 1]]
      distance <- distance.matrix[shortest.index, j]
      cat("Step ", j, ": ", address, "\n= ", distance, " km\n", sep = "")
    }
  }
  return(as.numeric(shortest[1]))
}

#' Vehicle routing distance via Google Routes API using 2-opt and optimal split
#'
#' Computes an approximately shortest total distance in km for multiple
#' round trips starting and ending at the origin, each visiting no more than
#' `max.stops` destinations, with each destination visited exactly once. A single
#' 2-opt¹ tour through all destinations is cut into consecutive round trips at
#' the cut points that minimize the total distance, found by a shortest-path
#' search over all valid cuts (Beasley's route first—cluster second²). The
#' split is optimal for the given tour order. Distances are computed via
#' `OR.Google.distance()`.
#' @param origin String starting and ending address.
#' @param destinations String vector of addresses to visit.
#' @param key String Google API key.
#' @param cache String path to a `cachem` disk cache directory.
#' @param max.stops Integer maximum number of destinations per round trip.
#' Default = `4`.
#' @param rep Integer number of random starting tours. Default = `100`.
#' @return Numeric scalar approximately shortest total distance in km.
#' @family GoogleMapsPlatform
#' @references
#' 1. Croes, G.A., 1958. A method for solving traveling-salesman problems.
#' *Operations Research*, 6(6), pp. 791–812.
#' 2. Beasley, J.E., 1983. Route first—cluster second methods for vehicle
#' routing. *Omega*, 11(4), pp. 403–408.
#' @export
OR.Google.VRP.2opt <- function(origin, destinations, key, cache, max.stops = 4, rep = 100) {
  addresses <- c(origin, unique(destinations))
  n <- length(addresses)
  distance.matrix <- matrix(0, n, n)
  for (i in 1:(n - 1)) {
    for (j in (i + 1):n) {
      distance.matrix[i, j] <- OR.Google.distance(addresses[i], addresses[j], key, cache)
      distance.matrix[j, i] <- distance.matrix[i, j]
    } # OR.Google.distance() sorts its inputs, so the matrix is symmetric
  }
  if (sum(is.na(distance.matrix)) > 0) stop("[OR.Google.VRP.2opt] unresolved distance")
  # single 2-opt tour through all destinations, rotated to start at the origin
  tour <- as.integer(TSP::solve_TSP(TSP::TSP(distance.matrix), method = "two_opt", rep = rep))
  start <- which(tour == 1)
  tour.order <- c(tour[start:n], tour[seq_len(start - 1)])[-1]
  m <- n - 1
  # cost[k + 1] = shortest total distance covering the first k stops of the tour
  cost <- c(0, numeric(m) + Inf)
  for (k in 1:m) {
    for (j in max(0, k - max.stops):(k - 1)) { # one round trip: origin -> stops j+1..k -> origin
      stops <- tour.order[(j + 1):k]
      loop <- distance.matrix[1, stops[1]] + distance.matrix[stops[length(stops)], 1]
      if (length(stops) > 1) loop <- loop + sum(distance.matrix[cbind(stops[-length(stops)], stops[-1])])
      cost[k + 1] <- min(cost[k + 1], cost[j + 1] + loop)
    }
  }
  return(cost[m + 1])
}
