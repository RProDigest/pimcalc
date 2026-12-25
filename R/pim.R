#' Passive intermodulation (PIM) products of a set of carriers
#'
#' Lists the intermodulation products that two to four carriers can create
#' when they pass through a non-linear passive part (a loose or corroded
#' connector, a dirty contact, ferromagnetic metal near the antenna).
#'
#' A product is a sum of integer multiples of the carrier frequencies,
#' \eqn{f = c_1 f_1 + c_2 f_2 + \dots}, and its order is
#' \eqn{|c_1| + |c_2| + \dots}. For two carriers the third-order (IM3)
#' products near the carriers are \eqn{2f_1 - f_2} and \eqn{2f_2 - f_1},
#' the fifth-order ones \eqn{3f_1 - 2f_2} and \eqn{3f_2 - 2f_1}, and so on.
#' These are the products that usually land in a nearby uplink (receive) band.
#'
#' A carrier of bandwidth \eqn{B_i} spreads each product, so a product with
#' coefficients \eqn{c} occupies about \eqn{\sum |c_i| B_i} around its centre.
#'
#' @param carriers Carrier centre frequencies in MHz (2 to 4 values).
#' @param bandwidth Carrier bandwidths in MHz: one value for all carriers, or
#'   one per carrier. Use 0 for single tones.
#' @param orders Intermodulation orders to list, between 2 and 9.
#' @param family `"near"` keeps the products whose coefficients add up to 1
#'   or -1 (such as \eqn{2f_1 - f_2}): the odd-order products that fall close
#'   to the carriers. `"all"` keeps every sum and difference product of the
#'   chosen orders, such as \eqn{f_1 + f_2} or \eqn{2f_1 + f_2}.
#' @param harmonics Also list harmonics of single carriers (such as
#'   \eqn{3f_1}). Only used with `family = "all"`.
#' @return A data frame with one row per product: `order`, `product` (a
#'   label such as `"2f1 - f2"`), `centre_mhz`, `width_mhz`, `low_mhz` and
#'   `high_mhz`, sorted by order and frequency.
#' @examples
#' pim_products(c(930, 955), bandwidth = 5)
#' pim_products(c(1805, 1850, 1870), orders = 3)
#' @export
pim_products <- function(carriers, bandwidth = 0, orders = c(3, 5, 7),
                         family = c("near", "all"), harmonics = FALSE) {
  family <- match.arg(family)
  carriers <- as.numeric(carriers)
  k <- length(carriers)
  if (k < 2 || k > 4) stop("Give between 2 and 4 carrier frequencies.", call. = FALSE)
  if (anyNA(carriers) || any(carriers <= 0)) {
    stop("Carrier frequencies must be positive numbers.", call. = FALSE)
  }
  bandwidth <- as.numeric(bandwidth)
  if (length(bandwidth) == 1) bandwidth <- rep(bandwidth, k)
  if (length(bandwidth) != k) {
    stop("Give one bandwidth for all carriers, or one per carrier.", call. = FALSE)
  }
  if (anyNA(bandwidth) || any(bandwidth < 0)) {
    stop("Bandwidths must be zero or positive.", call. = FALSE)
  }
  orders <- sort(unique(as.integer(orders)))
  if (length(orders) == 0 || anyNA(orders) || any(orders < 2 | orders > 9)) {
    stop("Orders must be whole numbers between 2 and 9.", call. = FALSE)
  }

  rows <- lapply(orders, function(n) {
    grid <- as.matrix(expand.grid(rep(list(-n:n), k)))
    keep <- rowSums(abs(grid)) == n
    if (family == "near") {
      keep <- keep & abs(rowSums(grid)) == 1
    } else if (!harmonics) {
      keep <- keep & rowSums(grid != 0) >= 2
    }
    grid <- grid[keep, , drop = FALSE]
    if (nrow(grid) == 0) return(NULL)
    centre <- as.vector(grid %*% carriers)
    grid <- grid[centre > 0, , drop = FALSE]
    centre <- centre[centre > 0]
    if (length(centre) == 0) return(NULL)
    width <- as.vector(abs(grid) %*% bandwidth)
    data.frame(
      order = n,
      product = apply(grid, 1, pim_label),
      centre_mhz = centre,
      width_mhz = width,
      low_mhz = centre - width / 2,
      high_mhz = centre + width / 2,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(order = integer(), product = character(), centre_mhz = numeric(),
                      width_mhz = numeric(), low_mhz = numeric(), high_mhz = numeric(),
                      stringsAsFactors = FALSE)
  }
  out <- out[order(out$order, out$centre_mhz), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Label a coefficient vector, positive terms first: c(2, -1) -> "2f1 - f2".
pim_label <- function(coef) {
  idx <- which(coef != 0)
  idx <- c(idx[coef[idx] > 0], idx[coef[idx] < 0])
  parts <- vapply(seq_along(idx), function(j) {
    i <- idx[j]
    m <- abs(coef[i])
    term <- paste0(if (m == 1) "" else m, "f", i)
    if (j == 1) {
      if (coef[i] < 0) paste0("-", term) else term
    } else {
      paste(if (coef[i] < 0) "-" else "+", term)
    }
  }, character(1))
  paste(parts, collapse = " ")
}

#' Read frequency bands typed as text
#'
#' @param x Text such as `"880-915; 1710-1785"`. Bands are separated by
#'   semicolons, commas or new lines, and each is `low-high` in MHz.
#' @return A data frame with columns `low_mhz`, `high_mhz` and `band`
#'   (the band as text). An empty string gives a data frame with no rows.
#' @examples
#' parse_bands("880-915; 1710-1785")
#' @export
parse_bands <- function(x) {
  empty <- data.frame(low_mhz = numeric(), high_mhz = numeric(), band = character(),
                      stringsAsFactors = FALSE)
  if (is.null(x) || length(x) == 0) return(empty)
  parts <- trimws(unlist(strsplit(paste(x, collapse = ";"), "[;,\n]+")))
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0) return(empty)
  parts <- gsub("\u2013|\u2014", "-", parts)
  ok <- grepl("^[0-9]+(\\.[0-9]+)?\\s*-\\s*[0-9]+(\\.[0-9]+)?$", parts)
  if (!all(ok)) {
    stop("Write each band as low-high in MHz, for example 880-915. Could not read: ",
         paste(parts[!ok], collapse = ", "), call. = FALSE)
  }
  ends <- do.call(rbind, lapply(strsplit(parts, "\\s*-\\s*"), as.numeric))
  low <- pmin(ends[, 1], ends[, 2])
  high <- pmax(ends[, 1], ends[, 2])
  data.frame(low_mhz = low, high_mhz = high,
             band = paste0(format_mhz(low), "-", format_mhz(high)),
             stringsAsFactors = FALSE)
}

#' Mark the products that fall in receive bands
#'
#' A product counts as a hit when any part of it (its centre plus or minus
#' half its width) overlaps a band.
#'
#' @param products A data frame from [pim_products()].
#' @param bands A data frame from [parse_bands()].
#' @return `products` with two more columns: `in_band` (logical) and
#'   `band` (the bands it overlaps, or `""`).
#' @examples
#' p <- pim_products(c(930, 955), bandwidth = 5)
#' pim_hits(p, parse_bands("880-915"))
#' @export
pim_hits <- function(products, bands) {
  hit_band <- vapply(seq_len(nrow(products)), function(i) {
    over <- products$low_mhz[i] <= bands$high_mhz & products$high_mhz[i] >= bands$low_mhz
    paste(bands$band[over], collapse = ", ")
  }, character(1))
  products$in_band <- nzchar(hit_band)
  products$band <- hit_band
  products
}

#' Common FDD bands
#'
#' Uplink and downlink frequency ranges of some widely used 3GPP FDD bands,
#' to help fill in the receive bands to protect.
#'
#' @return A data frame with columns `band`, `name`, `ul_low`, `ul_high`,
#'   `dl_low` and `dl_high` (MHz).
#' @examples
#' fdd_bands()
#' @export
fdd_bands <- function() {
  data.frame(
    band = c(1, 3, 5, 7, 8, 20, 28),
    name = c("2100", "1800", "850", "2600", "900", "800 (EU)", "700 APT"),
    ul_low = c(1920, 1710, 824, 2500, 880, 832, 703),
    ul_high = c(1980, 1785, 849, 2570, 915, 862, 748),
    dl_low = c(2110, 1805, 869, 2620, 925, 791, 758),
    dl_high = c(2170, 1880, 894, 2690, 960, 821, 803),
    stringsAsFactors = FALSE
  )
}

format_mhz <- function(x) {
  vapply(x, function(v) {
    if (abs(v - round(v)) < 1e-9) format(round(v), scientific = FALSE)
    else sub("0+$", "", formatC(v, format = "f", digits = 3))
  }, character(1))
}
