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
#'   semicolons, commas or new lines, and each is `low-high` in MHz. A band
#'   can have a name in front, followed by a colon, as in
#'   `"GNSS L1: 1559-1610"`.
#' @return A data frame with columns `low_mhz`, `high_mhz`, `band` (the band
#'   as text, such as `"880-915"`) and `name` (the name given, or the band
#'   as text when there is none). An empty string gives a data frame with no
#'   rows.
#' @examples
#' parse_bands("880-915; 1710-1785")
#' parse_bands("GNSS L1: 1559-1610; Other operator: 890-900")
#' @export
parse_bands <- function(x) {
  empty <- data.frame(low_mhz = numeric(), high_mhz = numeric(), band = character(),
                      name = character(), stringsAsFactors = FALSE)
  if (is.null(x) || length(x) == 0) return(empty)
  parts <- trimws(unlist(strsplit(paste(x, collapse = ";"), "[;,\n]+")))
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0) return(empty)
  parts <- gsub("\u2013|\u2014", "-", parts)
  pattern <- "^(?:(.*?)\\s*:\\s*)?([0-9]+(?:\\.[0-9]+)?)\\s*-\\s*([0-9]+(?:\\.[0-9]+)?)$"
  ok <- grepl(pattern, parts, perl = TRUE)
  if (!all(ok)) {
    stop("Write each band as low-high in MHz, for example 880-915 or GNSS L1: 1559-1610. ",
         "Could not read: ", paste(parts[!ok], collapse = ", "), call. = FALSE)
  }
  name <- trimws(sub(pattern, "\\1", parts, perl = TRUE))
  a <- as.numeric(sub(pattern, "\\2", parts, perl = TRUE))
  b <- as.numeric(sub(pattern, "\\3", parts, perl = TRUE))
  low <- pmin(a, b)
  high <- pmax(a, b)
  band <- paste0(format_mhz(low), "-", format_mhz(high))
  data.frame(low_mhz = low, high_mhz = high, band = band,
             name = ifelse(nzchar(name), name, band),
             stringsAsFactors = FALSE)
}

#' Mark the products that fall in receive bands
#'
#' A product counts as a hit when any part of it (its centre plus or minus
#' half its width) overlaps a band.
#'
#' The site's own uplink is the receiver that PIM usually hurts: the
#' products come from the site's own downlink carriers and are far weaker
#' than them, so they matter where a receiver listens for weak signals.
#' Other receivers at the same site can be hit too, such as another
#' operator's uplink or a GNSS timing receiver; pass those as `other`.
#'
#' @param products A data frame from [pim_products()].
#' @param bands A data frame from [parse_bands()]: the site's own receive
#'   (uplink) bands.
#' @param other Optional data frame from [parse_bands()]: other receive
#'   bands at the same site.
#' @return `products` with four more columns: `in_band` (logical) and `band`
#'   (the own bands it overlaps, or `""`), and `in_other` (logical) and
#'   `other_band` (the other bands it overlaps, by name, or `""`).
#' @examples
#' p <- pim_products(c(930, 955), bandwidth = 5)
#' pim_hits(p, parse_bands("880-915"))
#' # A 1800 and a 2100 carrier: 2f1 - f2 lands on GNSS L1
#' pim_hits(pim_products(c(1842.5, 2110), bandwidth = 5),
#'          parse_bands("1710-1785; 1920-1980"), other = gnss_bands()[1, ])
#' @export
pim_hits <- function(products, bands, other = NULL) {
  overlap <- function(b, label) {
    vapply(seq_len(nrow(products)), function(i) {
      if (is.null(b) || nrow(b) == 0) return("")
      over <- products$low_mhz[i] <= b$high_mhz & products$high_mhz[i] >= b$low_mhz
      paste(label[over], collapse = ", ")
    }, character(1))
  }
  own <- overlap(bands, bands$band)
  oth <- if (is.null(other) || nrow(other) == 0) rep("", nrow(products)) else
    overlap(other, ifelse(other$name == other$band, other$band,
                          paste0(other$name, " (", other$band, ")")))
  products$in_band <- nzchar(own)
  products$band <- own
  products$in_other <- nzchar(oth)
  products$other_band <- oth
  products
}

#' GNSS receive bands
#'
#' The two radionavigation-satellite (RNSS) bands where GNSS receivers at a
#' cell site usually listen, and the GPS L1 and L5 signal segments inside
#' them, as given in the NTIA spectrum compendium (bands 1559-1610 MHz and
#' 1164-1215 MHz). Use them as `other` bands in [pim_hits()] when the site
#' has a GNSS timing or positioning receiver.
#'
#' @return A data frame with columns `low_mhz`, `high_mhz`, `band` and
#'   `name`, like [parse_bands()].
#' @examples
#' gnss_bands()
#' @export
gnss_bands <- function() {
  low <- c(1559, 1164, 1563.42, 1164.45)
  high <- c(1610, 1215, 1587.42, 1188.45)
  data.frame(
    low_mhz = low, high_mhz = high,
    band = paste0(format_mhz(low), "-", format_mhz(high)),
    name = c("GNSS L1/E1/B1/G1", "GNSS L5/E5/B2", "GPS L1", "GPS L5"),
    stringsAsFactors = FALSE
  )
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
