#' Spectrum view of carriers, PIM products and receive bands
#'
#' Draws each carrier and each product on its own lane (carriers at the
#' bottom, then one lane per order), as a bar as wide as the signal, with
#' the receive bands shaded behind. Products that overlap a receive band
#' are drawn in red. The lanes show order, not power: actual PIM levels
#' depend on the hardware and usually fall as the order rises.
#'
#' @param products A data frame from [pim_hits()].
#' @param carriers Carrier centre frequencies in MHz.
#' @param bandwidth Carrier bandwidths in MHz (one value or one per carrier).
#' @param bands A data frame from [parse_bands()].
#' @return A plotly htmlwidget.
#' @examples
#' f <- c(930, 955)
#' b <- parse_bands("880-915")
#' p <- pim_hits(pim_products(f, bandwidth = 5), b)
#' pim_plot(p, f, 5, b)
#' @export
pim_plot <- function(products, carriers, bandwidth, bands) {
  if (length(bandwidth) == 1) bandwidth <- rep(bandwidth, length(carriers))
  orders <- sort(unique(products$order))
  lanes <- c("Carriers", paste0("IM", orders))

  car <- data.frame(
    lane = "Carriers",
    label = paste0("f", seq_along(carriers)),
    centre = carriers,
    low = carriers - bandwidth / 2,
    high = carriers + bandwidth / 2,
    kind = "Carrier",
    stringsAsFactors = FALSE
  )
  prod <- data.frame(
    lane = paste0("IM", products$order),
    label = products$product,
    centre = products$centre_mhz,
    low = products$low_mhz,
    high = products$high_mhz,
    kind = ifelse(products$in_band, "In a receive band", "Outside receive bands"),
    stringsAsFactors = FALSE
  )
  d <- rbind(car, prod)
  d$y <- match(d$lane, lanes) - 1
  d$text <- paste0(
    "<b>", d$label, "</b><br>",
    format_mhz(d$centre), " MHz",
    ifelse(d$high > d$low, paste0("<br>", format_mhz(d$low), " to ", format_mhz(d$high), " MHz"), "")
  )
  if (nrow(products) > 0) {
    d$text[d$kind != "Carrier"] <- paste0(
      d$text[d$kind != "Carrier"],
      ifelse(products$in_band, paste0("<br>Falls in ", products$band), "")
    )
  }
  colours <- c("Carrier" = "#0B5CAB", "Outside receive bands" = "#8A94A6",
               "In a receive band" = "#C62828")
  d$kind <- factor(d$kind, levels = names(colours))

  span <- range(c(d$low, d$high, bands$low_mhz, bands$high_mhz))
  pad <- max(diff(span) * 0.05, 5)

  shapes <- lapply(seq_len(nrow(bands)), function(i) {
    list(type = "rect", xref = "x", yref = "paper",
         x0 = bands$low_mhz[i], x1 = bands$high_mhz[i], y0 = 0, y1 = 1,
         fillcolor = "rgba(198, 40, 40, 0.10)", line = list(width = 0), layer = "below")
  })
  notes <- lapply(seq_len(nrow(bands)), function(i) {
    list(x = (bands$low_mhz[i] + bands$high_mhz[i]) / 2, y = 1, xref = "x", yref = "paper",
         yanchor = "bottom", showarrow = FALSE, text = paste("Rx", bands$band[i]),
         font = list(size = 11, color = "#C62828"))
  })

  p <- plotly::plot_ly()
  for (k in levels(d$kind)) {
    dk <- d[d$kind == k, , drop = FALSE]
    if (nrow(dk) == 0) next
    p <- plotly::add_segments(p, data = dk, x = ~low, xend = ~high, y = ~y, yend = ~y,
                              line = list(color = colours[[k]], width = 14),
                              hoverinfo = "skip", showlegend = FALSE, legendgroup = k)
    p <- plotly::add_markers(p, data = dk, x = ~centre, y = ~y, name = k, text = ~text,
                             hoverinfo = "text", legendgroup = k,
                             marker = list(color = colours[[k]], size = 9, symbol = "line-ns-open",
                                           line = list(width = 2, color = colours[[k]])))
  }
  plotly::layout(
    p,
    xaxis = list(title = "Frequency (MHz)", range = c(span[1] - pad, span[2] + pad),
                 zeroline = FALSE),
    yaxis = list(title = "", tickvals = seq_along(lanes) - 1, ticktext = lanes,
                 range = c(-0.6, length(lanes) - 0.4), zeroline = FALSE, fixedrange = TRUE),
    shapes = shapes, annotations = notes,
    legend = list(orientation = "h", x = 0, y = -0.18),
    margin = list(t = 30),
    hoverlabel = list(align = "left")
  )
}
