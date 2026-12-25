#' Run the PIM calculator app
#'
#' @param ... Passed to [shiny::runApp()], for example `launch.browser = TRUE`.
#' @return Runs the app; returns nothing useful.
#' @examples
#' if (interactive()) run_app()
#' @export
run_app <- function(...) {
  shiny::runApp(shiny::shinyApp(pimcalc_ui(), pimcalc_server), ...)
}

pimcalc_defaults <- list(
  carriers = "930, 955",
  bandwidth = "5",
  orders = c("3", "5", "7"),
  family = "near",
  bands = "880-915",
  other_bands = ""
)

# Choices for the other receive bands: GNSS bands and the uplinks of common FDD bands.
other_band_choices <- function() {
  g <- gnss_bands()
  f <- fdd_bands()
  list(
    GNSS = stats::setNames(paste0("gnss:", seq_len(nrow(g))),
                           paste0(g$name, ": ", g$band)),
    `Another band's uplink` = stats::setNames(
      paste0("fdd:", f$band),
      paste0("Band ", f$band, " (", f$name, ") uplink: ", f$ul_low, "-", f$ul_high)
    )
  )
}

other_band_text <- function(keys) {
  g <- gnss_bands()
  f <- fdd_bands()
  vapply(keys, function(k) {
    id <- sub("^[a-z]+:", "", k)
    if (startsWith(k, "gnss:")) {
      i <- as.integer(id)
      paste0(g$name[i], ": ", g$band[i])
    } else {
      i <- match(as.numeric(id), f$band)
      paste0("Band ", f$band[i], " uplink: ", f$ul_low[i], "-", f$ul_high[i])
    }
  }, character(1), USE.NAMES = FALSE)
}

#' @rdname run_app
#' @export
pimcalc_ui <- function() {
  band_choices <- with(fdd_bands(), stats::setNames(
    as.character(band),
    paste0("Band ", band, " (", name, "): UL ", ul_low, "-", ul_high,
           ", DL ", dl_low, "-", dl_high)
  ))
  bslib::page_sidebar(
    title = "PIM calculator",
    theme = bslib::bs_theme(version = 5, primary = "#0B5CAB",
                            base_font = bslib::font_collection("Inter", "system-ui", "sans-serif")),
    window_title = "PIM calculator",
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 330,
      shiny::textInput("carriers", "Carrier frequencies (MHz)", pimcalc_defaults$carriers),
      shiny::helpText("Two to four downlink carriers, separated by commas."),
      shiny::textInput("bandwidth", "Carrier bandwidth (MHz)", pimcalc_defaults$bandwidth),
      shiny::helpText("One value for all carriers or one per carrier. Use 0 for single tones."),
      shiny::checkboxGroupInput("orders", "Orders", choices = as.character(2:9),
                                selected = pimcalc_defaults$orders, inline = TRUE),
      shiny::radioButtons(
        "family", "Products",
        choices = c("Near the carriers (2f1 - f2, 3f1 - 2f2, ...)" = "near",
                    "All sums and differences" = "all"),
        selected = pimcalc_defaults$family
      ),
      shiny::textAreaInput("bands", "Own receive (uplink) bands (MHz)",
                           pimcalc_defaults$bands, rows = 2),
      shiny::selectizeInput("preset", "Add the uplink of a band", choices = band_choices,
                            multiple = TRUE, options = list(placeholder = "Pick bands")),
      shiny::textAreaInput("other_bands", "Other receive bands at this site (MHz)",
                           pimcalc_defaults$other_bands, rows = 2,
                           placeholder = "GNSS L1/E1/B1/G1: 1559-1610"),
      shiny::helpText("Optional: receivers of other systems on the same site, such as another",
                      "operator's uplink or a GNSS timing receiver. Name each one, for example",
                      "Operator B: 890-900."),
      shiny::selectizeInput("other_preset", "Add another receiver", choices = other_band_choices(),
                            multiple = TRUE, options = list(placeholder = "Pick GNSS or a band")),
      shiny::div(
        class = "d-flex gap-2",
        shiny::downloadButton("export", "Export CSV", class = "btn-primary btn-sm"),
        shiny::actionButton("reset", "Reset", class = "btn-outline-secondary btn-sm")
      )
    ),
    browser_download_fix(),
    shiny::uiOutput("problem"),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box(title = "Products listed", value = shiny::textOutput("n_products"),
                       theme = "primary"),
      bslib::value_box(title = "In own uplink", value = shiny::textOutput("n_hits"),
                       theme = "danger"),
      bslib::value_box(title = "In other receive bands", value = shiny::textOutput("n_other"),
                       theme = "warning"),
      bslib::value_box(title = "Lowest order in a receive band",
                       value = shiny::textOutput("lowest_hit"), theme = "secondary")
    ),
    bslib::card(
      full_screen = TRUE,
      bslib::card_header("Spectrum"),
      plotly::plotlyOutput("plot", height = "380px"),
      bslib::card_footer(shiny::helpText(
        "Each lane is one order. Bar width is the spread of the product. Red bars overlap the site's own uplink;",
        "amber bars overlap another receive band at the site.",
        "Lanes show order, not power: real PIM levels depend on the hardware and usually fall as the order rises."
      ))
    ),
    bslib::card(
      bslib::card_header("Products"),
      shiny::tableOutput("table")
    ),
    bslib::card(
      bslib::card_header("How it works"),
      shiny::p(
        shiny::strong("Passive intermodulation (PIM)"),
        "happens when two or more carriers pass through a passive part that behaves slightly",
        "non-linearly: a loose or corroded connector, a dirty or oxidised contact, a damaged",
        "cable, or rusty metal near the antenna. The non-linearity mixes the carriers and",
        "creates new signals at sums and differences of whole multiples of their frequencies.",
        "When one of these lands in the uplink band of the same site, it raises the noise",
        "floor and desensitises the receiver, which shows up as poor uplink throughput and",
        "dropped calls."
      ),
      shiny::p(
        "A product is", shiny::strong("c1 f1 + c2 f2 + ..."), "for whole numbers c1, c2, ...,",
        "and its", shiny::strong("order"), "is |c1| + |c2| + .... For two carriers:"
      ),
      shiny::tags$table(
        class = "table table-sm w-auto",
        shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Order"),
                                         shiny::tags$th("Products near the carriers"))),
        shiny::tags$tbody(
          shiny::tags$tr(shiny::tags$td("IM3"), shiny::tags$td("2f1 - f2, 2f2 - f1")),
          shiny::tags$tr(shiny::tags$td("IM5"), shiny::tags$td("3f1 - 2f2, 3f2 - 2f1")),
          shiny::tags$tr(shiny::tags$td("IM7"), shiny::tags$td("4f1 - 3f2, 4f2 - 3f1")),
          shiny::tags$tr(shiny::tags$td("IM9"), shiny::tags$td("5f1 - 4f2, 5f2 - 4f1"))
        )
      ),
      shiny::p(
        "These odd-order products have coefficients that add up to one, so they sit close to",
        "the carriers and are the ones that usually fall in a nearby uplink band. Choose",
        shiny::strong("All sums and differences"), "to add the rest, such as f1 + f2 or",
        "2f1 + f2, and even orders such as f2 - f1."
      ),
      shiny::p(
        "A carrier with bandwidth B spreads each product: a product with coefficients c covers",
        "about |c1| B1 + |c2| B2 + ... around its centre. So 2f1 - f2 from two 5 MHz carriers is",
        "about 15 MHz wide, and the calculator checks the whole width against the receive bands,",
        "not only the centre."
      ),
      shiny::p(
        shiny::strong("Which receivers to check."),
        "PIM products come from the site's own downlink carriers and are very weak, often more",
        "than 100 dB below the carriers that made them. A product that lands in a downlink band",
        "sits far below the strong downlink signal already there, so phones barely notice it.",
        "The base station receiver is different: it listens for faint signals from phones in the",
        "uplink band, so a product landing there raises its noise floor and costs uplink coverage",
        "and throughput. That is why the site's own uplink is the main thing to check. A TDD site",
        "sends and receives at different moments, so its own PIM does not land while it listens."
      ),
      shiny::p(
        "Other receivers on the same site can be hit in the same way: another operator's uplink",
        "on a shared site, or a GNSS receiver used for timing. Add them under",
        shiny::strong("Other receive bands at this site"),
        "and the calculator flags products that land in them, in amber. The GNSS presets are the",
        "two satellite navigation bands, 1559-1610 MHz (GPS L1, Galileo E1, BeiDou B1, GLONASS G1)",
        "and 1164-1215 MHz (GPS L5, Galileo E5, BeiDou B2), and the GPS L1 and L5 signals inside them."
      ),
      bslib::card_footer(shiny::HTML(
        "Built by Mubanga Nsofu. <a href='https://mubangansofu.com' target='_blank'>mubangansofu.com</a>",
        " &middot; <a href='https://github.com/RProDigest/pimcalc' target='_blank'>Code and bug reports</a>",
        " &middot; GPL-3"
      ))
    )
  )
}

#' @rdname run_app
#' @param input,output,session Shiny server arguments.
#' @export
pimcalc_server <- function(input, output, session) {
  shiny::observeEvent(input$preset, {
    picked <- fdd_bands()[fdd_bands()$band %in% as.numeric(input$preset), ]
    current <- tryCatch(parse_bands(input$bands)$band, error = function(e) character())
    add <- paste0(picked$ul_low, "-", picked$ul_high)
    shiny::updateTextAreaInput(session, "bands",
                               value = paste(unique(c(current, add)), collapse = "; "))
  }, ignoreNULL = TRUE)

  shiny::observeEvent(input$other_preset, {
    current <- trimws(unlist(strsplit(input$other_bands %||% "", "[;\n]+")))
    current <- current[nzchar(current)]
    shiny::updateTextAreaInput(session, "other_bands",
                               value = paste(unique(c(current, other_band_text(input$other_preset))),
                                             collapse = "; "))
  }, ignoreNULL = TRUE)

  shiny::observeEvent(input$reset, {
    shiny::updateTextInput(session, "carriers", value = pimcalc_defaults$carriers)
    shiny::updateTextInput(session, "bandwidth", value = pimcalc_defaults$bandwidth)
    shiny::updateCheckboxGroupInput(session, "orders", selected = pimcalc_defaults$orders)
    shiny::updateRadioButtons(session, "family", selected = pimcalc_defaults$family)
    shiny::updateTextAreaInput(session, "bands", value = pimcalc_defaults$bands)
    shiny::updateSelectizeInput(session, "preset", selected = character())
    shiny::updateTextAreaInput(session, "other_bands", value = pimcalc_defaults$other_bands)
    shiny::updateSelectizeInput(session, "other_preset", selected = character())
  })

  result <- shiny::reactive({
    tryCatch({
      carriers <- parse_numbers(input$carriers)
      bandwidth <- parse_numbers(input$bandwidth)
      if (length(bandwidth) == 0) bandwidth <- 0
      if (length(input$orders) == 0) stop("Pick at least one order.", call. = FALSE)
      bands <- parse_bands(input$bands)
      other <- parse_bands(input$other_bands)
      products <- pim_hits(
        pim_products(carriers, bandwidth, as.integer(input$orders), family = input$family),
        bands, other
      )
      list(ok = TRUE, carriers = carriers, bandwidth = bandwidth, bands = bands,
           other = other, products = products)
    }, error = function(e) list(ok = FALSE, message = conditionMessage(e)))
  })

  output$problem <- shiny::renderUI({
    r <- result()
    if (r$ok) {
      if (nrow(r$products) == 0) {
        shiny::div(class = "alert alert-info",
                   "No products of these orders. Even orders only appear with All sums and differences.")
      }
    } else {
      shiny::div(class = "alert alert-warning", r$message)
    }
  })

  output$n_products <- shiny::renderText({
    r <- result()
    if (r$ok) nrow(r$products) else "-"
  })
  output$n_hits <- shiny::renderText({
    r <- result()
    if (r$ok) sum(r$products$in_band) else "-"
  })
  output$n_other <- shiny::renderText({
    r <- result()
    if (r$ok) sum(r$products$in_other) else "-"
  })
  output$lowest_hit <- shiny::renderText({
    r <- result()
    if (!r$ok) return("-")
    hit <- r$products$in_band | r$products$in_other
    if (!any(hit)) return("None")
    paste0("IM", min(r$products$order[hit]))
  })

  output$plot <- plotly::renderPlotly({
    r <- result()
    shiny::req(r$ok, nrow(r$products) > 0)
    pim_plot(r$products, r$carriers, r$bandwidth, r$bands, r$other)
  })

  output$table <- shiny::renderTable({
    r <- result()
    shiny::req(r$ok, nrow(r$products) > 0)
    display_table(r$products, other = nrow(r$other) > 0)
  }, striped = TRUE, hover = TRUE, spacing = "s", width = "100%", align = "l")

  output$export <- shiny::downloadHandler(
    filename = function() paste0("pim-products-", format(Sys.Date()), ".csv"),
    content = function(file) {
      r <- result()
      out <- if (r$ok) r$products else pim_hits(pim_products(c(930, 955)), parse_bands(""))
      utils::write.csv(out, file, row.names = FALSE)
    }
  )
}

parse_numbers <- function(x) {
  if (is.null(x)) return(numeric())
  parts <- trimws(unlist(strsplit(x, "[,; ]+")))
  parts <- parts[nzchar(parts)]
  num <- suppressWarnings(as.numeric(parts))
  if (anyNA(num)) {
    stop("Could not read these as numbers: ", paste(parts[is.na(num)], collapse = ", "),
         call. = FALSE)
  }
  num
}

display_table <- function(products, other = FALSE) {
  out <- data.frame(
    Order = paste0("IM", products$order),
    Product = products$product,
    `Centre (MHz)` = format_mhz(products$centre_mhz),
    `Covers (MHz)` = ifelse(products$width_mhz > 0,
                            paste0(format_mhz(products$low_mhz), " to ", format_mhz(products$high_mhz)),
                            ""),
    `In own uplink` = ifelse(products$in_band, paste("Yes,", products$band), "No"),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  if (other) {
    out$`In other receive band` <- ifelse(products$in_other, paste("Yes,", products$other_band), "No")
  }
  out
}

`%||%` <- function(a, b) if (is.null(a)) b else a
