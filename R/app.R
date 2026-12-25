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
  bands = "880-915"
)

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
      shiny::textAreaInput("bands", "Receive (uplink) bands to check (MHz)",
                           pimcalc_defaults$bands, rows = 2),
      shiny::selectizeInput("preset", "Add the uplink of a band", choices = band_choices,
                            multiple = TRUE, options = list(placeholder = "Pick bands")),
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
      bslib::value_box(title = "In a receive band", value = shiny::textOutput("n_hits"),
                       theme = "danger"),
      bslib::value_box(title = "Lowest order in a receive band",
                       value = shiny::textOutput("lowest_hit"), theme = "secondary")
    ),
    bslib::card(
      full_screen = TRUE,
      bslib::card_header("Spectrum"),
      plotly::plotlyOutput("plot", height = "380px"),
      bslib::card_footer(shiny::helpText(
        "Each lane is one order. Bar width is the spread of the product; red bars overlap a receive band.",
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

  shiny::observeEvent(input$reset, {
    shiny::updateTextInput(session, "carriers", value = pimcalc_defaults$carriers)
    shiny::updateTextInput(session, "bandwidth", value = pimcalc_defaults$bandwidth)
    shiny::updateCheckboxGroupInput(session, "orders", selected = pimcalc_defaults$orders)
    shiny::updateRadioButtons(session, "family", selected = pimcalc_defaults$family)
    shiny::updateTextAreaInput(session, "bands", value = pimcalc_defaults$bands)
    shiny::updateSelectizeInput(session, "preset", selected = character())
  })

  result <- shiny::reactive({
    tryCatch({
      carriers <- parse_numbers(input$carriers)
      bandwidth <- parse_numbers(input$bandwidth)
      if (length(bandwidth) == 0) bandwidth <- 0
      if (length(input$orders) == 0) stop("Pick at least one order.", call. = FALSE)
      bands <- parse_bands(input$bands)
      products <- pim_hits(
        pim_products(carriers, bandwidth, as.integer(input$orders), family = input$family),
        bands
      )
      list(ok = TRUE, carriers = carriers, bandwidth = bandwidth, bands = bands,
           products = products)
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
  output$lowest_hit <- shiny::renderText({
    r <- result()
    if (!r$ok || !any(r$products$in_band)) return("None")
    paste0("IM", min(r$products$order[r$products$in_band]))
  })

  output$plot <- plotly::renderPlotly({
    r <- result()
    shiny::req(r$ok, nrow(r$products) > 0)
    pim_plot(r$products, r$carriers, r$bandwidth, r$bands)
  })

  output$table <- shiny::renderTable({
    r <- result()
    shiny::req(r$ok, nrow(r$products) > 0)
    display_table(r$products)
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

display_table <- function(products) {
  data.frame(
    Order = paste0("IM", products$order),
    Product = products$product,
    `Centre (MHz)` = format_mhz(products$centre_mhz),
    `Covers (MHz)` = ifelse(products$width_mhz > 0,
                            paste0(format_mhz(products$low_mhz), " to ", format_mhz(products$high_mhz)),
                            ""),
    `In receive band` = ifelse(products$in_band, paste("Yes,", products$band), "No"),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}
