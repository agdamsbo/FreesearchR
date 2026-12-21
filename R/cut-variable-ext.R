#' @title Module to Convert Numeric to Factor
#'
#' @description
#' This module contain an interface to cut a numeric into several intervals.
#'
#'
#' @param id Module ID.
#'
#' @return A [shiny::reactive()] function returning the data.
#' @export
#'
#' @importFrom shiny NS fluidRow column numericInput checkboxInput checkboxInput plotOutput uiOutput
#' @importFrom shinyWidgets virtualSelectInput
#' @importFrom toastui datagridOutput2
#'
#' @name cut-variable
#'
cut_variable_ui <- function(id) {
  ns <- NS(id)
  tagList(
    shiny::fluidRow(
      column(
        width = 3,
        shiny::uiOutput(outputId = ns("variable"))
        # shinyWidgets::virtualSelectInput(
        #   inputId = ns("variable"),
        #   label = i18n$t("Variable to cut:"),
        #   choices = NULL,
        #   width = "100%"
        # )
      ),
      column(
        width = 3,
        shiny::uiOutput(ns("cut_method"))
      ),
      column(
        width = 3,
        conditionalPanel(
          condition = "input.method == 'fixed' || input.method == 'quantile' || input.method == 'top' || input.method == 'bottom' || input.method == 'words' || input.method == 'characters' ",
          ns = ns,
          shiny::uiOutput(ns("n_breaks"))
        )
      ),
      column(
        width = 3,
        conditionalPanel(
          condition = "input.method == 'fixed' || input.method == 'quantile' ",
          ns = ns,

          # shiny::conditionalPanel(
          #   condition = "input.method != 'top' && input.method != 'bottom' && input.method != 'words' && input.method != 'characters'",
          #   ns = ns,
          checkboxInput(
            inputId = ns("right"),
            label = i18n$t("Close intervals on the right"),
            value = TRUE
          ),
          checkboxInput(
            inputId = ns("include_lowest"),
            label = i18n$t("Include lowest value"),
            value = TRUE
          )
          # )
        )
      )
    ),
    conditionalPanel(
      condition = "input.method == 'fixed'",
      ns = ns,
      uiOutput(outputId = ns("slider_fixed"))
    ),
    conditionalPanel(
      condition = "input.method == 'fixed' || input.method == 'quantile' ",
      ns = ns,
      plotOutput(outputId = ns("plot"), width = "100%", height = "270px"),
    ),
    toastui::datagridOutput2(outputId = ns("count")),
    actionButton(
      inputId = ns("create"),
      label = tagList(
        phosphoricons::ph("scissors", weight = "bold"),
        i18n$t("Create factor variable")
      ),
      class = "btn-outline-primary float-end"
    ),
    tags$div(class = "clearfix")
  )
}

#' @param data_r A [shiny::reactive()] function returning a `data.frame`.
#'
#' @export
#'
#' @importFrom shiny moduleServer observeEvent reactive req bindEvent renderPlot
#' @importFrom shinyWidgets updateVirtualSelect noUiSliderInput
#' @importFrom toastui renderDatagrid2 datagrid grid_colorbar
#' @importFrom rlang %||% call2 set_names expr syms
#' @importFrom classInt classIntervals
#'
#' @rdname cut-variable
cut_variable_server <- function(id, data_r = reactive(NULL)) {
  moduleServer(
    id,
    function(input, output, session) {
      rv <- reactiveValues(data = NULL, new_var_name = NULL)

      ns <- session$ns

      bindEvent(
        observe({
          data <- data_r()
          rv$data <- data
          vars_num <- vapply(
            data,
            \(.x) {
              is.numeric(.x) ||
                is_datetime(.x) ||
                (is.factor(.x) && length(levels(.x)) > 2) ||
                is.character(.x)
            },
            logical(1)
          )
          vars_num <- names(vars_num)[vars_num]

          output$variable <- shiny::renderUI(
            columnSelectInput(
              inputId = ns("variable"),
              data = data,
              label = i18n$t("Variable to cut:"),
              width = "100%",
              col_subset = vars_num,
              selected = if (isTruthy(input$variable)) {
                input$variable
              } else {
                vars_num[1]
              }
            )
          )

          # shinyWidgets::updateVirtualSelect(
          #   inputId = "variable",
          #   choices = vars_num,
          #   selected = if (isTruthy(input$variable)) input$variable else vars_num[1]
          # )
        }),
        data_r(),
        input$hidden
      )

      output$n_breaks <- shiny::renderUI({
        req(
          input$method %in%
            c("fixed", "quantile", "top", "bottom", "characters", "words")
        )

        break_text <- get_list_elements(name = input$method, element = "breaks")

        if (is.null(get_list_elements(name = input$method, element = "min"))) {
          min <- 2
        } else {
          min <- get_list_elements(name = input$method, element = "min")
        }

        if (is.null(get_list_elements(name = input$method, element = "max"))) {
          max <- 10
        } else {
          max <- get_list_elements(name = input$method, element = "max")
        }

        freezeReactiveValue(input, "n_breaks")
        numericInput(
          inputId = session$ns("n_breaks"),
          label = ensure_ends_with(break_text, ":"),
          value = 3,
          min = min,
          max = max,
          width = "100%"
        )
      })

      output$slider_fixed <- renderUI({
        data <- req(data_r())
        variable <- req(input$variable)
        req(data_type(data[[variable]]) %in% c("continuous", "sequential"))
        req(input$n_breaks)
        req(hasName(data, variable))
        req(
          input$method %in%
            c("fixed")
        )

        if (is.factor(data[[variable]])) {
          brks <- cut_var(data[[variable]], breaks = input$n_breaks)$brks
        } else {
          brks <- classInt::classIntervals(
            var = data[[variable]],
            n = input$n_breaks,
            style = "quantile"
          )$brks
        }

        # lower <- floor(min(data[[variable]], na.rm = TRUE))
        # upper <- ceiling(max(data[[variable]], na.rm = TRUE))

        ls_slider <- detect_slider_params(data[[variable]])

        freezeReactiveValue(input, "fixed_brks")
        shinyWidgets::noUiSliderInput(
          inputId = session$ns("fixed_brks"),
          label = i18n$t("Fixed breaks:"),
          min = ls_slider$min,
          max = ls_slider$max,
          step = ls_slider$step,
          update_on = "end",
          value = brks,
          color = datamods:::get_primary_color(),
          width = "95%"
        )
      })

      output$cut_method <- renderUI({
        data <- req(data_r())
        variable <- req(input$variable)

        choices <- method_choices_for(data[[variable]])

        freezeReactiveValue(input, "method")
        vectorSelectInput(
          inputId = ns("method"),
          label = i18n$t("Method:"),
          choices = names2val(get_list_elements(
            choices,
            "descr",
            dict = cut_methods()
          )),
          selected = NULL,
          width = "100%"
        )
      })

      breaks_r <- reactive({
        data <- req(data_r())
        variable <- req(input$variable)
        req(hasName(data, variable))
        method <- req(input$method)
        spec <- cut_methods()[[method]]
        req(!is.null(spec)) # guards stale/removed methods
        req(method %in% method_choices_for(data[[variable]]))
        req(is.function(spec$fun))

        breaks <- if (is.null(spec$breaks)) {
          method
        } else if (isTRUE(spec$slider)) {
          req(input$fixed_brks)
        } else {
          req(input$n_breaks)
        }

        tryCatch(
          spec$fun(data[[variable]], breaks = breaks, method = method),
          error = function(e) {
            showNotification(conditionMessage(e), type = "error", duration = 5)
            NULL
          }
        )
      })

      output$plot <- renderPlot({
        brks <- req(breaks_r())
        req(input$method %in% c("fixed", "quantile"), is.numeric(brks$brks))
        data <- req(data_r())
        variable <- req(input$variable)
        plot_histogram(
          data,
          variable,
          breaks = brks$brks,
          color = datamods:::get_primary_color()
        )

        # plot_histogram(data = breaks_r()$var, breaks = breaks_r()$brks, color = datamods:::get_primary_color())
      })

      data_cutted_r <- reactive({
        brks <- req(breaks_r())
        data <- req(data_r())
        variable <- req(input$variable)
        method <- req(input$method)
        spec <- cut_methods()[[method]]
        req(!is.null(spec))

        breaks <- if (is.null(spec$breaks)) method else unique(brks$brks)

        parameters <- list(
          x = sym(variable),
          breaks = breaks,
          include.lowest = input$include_lowest,
          right = input$right
        )

        if ("type" %in% names(brks)) {
          parameters <- modifyList(
            parameters,
            list(
              type = brks$type,
              other = i18n$t("Other")
            )
          )
        }

        if (identical(input$method, "quantile")) {
          parameters <- modifyList(
            parameters,
            list(
              breaks = rlang::call2(
                "quantile_borders",
                !!!list(x = sym(variable), n = input$n_breaks)
              )
            )
          )
        }

        new_var_name <- unique_names(
          paste0(variable, "_cut"),
          existing = names(data)
        )

        req(parameters)

        ## This approach ensures same expression evaluated and as code output
        ## for better consistency
        expression <- rlang::call2(
          "cut_var",
          !!!parameters
        )

        result <- try(
          rlang::eval_tidy(expression, data = data),
          silent = TRUE
        )

        # new_cut_var()
        # data <- tryCatch(
        #   {
        #     suppressWarnings(
        #       new_cut_var(
        #         data,
        #         variable = variable,
        #         new_name = new_var_name,
        #         params = parameters
        #       )
        #     )
        #   },
        #   error = function(e) {
        #     showNotification(conditionMessage(e), type = "error", duration = 5)
        #     NULL
        #   }
        # )

        # data <- append_column(
        #   data,
        #   column = new_variable,
        #   name = unique_names(
        #     paste0(variable, "_cut"),
        #     existing = names(data_orig)
        #   ),
        #   index = "right"
        # )

        data[[new_var_name]] <- result

        code <- rlang::call2(
          "mutate",
          !!!rlang::set_names(list(expression), new_var_name),
          .ns = "dplyr"
        )

        attr(data, "code") <- code

        data
      })

      output$count <- toastui::renderDatagrid2({
        # shiny::req(rv$new_var_name)
        data <- req(data_cutted_r())
        # variable <- req(input$variable)

        count_data <- as.data.frame(
          table(
            breaks = data[[length(data)]],
            useNA = "ifany"
          ),
          responseName = "count"
        )
        count_data$freq <- paste(
          signif(count_data$count / nrow(data) * 100, 3),
          "%"
        )
        gridTheme <- getOption("datagrid.theme")
        if (length(gridTheme) < 1) {
          datamods:::apply_grid_theme()
        }
        on.exit(toastui::reset_grid_theme())
        grid <- toastui::datagrid(
          data = count_data,
          colwidths = "fit",
          theme = "default",
          bodyHeight = "auto"
        )
        grid <- toastui::grid_columns(grid, className = "font-monospace")
        toastui::grid_colorbar(
          grid,
          column = "count",
          label_outside = TRUE,
          label_width = "40px",
          bar_bg = datamods:::get_primary_color(),
          from = c(0, max(count_data$count) + 1)
        )
      })

      data_returned_r <- observeEvent(input$create, {
        rv$data <- data_cutted_r()
      })
      return(reactive(rv$data))
    }
  )
}


#' @inheritParams shiny::modalDialog
#' @export
#'
#' @importFrom shiny showModal modalDialog textInput
#' @importFrom htmltools tagList
#'
#' @rdname cut-variable
modal_cut_variable <- function(
  id,
  title = i18n$t("Convert Numeric to Factor"),
  easyClose = TRUE,
  size = "l",
  footer = NULL
) {
  ns <- NS(id)
  showModal(modalDialog(
    title = tagList(title, datamods:::button_close_modal()),
    cut_variable_ui(id),
    tags$div(
      style = "display: none;",
      textInput(
        inputId = ns("hidden"),
        label = NULL,
        value = datamods:::genId()
      )
    ),
    easyClose = easyClose,
    size = size,
    footer = footer
  ))
}


#' @importFrom graphics abline axis hist par plot.new plot.window
plot_histogram <- function(
  data,
  column = NULL,
  bins = 30,
  breaks = NULL,
  color = "#112466"
) {
  if (is.vector(data)) {
    x <- data
  } else {
    x <- data[[column]]
  }
  if (is.character(x)) {
    x <- REDCapCAST::as_factor(x)
  }
  x <- as.numeric(x)
  op <- par(mar = rep(1.5, 4))
  on.exit(par(op))
  plot.new()
  plot.window(
    xlim = range(pretty(x)),
    ylim = range(pretty(hist(x, breaks = bins, plot = FALSE)$counts))
  )
  abline(v = pretty(x), col = "#D8D8D8")
  abline(
    h = pretty(hist(x, breaks = bins, plot = FALSE)$counts),
    col = "#D8D8D8"
  )
  hist(
    x,
    breaks = bins,
    xlim = range(pretty(x)),
    xaxs = "i",
    yaxs = "i",
    col = color,
    add = TRUE
  )
  axis(side = 1, at = pretty(x), pos = 0)
  axis(
    side = 2,
    at = pretty(hist(x, breaks = bins, plot = FALSE)$counts),
    pos = min(pretty(x))
  )
  abline(v = breaks, col = "#FFFFFF", lty = 1, lwd = 1.5)
  abline(v = breaks, col = "#2E2E2E", lty = 2, lwd = 1.5)
}


#### Helpers
####
####

#' Library of cut methods with descriptions
#'
#' @returns vector
#' @export
#'
cut_methods <- function() {
  # Datetime methods: the method name is the breaks spec, result is a factor
  cut_levels <- \(.x, breaks, method) {
    f <- cut_var(.x, breaks = breaks)
    list(brks = levels(f))
  }

  # top/bottom/characters/words: n_breaks is a cutoff, flag for re-cut
  cut_common <- \(.x, breaks, method) {
    list(brks = breaks, type = method)
  }

  list(
    "hour" = list(
      descr = i18n$t("Hour of the day"),
      class = c("hms", "POSIXct"),
      breaks = NULL,
      fun = cut_levels
    ),
    "weekday" = list(
      descr = i18n$t("By weekday"),
      class = c("Date"),
      breaks = NULL,
      fun = cut_levels
    ),
    "week" = list(
      descr = i18n$t("By week number and year"),
      class = c("Date"),
      breaks = NULL,
      fun = cut_levels
    ),
    "week_only" = list(
      descr = i18n$t("By week number"),
      class = c("Date"),
      breaks = NULL,
      fun = cut_levels
    ),
    "month" = list(
      descr = i18n$t("By month and year"),
      class = c("Date"),
      breaks = NULL,
      fun = cut_levels
    ),
    "month_only" = list(
      descr = i18n$t("By month only"),
      class = c("Date"),
      breaks = NULL,
      fun = cut_levels
    ),
    "quarter" = list(
      descr = i18n$t("By quarter of the year"),
      class = c("Date"),
      breaks = NULL,
      fun = cut_levels
    ),
    "year" = list(
      descr = i18n$t("By year"),
      class = c("Date"),
      breaks = NULL,
      fun = cut_levels
    ),
    "top" = list(
      descr = i18n$t("Keep only most common"),
      class = c("factor"),
      breaks = i18n$t("Number"),
      min = 1,
      max = 20,
      fun = cut_common
    ),
    "bottom" = list(
      descr = i18n$t("Combine below percentage"),
      class = c("factor"),
      breaks = i18n$t("Percentage"),
      min = 1,
      max = 50,
      fun = cut_common
    ),
    "characters" = list(
      descr = i18n$t("Shorten to first letters"),
      class = c("character"),
      breaks = i18n$t("Letters"),
      min = 1,
      max = 20,
      fun = cut_common
    ),
    "words" = list(
      descr = i18n$t("Shorten to first words"),
      class = c("character"),
      breaks = i18n$t("Words"),
      min = 1,
      max = 50,
      fun = cut_common
    ),
    "fixed" = list(
      descr = i18n$t("By specified numbers"),
      class = c("numeric", "double", "integer"),
      breaks = i18n$t("Breaks"),
      min = 2,
      max = 12,
      slider = TRUE,
      fun = \(.x, breaks, method) {
        list(
          brks = classInt::classIntervals(
            var = as.numeric(.x),
            style = "fixed",
            fixedBreaks = breaks
          )$brks
        )
      }
    ),
    "quantile" = list(
      descr = i18n$t("By quantiles (groups of equal size)"),
      class = c("numeric", "double", "integer"),
      breaks = i18n$t("Breaks"),
      min = 2,
      max = 10,
      fun = \(.x, breaks, method) {
        list(
          brks = classInt::classIntervals(
            var = as.numeric(.x),
            n = breaks,
            style = "quantile"
          )$brks
        )
      }
    )
  )
}


#' Returns allowed method given a class
#'
#' @param x data variable
#' @param dict dictionary to use. Default is cut_methods().
#'
#' @returns logical
#'
#' @examples
#' mtcars[[1]] |> method_choices_for()
#'
method_choices_for <- function(x, dict = cut_methods()) {
  if (is.null(x)) {
    return(character(0))
  }
  classes <- class(x)
  keep <- vapply(
    dict,
    \(.m) {
      if (is.null(.m$class)) {
        TRUE
      } else {
        any(classes %in% .m$class)
      }
    },
    logical(1)
  )
  names(dict)[keep]
}

#' Subset elements from list of lists
#'
#' @description
#' General function to sub-setting details stored in list dictionaries.
#'
#'
#' @param name list name to lookup
#' @param element element to get
#' @param dict dictionary to use
#'
#' @returns named vector
#' @export
#'
#' @examples
#' get_list_elements(c("top", "bottom"), "descr")
get_list_elements <- function(name, element, dict = cut_methods()) {
  if (is.null(name)) {
    return(NULL)
  } else {
    sapply(dict[name], \(.x) {
      .x[[element]]
    })
  }
}

#' Set values as names and names as values
#'
#' @param data data
#'
#' @returns named vector
#' @export
#'
#' @examples
#' names2val(c("Cylinders" = "cyl", "Transmission" = "am", "Gears" = "gear"))
names2val <- function(data) {
  setNames(names(data), data)
}

ensure_ends_with <- function(x, end) {
  if (isTRUE(endsWith(x, end))) {
    return(x)
  } else {
    return(paste0(x, end))
  }
}

# check_cut_type <- function(variable, method, source = cut_methods()){
#
# }

#' Convenient wrapper to get quantile borders by supplying number of quantiles
#'
#' @param x numeric variable
#' @param n number of quantiles. Numeric.
#' @param ... arguments passed to stats::quantile
#'
#' @returns factor
#' @export
#'
#' @examples
#' mtcars$mpg |> quantile_borders(3)
#' mtcars |> dplyr::mutate(mpg_cut = FreesearchR::cut_var(x = mpg, breaks = FreesearchR::quantile_borders(x = mpg, n = 3L), include.lowest = TRUE, right = FALSE))
quantile_borders <- function(x, n, ...) {
  probs <- seq(0, 1, 1 / n)
  dots <- list(...)
  parameters <- modifyList(dots, list(x = x, probs = probs))
  do.call(quantile, parameters)
}


#' Detect key slider parameters from numeric vector
#'
#' @description
#' Allows to set a maximum number of steps as a guard rail
#'
#'
#' @param x numeric vector
#' @param max_steps maximum number of steps. Deafult is 100.
#'
#' @returns list of slider input variables
#'
#' @examples
#' # Examples
#' detect_slider_params(c(4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20))
#' detect_slider_params(0:10000)
#' detect_slider_params(c(1.5, 2.5, 3.5, 4.5, 5.5))
#' detect_slider_params(c(0.006, 100))
detect_slider_params <- function(x, max_steps = 100) {
  x_clean <- x[!is.na(x)]

  if (length(x_clean) == 0) {
    return(list(min = 0, max = 1, step = 0.01, value = c(0, 1)))
  }

  x_min <- min(x_clean)
  x_max <- max(x_clean)
  data_range <- x_max - x_min

  # Handle constant vector
  if (data_range == 0) {
    return(list(min = x_min, max = x_max, step = 0.1, value = x_min))
  }

  # Detect precision from data
  prec <- detect_precision(x_clean)

  # If precision is meaningful (>= 0), use it
  if (!is.na(prec) && prec >= 0) {
    step <- 10^(-prec)
  } else {
    # No meaningful precision — derive from range
    target_steps <- 20
    step <- data_range / target_steps
    step <- round_to_nice(step)
  }

  # Ensure step is reasonable relative to range
  # Minimum: at least 2 steps, Maximum: max_steps steps
  min_step <- data_range / max_steps
  max_step <- data_range / 2

  step <- max(min_step, min(step, max_step))

  # Round step to a "nice" number
  step <- round_to_nice(step)

  list(
    min = x_min,
    max = x_max,
    step = step
  )
}

#' Round steps to nice values
#'
#' @param x numeric vector.
#'
#' @returns numeric vector.
#'
#' @examples
#' round_to_nice(0.003)       # 0.005
#' round_to_nice(0.007)       # 0.01
#' round_to_nice(0.023)       # 0.05
#' round_to_nice(0.067)       # 0.1
#' round_to_nice(0.15)        # 0.2
#' round_to_nice(0.45)        # 0.5
#' round_to_nice(1.23)        # 1
#' round_to_nice(2.7)         # 5
#' round_to_nice(8.5)         # 10
#' round_to_nice(23)          # 25
#' round_to_nice(67)          # 100
#' round_to_nice(150)         # 200
#' round_to_nice(450)         # 500
#' round_to_nice(1234)        # 1000
#' round_to_nice(3500)        # 5000
round_to_nice <- function(x) {
  if (x == 0) {
    return(1)
  }

  magnitude <- 10^floor(log10(x))
  normalized <- x / magnitude

  if (normalized <= 1) {
    return(magnitude)
  }
  if (normalized <= 1.5) {
    return(1.5 * magnitude)
  }
  if (normalized <= 2) {
    return(2 * magnitude)
  }
  if (normalized <= 2.5) {
    return(2.5 * magnitude)
  }
  if (normalized <= 3) {
    return(3 * magnitude)
  }
  if (normalized <= 4) {
    return(4 * magnitude)
  }
  if (normalized <= 5) {
    return(5 * magnitude)
  }
  if (normalized <= 6) {
    return(6 * magnitude)
  }
  if (normalized <= 8) {
    return(8 * magnitude)
  }
  return(10 * magnitude)
}

#' Detect the true precision of a vector
#'
#' @param x numeric vector
#'
#' @returns numeric vector of length 1.
#' @export
#'
#' @examples
#' detect_precision(c(1, 2, 3, 4))           # 0  (integers)
#' detect_precision(c(1.5, 2.5, 3.5))         # 1  (one decimal)
#' detect_precision(c(1.23, 4.56, 7.89))      # 2  (two decimals)
#' detect_precision(c(0.001, 0.002, 0.003))   # 3  (three decimals)
#' detect_precision(c(1.2345, 2.3456))        # 4  (four decimals)
#' detect_precision(c(100, 200, 300))         # 0  (integers, large values)
#' detect_precision(c(0.1, 0.2, 0.3))         # 1  (one decimal)
#' detect_precision(c(0.0001, 0.0002))        # 4  (four decimals)
detect_precision <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) {
    return(NA_real_)
  }

  x_rounded <- round(x, 10)
  ux <- sort(unique(x_rounded))

  if (length(ux) <= 1) {
    if (x_rounded[1] == floor(x_rounded[1])) {
      return(0L)
    }
    s <- format(abs(x_rounded[1]), scientific = FALSE, trim = TRUE)
    parts <- strsplit(s, "\\.")[[1]]
    if (length(parts) == 1) {
      return(0L)
    }
    return(nchar(sub("0+$", "", parts[2])))
  }

  min_diff <- min(diff(ux))
  -floor(log10(min_diff))
}
