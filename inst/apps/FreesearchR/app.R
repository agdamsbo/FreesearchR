

########
#### Current file: /var/folders/9l/xbc19wxx0g79jdd2sf_0v291mhwh7f/T//RtmppfFHGZ/file1530f7efbf97f.R 
########

i18n_path <- system.file("translations", package = "FreesearchR")


########
#### Current file: /Users/au301842/FreesearchR/app/libs.R 
########

library(shiny)
library(shinyjs)
# library(methods)
# library(readr)
# library(MASS)
# library(stats)
# library(gt)
# library(openxlsx2)
# library(haven)
# library(readODS)
# library(bslib)
# library(assertthat)
library(dplyr)
# library(quarto)
# library(here)
# library(broom)
# library(broom.helpers)
# library(easystats)
# library(patchwork)
# library(DHARMa)
# library(apexcharter)
library(toastui)
library(datamods)
# library(IDEAFilter)
library(shinyWidgets)
# library(DT)
# library(data.table)
library(gtsummary)
library(bsicons)
library(rlang)
# library(phosphoricons)
library(shiny.i18n)
library(fontawesome)

# print(list.files("www/fonts/montserrat", full.names = TRUE))

## Translation init
i18n <- shiny.i18n::Translator$new(translation_csvs_path = i18n_path)

# i18n <- shiny.i18n::Translator$new(translation_csvs_path = here::here("inst/translations/"))
i18n$set_translation_language("en")


########
#### Current file: /Users/au301842/FreesearchR/app/functions.R 
########



########
#### Current file: /Users/au301842/FreesearchR/R//app_version.R 
########

app_version <- function()'26.12.6'


########
#### Current file: /Users/au301842/FreesearchR/R//baseline_table.R 
########

#' Print a flexible baseline characteristics table
#'
#' @param data data set
#' @param fun.args list of arguments passed to
#' @param fun function to
#' @param vars character vector of variables to include
#'
#' @return object of standard class for fun
#' @export
#'
#' @examples
#' mtcars |> baseline_table()
#' mtcars |> baseline_table(fun.args = list(by = "gear"))
baseline_table <- function(data,
                           fun.args = NULL,
                           fun = gtsummary::tbl_summary,
                           vars = NULL) {
  out <- do.call(fun, c(list(data = data), fun.args))
  return(out)
}



#' Create a baseline table
#'
#' @param data data
#' @param ... passed as fun.arg to baseline_table()
#' @param add.p add comparison/p-value
#' @param add.overall add overall column
#' @param by.var specify stratification variable
#' @param theme set table theme
#' @param detail_level specify detail level. Either "minimal" or "extended".
#'
#' @returns gtsummary table list object
#' @export
#'
#' @examples
#' mtcars |> create_baseline(by.var = "gear", add.p = "yes" == "yes")
#' mtcars |> create_baseline(by.var = "gear", detail_level = "extended")
#' mtcars |> create_baseline(by.var = "gear", detail_level = "extended",type = list(gtsummary::all_dichotomous() ~ "categorical"),theme="nejm")
#'
#' create_baseline(default_parsing(mtcars), by.var = "am", add.p = FALSE, add.overall = FALSE, theme = "lancet")
create_baseline <- function(data,
                            ...,
                            by.var,
                            add.p = FALSE,
                            add.diff = FALSE,
                            add.overall = FALSE,
                            theme = c("jama", "lancet", "nejm", "qjecon"),
                            detail_level = c("minimal", "extended"),
                            drop_empty = FALSE) {
  theme <- match.arg(theme)

  detail_level <- match.arg(detail_level)

  if (by.var == "none" | !by.var %in% names(data)) {
    by.var <- NULL
  }

  ## These steps are to handle logicals/booleans, that messes up the order of columns
  ## Has been reported and should be fixed soon (02042025)

  if (!is.null(by.var)) {
    if (identical("logical", class(data[[by.var]]))) {
      data[by.var] <- as.character(data[[by.var]])
    }
  }

  suppressMessages(gtsummary::theme_gtsummary_journal(journal = theme))

  args <- list(...)

  if (!any(hasName(args, c("type", "statistic")))) {
    if (detail_level == "extended") {
      args <-
        modifyList(args, list(
          type = list(
            gtsummary::all_continuous() ~ "continuous2",
            gtsummary::all_dichotomous() ~ "categorical"
          ),
          statistic = list(
            gtsummary::all_continuous() ~ c("{median} ({p25}, {p75})", "{mean} ({sd})", "{min}, {max}")
          )
        ))
    }
  }

  if (isTRUE(drop_empty)) {
    ## Drops empty levels if minimal
    data <- data |> REDCapCAST::fct_drop()
  }

  parameters <- list(data = data, fun.args = purrr::list_flatten(list(by = by.var, args)))

  out <- do.call(baseline_table, parameters)

  if (!is.null(by.var)) {
    if (isTRUE(add.overall)) {
      out <- out |> gtsummary::add_overall()
    }
    if (isTRUE(add.p)) {
      out <- out |>
        gtsummary::add_p() |>
        gtsummary::bold_p()
    }
    if (isTRUE(add.diff)) {
      out <- out |>
        gtsummary::add_difference()
    }
  }

  out
}


########
#### Current file: /Users/au301842/FreesearchR/R//contrast_text.R 
########

#' @title Contrast Text Color
#' @description Calculates the best contrast text color for a given
#' background color.
#' @param background A hex/named color value that represents the background.
#' @param light_text A hex/named color value that represents the light text
#' color.
#' @param dark_text A hex/named color value that represents the dark text color.
#' @param threshold A numeric value between 0 and 1 that is used to determine
#' the luminance threshold of the background color for text color.
#' @param method A character string that specifies the method for calculating
#' the luminance. Three different methods are available:
#' c("relative","perceived","perceived_2")
#' @param ... parameter overflow. Ignored.
#' @details
#' This function aids in deciding the font color to print on a given background.
#' The function is based on the example provided by teppo:
#' https://stackoverflow.com/a/66669838/21019325.
#' The different methods provided are based on the methods outlined in the
#' StackOverflow thread:
#' https://stackoverflow.com/questions/596216/formula-to-determine-perceived-brightness-of-rgb-color
#' @return A character string that contains the best contrast text color.
#' @examples
#' contrast_text(c("#F2F2F2", "blue"))
#'
#' contrast_text(c("#F2F2F2", "blue"), method="relative")
#' @export
#'
#'
contrast_text <- function(background,
                          light_text = 'white',
                          dark_text = 'black',
                          threshold = 0.5,
                          method = "perceived_2",
                          ...) {
  if (method == "relative") {
    luminance <-
      c(c(.2126, .7152, .0722) %*% grDevices::col2rgb(background) / 255)
  } else if (method == "perceived") {
    luminance <-
      c(c(.299, .587, .114) %*% grDevices::col2rgb(background) / 255)
  } else if (method == "perceived_2") {
    luminance <- c(sqrt(colSums((
      c(.299, .587, .114) * grDevices::col2rgb(background)
    ) ^ 2)) / 255)
  }

  ifelse(luminance < threshold,
         light_text,
         dark_text)
}


########
#### Current file: /Users/au301842/FreesearchR/R//correlations-module.R 
########

#' Data correlations evaluation module
#'
#' @param id Module id. (Use 'ns("id")')
#'
#' @name data-correlations
#' @returns Shiny ui module
#' @export
data_correlations_ui <- function(id, ...) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::textOutput(outputId = ns("suggest")),
    shiny::plotOutput(outputId = ns("correlation_plot"), ...)
  )
}


#'
#' @param id id
#' @param data data
#' @param include.class character vector of classes to include. Default is NULL
#' @param cutoff numeric
#' @param warning_str Character string. Exposed to allow dynamic translations
#' @param warning_no_str Character string. Exposed to allow dynamic translations
#' @param and_strCharacter string. Exposed to allow dynamic translations
#' @param ... arguments passed to toastui::datagrid
#'
#' @name data-correlations
#' @returns shiny server module
#' @export
data_correlations_server <- function(id,
                                     data,
                                     include.class = NULL,
                                     cutoff = .7,
                                     warning_str = i18n$t("The following variable pairs are highly correlated: {sentence_paste(.x,and_str)}.\nConsider excluding one {more}from the dataset to ensure variables are independent."),
                                     warning_no_str = i18n$t("No variables have a correlation measure above the threshold."),
                                     and_str = i18n$t("and"),
                                     ...) {
  shiny::moduleServer(
    id = id,
    module = function(input, output, session) {
      # ns <- session$ns

      rv <- shiny::reactiveValues(
        data = NULL,
        pairs = NULL
      )

      rv$data <- shiny::reactive({
        shiny::req(data)
        if (!is.null(include.class)) {
          filter <- sapply(data(), class) %in% include.class
          out <- data()[filter]
        } else {
          out <- data()
        }
        # out |> dplyr::mutate(dplyr::across(tidyselect::everything(),as.numeric))
        sapply(out, as.numeric)
        # as.numeric()
      })

      # rv <- list()
      # rv$data <- mtcars

      rv$pairs <- shiny::reactive({
        shiny::req(rv$data)
        shiny::req(cutoff)
        # tryCatch(
        #   {
        correlation_pairs(rv$data(), threshold = cutoff())
        #   },
        #   error = function(err) {
        #     showNotification(paste0(i18n$t("The following error occured on determining correlations: "), err), type = "err")
        #   }
        # )
      })

      output$suggest <- shiny::renderPrint({
        shiny::req(rv$data)
        shiny::req(cutoff)
        pairs <- rv$pairs()

        more <- ifelse(nrow(pairs) > 1, i18n$t("from each pair"), "")

        if (nrow(pairs) == 0) {
          out <- glue::glue(warning_no_str)
        } else {
          out <- pairs |>
            apply(1, \(.x){
              glue::glue("'{.x[1]}'x'{.x[2]}' ({round(as.numeric(.x[3]),2)})")
            }) |>
            (\(.x){
              glue::glue(warning_str)
            })()
        }
        out
      })

      output$correlation_plot <- shiny::renderPlot({
        ggcorrplot::ggcorrplot(cor(rv$data())) +
          # ggplot2::theme_void() +
          ggplot2::theme(
            # legend.position = "none",
            legend.title = ggplot2::element_text(size = 20),
            legend.text = ggplot2::element_text(size = 14),
            # panel.grid.major = element_blank(),
            # panel.grid.minor = element_blank(),
            # axis.text.y = element_blank(),
            # axis.title.y = element_blank(),
            axis.text.x = ggplot2::element_text(size = 20),
            axis.text.y = ggplot2::element_text(size = 20),
            # text = element_text(size = 5),
            # plot.title = element_blank(),
            # panel.background = ggplot2::element_rect(fill = "white"),
            # plot.background = ggplot2::element_rect(fill = "white"),
            panel.border = ggplot2::element_blank()
          )
        # psych::pairs.panels(rv$data())
      })

      return(shiny::isolate(rv$pairs))
    }
  )
}


#' Determine significant correlations in the data set
#'
#' @param data data.frame
#' @param threshold correlation threshold
#'
#' @returns data.frame
#' @export
#'
#' @examples
#' correlation_pairs(mtcars)
#' correlation_pairs(mtcars,.9)
#' correlation_pairs(mtcars[c(1:4),])
correlation_pairs <- function(data, threshold = .8) {
  data <- as.data.frame(data)[!sapply(as.data.frame(data), is.character)]
  data <- sapply(data, \(.x)if (is.factor(.x)) as.numeric(.x) else .x) |> as.data.frame()
  # data <- data |> dplyr::mutate(dplyr::across(dplyr::where(is.factor), as.numeric))
  if (nrow(data) > 4) {
    cor <- Hmisc::rcorr(as.matrix(data))
    r <- cor$r %>% as.table()
    d <- r |>
      as.data.frame() |>
      dplyr::filter(abs(Freq) > threshold, Freq != 1)
  } else {
    expand.grid(names(data),names(data))
    d <- data.frame(matrix(ncol = 3))
    d <- d[!is.na(d[3]),]
  }

  d[1:2] |>
    apply(1, \(.x){
      sort(unname(.x))
    },
    simplify = logical(1)
    ) |>
    duplicated() |>
    (\(.x){
      d[!.x, ]
    })() |>
    setNames(c("var1", "var2", "cor"))
}

sentence_paste <- function(data, and.str = "and") {
  and.str <- gsub(" ", "", and.str)
  if (length(data) < 2) {
    data
  } else if (length(data) == 2) {
    paste(data, collapse = glue::glue(" {and.str} "))
  } else if (length(data) > 2) {
    paste(paste(data[-length(data)], collapse = ", "), data[length(data)], sep = glue::glue(" {and.str} "))
  }
}


########
#### Current file: /Users/au301842/FreesearchR/R//create-column-mod.R 
########

#' @title Create new column
#'
#' @description
#' This module allow to enter an expression to create a new column in a `data.frame`.
#'
#'
#' @param id Module's ID.
#'
#' @return A [shiny::reactive()] function returning the data.
#'
#' @note User can only use a subset of function: `r paste(list_allowed_operations(), collapse=", ")`.
#'  You can add more operations using the `allowed_operations` argument, for  example if you want to allow to use package lubridate, you can do:
#'  ```r
#'  c(list_allowed_operations(), getNamespaceExports("lubridate"))
#'  ```
#'
#' @export
#'
#' @importFrom htmltools tagList tags css
#'
#' @name create-column
#'
#' @example examples/create_column_module_demo.R
create_column_ui <- function(id) {
  ns <- NS(id)
  htmltools::tagList(
    # datamods:::html_dependency_datamods(),
    # html_dependency_FreesearchR(),
    shiny::tags$head(
      shiny::tags$link(
        rel = "stylesheet",
        type = "text/css",
        href = "FreesearchR/inst/assets/css/FreesearchR.css"
      )
    ),
    fluidRow(
      column(
        width = 6,
        textInput(
          inputId = ns("new_column"),
          label = i18n$t("New column name:"),
          value = "new_column1",
          width = "100%"
        )
      ),
      column(
        width = 6,
        shinyWidgets::virtualSelectInput(
          inputId = ns("group_by"),
          label = i18n$t("Group calculation by:"),
          choices = NULL,
          multiple = TRUE,
          disableSelectAll = TRUE,
          hasOptionDescription = TRUE,
          width = "100%"
        )
      )
    ),
    shiny::textAreaInput(
      inputId = ns("expression"),
      label = i18n$t("Enter an expression to define new column:"),
      value = "",
      width = "100%",
      rows = 6
    ),
    tags$i(
      class = "d-block",
      phosphoricons::ph("info"),
      i18n$t("Click on a column name to add it to the expression:")
    ),
    uiOutput(outputId = ns("columns")),
    uiOutput(outputId = ns("feedback")),
    tags$div(
      style = htmltools::css(
        display = "grid",
        gridTemplateColumns = "3fr 1fr",
        columnGap = "10px",
        margin = "10px 0"
      ),
      actionButton(
        inputId = ns("compute"),
        label = tagList(
          phosphoricons::ph("pencil", weight = "bold"),
          i18n$t("Create variable")
        ),
        class = "btn-outline-primary",
        width = "100%"
      ),
      actionButton(
        inputId = ns("remove"),
        label = tagList(
          phosphoricons::ph("x-circle", weight = "bold"),
          i18n$t("Cancel")
        ),
        class = "btn-outline-danger",
        width = "100%"
      )
    )
  )
}

#' @param data_r A [shiny::reactive()] function returning a `data.frame`.
#' @param allowed_operations A `list` of allowed operations, see below for details.
#'
#' @export
#'
#' @rdname create-column
#'
create_column_server <- function(
  id,
  data_r = reactive(NULL),
  allowed_operations = list_allowed_operations()
) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns

      info_alert <- shinyWidgets::alert(
        status = "info",
        phosphoricons::ph("question"),
        i18n$t(
          "Choose a name for the column to be created or modified, then enter an expression before clicking on the button below to create the variable, or cancel to exit without saving anything."
        ),
        i18n$t(
          "Creating a new variable based on an existing variable without applying any code will just copy the existing variable."
        )
      )

      rv <- reactiveValues(
        data = NULL,
        feedback = info_alert
      )

      observeEvent(input$hidden, rv$feedback <- info_alert)

      bindEvent(
        observe({
          data <- data_r()
          shinyWidgets::updateVirtualSelect(
            inputId = "group_by",
            choices = make_choices_with_infos(data)
          )
        }),
        data_r(),
        input$hidden
      )

      observeEvent(data_r(), rv$data <- data_r())

      output$feedback <- renderUI(rv$feedback)

      output$columns <- renderUI({
        data <- req(rv$data)
        mapply(
          label = names(data),
          data = data,
          FUN = btn_column,
          MoreArgs = list(inputId = ns("add_column")),
          SIMPLIFY = FALSE
        )
      })

      observeEvent(input$add_column, {
        updateTextAreaInput(
          session = session,
          inputId = "expression",
          value = paste0(input$expression, input$add_column)
        )
      })

      observeEvent(input$new_column, {
        if (input$new_column == "") {
          rv$feedback <- shinyWidgets::alert(
            status = "warning",
            phosphoricons::ph("warning"),
            i18n$t("New column name cannot be empty")
          )
        }
      })

      observeEvent(input$remove, {
        rv$data[[input$new_column]] <- NULL
      })
      observeEvent(input$compute, {
        rv$feedback <- try_compute_column(
          expression = input$expression,
          name = input$new_column,
          rv = rv,
          allowed_operations = allowed_operations,
          by = input$group_by
        )
      })

      return(reactive(rv$data))
    }
  )
}

#' @export
#'
#' @rdname create-column
# @importFrom methods getGroupMembers
allowed_operations <- function() {
  list(
    "Misc" = c("(", "c", ":", "~"),
    # getGroupMembers("Arith"),
    "Arithmetics" = c("+", "-", "*", "^", "%%", "%/%", "/"),
    # getGroupMembers("Compare"),
    "Compare" = c("==", ">", "<", "!=", "<=", ">="),
    # getGroupMembers("Logic"),
    "Logic" = c("&", "|", "is.na", "ifelse", "any", "all"),
    # getGroupMembers("Math"),
    "Math" = c(
      "abs",
      "sign",
      "sqrt",
      "ceiling",
      "floor",
      "trunc",
      "cummax",
      "cummin",
      "cumprod",
      "cumsum",
      "exp",
      "expm1",
      "log",
      "log10",
      "log2",
      "log1p",
      "cos",
      "cosh",
      "sin",
      "sinh",
      "tan",
      "tanh",
      "acos",
      "acosh",
      "asin",
      "asinh",
      "atan",
      "atanh",
      "cospi",
      "sinpi",
      "tanpi",
      "gamma",
      "lgamma",
      "digamma",
      "trigamma",
      "round",
      "signif"
    ),
    # getGroupMembers("Math2"),
    # c("round", "signif"),
    # getGroupMembers("Summary"),
    "Summary" = c(
      "max",
      "min",
      "range",
      "prod",
      "sum",
      "length",
      "pmin",
      "pmax",
      "mean"
    ),
    "Text" = c(
      "paste",
      "paste0",
      "substr",
      "nchar",
      "trimws",
      "gsub",
      "sub",
      "grepl"
    ),
    "Class" = c(
      "as.numeric",
      "as.character",
      "as.integer",
      "as.Date",
      "as.POSIXct",
      "as.factor",
      "factor"
    )
  )
}

list_allowed_operations <- function(data = allowed_operations()) {
  Reduce(c, data)
}


#' @inheritParams shiny::modalDialog
#' @export
#'
#' @importFrom shiny showModal modalDialog textInput
#' @importFrom htmltools tagList
#'
#' @rdname create-column
modal_create_column <- function(
  id,
  title = i18n$t("Create a new column"),
  easyClose = TRUE,
  size = "l",
  footer = NULL
) {
  ns <- NS(id)
  showModal(modalDialog(
    title = tagList(title, datamods:::button_close_modal()),
    create_column_ui(id),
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

#' @inheritParams shinyWidgets::WinBox
#' @export
#'
#' @importFrom shinyWidgets WinBox wbOptions wbControls
#' @importFrom htmltools tagList
#' @rdname create-column
winbox_create_column <- function(
  id,
  title = i18n$t("Create a new column"),
  options = shinyWidgets::wbOptions(),
  controls = shinyWidgets::wbControls()
) {
  ns <- NS(id)
  WinBox(
    title = title,
    ui = tagList(
      create_column_ui(id),
      tags$div(
        style = "display: none;",
        textInput(
          inputId = ns("hidden"),
          label = NULL,
          value = datamods:::genId()
        )
      )
    ),
    options = modifyList(
      shinyWidgets::wbOptions(height = "550px", modal = TRUE),
      options
    ),
    controls = controls,
    auto_height = FALSE
  )
}


try_compute_column <- function(
  expression,
  name,
  rv,
  allowed_operations,
  by = NULL
) {
  parsed <- try(parse(text = expression, keep.source = FALSE), silent = TRUE)
  if (inherits(parsed, "try-error")) {
    return(datamods:::alert_error(attr(parsed, "condition")$message))
  }
  funs <- unlist(
    c(extract_calls(parsed), lapply(parsed, extract_calls)),
    recursive = TRUE
  )
  if (!are_allowed_operations(funs, allowed_operations)) {
    return(datamods:::alert_error(i18n$t("Some operations are not allowed")))
  }
  if (!isTruthy(by)) {
    result <- try(
      rlang::eval_tidy(rlang::parse_expr(expression), data = rv$data),
      silent = TRUE
    )
  } else {
    result <- try(
      {
        dt <- as.data.table(rv$data)
        new_col <- NULL
        dt[,
          new_col := rlang::eval_tidy(
            rlang::parse_expr(expression),
            data = .SD
          ),
          by = by
        ]
        dt$new_col
      },
      silent = TRUE
    )
  }
  if (inherits(result, "try-error")) {
    return(alert_error(attr(result, "condition")$message))
  }
  adding_col <- try(rv$data[[name]] <- result, silent = TRUE)
  if (inherits(adding_col, "try-error")) {
    return(alert_error(attr(adding_col, "condition")$message))
  }
  code <- if (!isTruthy(by)) {
    rlang::call2(
      "mutate",
      !!!rlang::set_names(list(rlang::parse_expr(expression)), name),
      .ns = "dplyr"
    )
  } else {
    rlang::call2(
      "mutate",
      !!!rlang::set_names(list(rlang::parse_expr(expression)), name),
      !!!list(.by = rlang::expr(c(!!!rlang::syms(by))))
    )
  }
  attr(rv$data, "code") <- Reduce(
    f = function(x, y) rlang::expr(!!x %>% !!y),
    x = c(attr(rv$data, "code"), code)
  )
  shinyWidgets::alert(
    status = "success",
    phosphoricons::ph("check"),
    i18n$t("Column added!")
  )
}

are_allowed_operations <- function(x, allowed_operations) {
  all(
    x %in% allowed_operations
  )
}


extract_calls <- function(exp) {
  if (is.call(exp)) {
    return(list(
      as.character(exp[[1L]]),
      lapply(exp[-1L], extract_calls)
    ))
  }
}

alert_error <- function(text) {
  alert(
    status = "danger",
    phosphoricons::ph("bug"),
    text
  )
}


btn_column <- function(label, data, inputId) {
  icon <- get_var_icon(data, "class")
  type <- data_type(data)
  tags$button(
    type = "button",
    class = paste0("btn btn-column-", type),
    style = htmltools::css(
      "--bs-btn-padding-y" = ".25rem",
      "--bs-btn-padding-x" = ".5rem",
      "--bs-btn-font-size" = ".75rem",
      "margin-bottom" = "5px"
    ),
    if (!is.null(icon)) icon,
    label,
    onclick = sprintf(
      "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
      inputId,
      label
    )
  )
}

make_choices_with_infos <- function(data) {
  lapply(
    X = seq_along(data),
    FUN = function(i) {
      nm <- names(data)[i]
      values <- data[[nm]]
      icon <- get_var_icon(values, "class")
      description <- if (is.atomic(values)) {
        paste(i18n$t("Unique values:"), data.table::uniqueN(values))
      } else {
        ""
      }
      list(
        label = htmltools::doRenderTags(tagList(
          icon,
          nm
        )),
        value = nm,
        description = description
      )
    }
  )
}


########
#### Current file: /Users/au301842/FreesearchR/R//custom_SelectInput.R 
########

#' A selectizeInput customized for data frames with column labels
#'
#' @description
#' Copied and modified from the IDEAFilter package
#' Adds the option to select "none" which is handled later
#'
#' @param inputId passed to \code{\link[shiny]{selectizeInput}}
#' @param label passed to \code{\link[shiny]{selectizeInput}}
#' @param data \code{data.frame} object from which fields should be populated
#' @param selected default selection
#' @param ... passed to \code{\link[shiny]{selectizeInput}}
#' @param col_subset a \code{vector} containing the list of allowable columns to select
#' @param placeholder passed to \code{\link[shiny]{selectizeInput}} options
#' @param onInitialize passed to \code{\link[shiny]{selectizeInput}} options
#' @param none_label label for "none" item
#' @param maxItems max number of items
#'
#' @return a \code{\link[shiny]{selectizeInput}} dropdown element
#'
#' @importFrom shiny selectizeInput
#' @export
#'
columnSelectInput <- function(inputId,
                              label,
                              data,
                              selected = "",
                              ...,
                              col_subset = NULL,
                              placeholder = "",
                              onInitialize,
                              none_label = "No variable selected",
                              maxItems = NULL) {
  datar <- if (is.reactive(data))
    data
  else
    reactive(data)
  col_subsetr <- if (is.reactive(col_subset))
    col_subset
  else
    reactive(col_subset)

  labels <- Map(function(col) {
    json <- sprintf(
      IDEAFilter:::strip_leading_ws(
        '
    {
      "name": "%s",
      "label": "%s",
      "dataclass": "%s",
      "datatype": "%s"
    }'
      ),
      col,
      attr(datar()[[col]], "label") %||% "",
      short_class(datar()[[col]]),
      # IDEAFilter:::get_dataFilter_class(datar()[[col]]),
      data_type(datar()[[col]])
    )
  }, col = names(datar()))

  if (!"none" %in% names(datar())) {
    labels <- c("none" = list(
      sprintf(
        '\n    {\n      \"name\": \"none\",\n      \"label\": \"%s\",\n      \"dataclass\": \"\",\n      \"datatype\": \"\"\n    }',
        none_label
      )
    ), labels)
    choices <- setNames(names(labels), labels)
    choices <- choices[match(if (length(col_subsetr()) == 0 ||
                                 isTRUE(col_subsetr() == ""))
      names(datar())
      else
        col_subsetr(), choices)]
  } else {
    choices <- setNames(names(datar()), labels)
    choices <- choices[match(if (length(col_subsetr()) == 0 ||
                                 isTRUE(col_subsetr() == ""))
      choices
      else
        col_subsetr(), choices)]
  }

  shiny::selectizeInput(
    inputId = inputId,
    label = label,
    choices = choices,
    selected = selected,
    ...,
    options = c(list(
      render = I(
        "{
        // format the way that options are rendered
        option: function(item, escape) {
          item.data = JSON.parse(item.label);
          return '<div style=\"padding: 3px 12px\">' +
                   '<div><strong>' +
                      escape(item.data.name) + ' ' +
                      '</strong>' +
                      (item.data.dataclass != '' ?
                      '<span style=\"opacity: 0.9;\"><code style=\"color: black;\"> ' +
                        item.data.dataclass +
                      '</code></span>' : '' ) + ' ' +
                      (item.data.datatype != '' ?
                      '<span style=\"opacity: 0.9;\"><code style=\"color: black;\"> ' +
                        item.data.datatype +
                      '</code></span>' : '' ) +
                   '</div>' +
                   (item.data.label != '' ? '<div style=\"line-height: 1em;\"><small>' + escape(item.data.label) + '</small></div>' : '') +
                 '</div>';
        },

        // avoid data vomit splashing on screen when an option is selected
        item: function(item, escape) {
        item.data = JSON.parse(item.label);
        return '<div>' +
                 escape(item.data.name) +
               '</div>';
        }
      }"
      )
    ), if (!is.null(maxItems))
      list(maxItems = maxItems))
  )
}


#' A selectizeInput customized for named vectors
#'
#' @param inputId passed to \code{\link[shiny]{selectizeInput}}
#' @param label passed to \code{\link[shiny]{selectizeInput}}
#' @param choices A named \code{vector} from which fields should be populated
#' @param selected default selection
#' @param ... passed to \code{\link[shiny]{selectizeInput}}
#' @param placeholder passed to \code{\link[shiny]{selectizeInput}} options
#' @param onInitialize passed to \code{\link[shiny]{selectizeInput}} options
#'
#' @returns a \code{\link[shiny]{selectizeInput}} dropdown element
#' @export
#'
#' @examples
#' if (shiny::interactive()) {
#'   shinyApp(
#'     ui = fluidPage(
#'       shiny::uiOutput("select"),
#'       tableOutput("data")
#'     ),
#'     server = function(input, output) {
#'       output$select <- shiny::renderUI({
#'         vectorSelectInput(
#'           inputId = "variable", label = "Variable:",
#'           data = c(
#'             "Cylinders" = "cyl",
#'             "Transmission" = "am",
#'             "Gears" = "gear"
#'           )
#'         )
#'       })
#'
#'       output$data <- renderTable(
#'         {
#'           mtcars[, c("mpg", input$variable), drop = FALSE]
#'         },
#'         rownames = TRUE
#'       )
#'     }
#'   )
#' }
vectorSelectInput <- function(inputId,
                              label,
                              choices,
                              selected = "",
                              ...,
                              placeholder = "",
                              onInitialize) {
  datar <- if (shiny::is.reactive(choices))
    data
  else
    shiny::reactive(choices)

  labels <- sprintf(
    IDEAFilter:::strip_leading_ws('
    {
      "name": "%s",
      "label": "%s"
    }'),
    datar(),
    names(datar()) %||% ""
  )

  choices_new <- stats::setNames(datar(), labels)

  shiny::selectizeInput(
    inputId = inputId,
    label = label,
    choices = choices_new,
    selected = selected,
    ...,
    options = c(list(
      render = I(
        "{
        // format the way that options are rendered
        option: function(item, escape) {
          item.data = JSON.parse(item.label);
          return '<div style=\"padding: 3px 12px\">' +
                   '<div><strong>' +
                      escape(item.data.name) + ' ' +
                   '</strong></div>' +
                   (item.data.label != '' ? '<div style=\"line-height: 1em;\"><small>' + escape(item.data.label) + '</small></div>' : '') +
                 '</div>';
        },

        // avoid data vomit splashing on screen when an option is selected
        item: function(item, escape) {
        item.data = JSON.parse(item.label);
        return '<div>' +
                 escape(item.data.name) +
               '</div>';
        }
      }"
      )
    ))
  )
}


#' A selectizeInput customized for named vectors of color names supported by
#' \code{\link{generate_colors}}
#'
#' @param inputId passed to \code{\link[shiny]{selectizeInput}}
#' @param label passed to \code{\link[shiny]{selectizeInput}}
#' @param choices A named \code{vector} from which fields should be populated
#' @param selected default selection
#' @param previews number of preview colors. Default is 4.
#' @param ... passed to \code{\link[shiny]{selectizeInput}}
#' @param placeholder passed to \code{\link[shiny]{selectizeInput}} options
#' @param onInitialize passed to \code{\link[shiny]{selectizeInput}} options
#'
#' @returns a \code{\link[shiny]{selectizeInput}} dropdown element
#' @export
#'
#' @examples
#' if (shiny::interactive()) {
#'top_palettes <- c(
#'"Perceptual (blue-yellow)"   = "viridis",
#'"Perceptual (fire)"          = "plasma",
#'"Colour-blind friendly"      = "Okabe-Ito",
#'"Qualitative (bold)"         = "Dark 2",
#'"Qualitative (paired)"       = "Paired",
#'"Sequential (blues)"         = "Blues",
#'"Diverging (red-blue)"       = "RdBu",
#'"Tableau style"              = "Tableau 10",
#'"Pastel"                     = "Pastel 1",
#'"Rainbow"                    = "rainbow"
#')
#'   shinyApp(
#'     ui = fluidPage(
#'     titlePanel("Color Palette Select Test"),
#'     colorSelectInput(
#'       inputId  = "palette",
#'       label    = "Color palette",
#'       choices  = top_palettes,
#'       selected = "viridis"
#'     ),
#'     verbatimTextOutput("selected")
#'     ),
#'     server = function(input, output, session) {
#'     output$selected <- renderPrint(input$palette)
#'     }
#'   )
#' }
colorSelectInput <- function(inputId,
                             label,
                             choices,
                             selected = NULL,
                             previews = 4,
                             ...,
                             placeholder = "") {
  vals <- if (shiny::is.reactive(choices)) {
    choices()
  } else{
    choices
  }

  swatch_html <- function(palette_name) {
    colors <- tryCatch(
      suppressMessages(generate_colors(previews, palette_name)),
      error = function(e)
        rep("#cccccc", 3)
    )
    # Strip alpha channel to ensure valid 6-digit CSS hex
    colors <- substr(colors, 1, 7)
    paste0(
      sprintf(
        "<span style='display:inline-block;width:12px;height:12px;background:%s;border-radius:2px;margin-right:1px;'></span>",
        colors
      ),
      collapse = ""
    )
  }

  labels <- sprintf(
    '{"name": "%s", "label": "%s", "swatch": "%s"}',
    vals,
    names(vals) %||% "",
    vapply(vals, swatch_html, character(1))
  )

  choices_new <- stats::setNames(vals, labels)

  if (is.null(selected) || selected == "") {
    selected <- vals[[1]]
  }

  shiny::selectizeInput(
    inputId  = inputId,
    label    = label,
    choices  = choices_new,
    selected = selected,
    ...,
    options = list(
      render = I(
        "{
    option: function(item, escape) {
      item.data = JSON.parse(item.label);
      return '<div style=\"padding:3px 12px\">' +
               '<div><strong>' + escape(item.data.name) + '</strong></div>' +
               (item.data.label != '' ? '<div><small>' + escape(item.data.label) + '</small></div>' : '') +
               '<div style=\"margin-top:4px\">' + item.data.swatch + '</div>' +
             '</div>';
    },
    item: function(item, escape) {
      item.data = JSON.parse(item.label);
      return '<div style=\"display:flex;align-items:center;gap:6px\">' +
               '<span>' + escape(item.data.name) + '</span>' +
               item.data.swatch +
             '</div>';
    }
  }"
      ),
      onInitialize = I(
        "function() {
    var self = this;
    self.$control_input.prop('readonly', true);
    self.$control_input.css('cursor', 'default');
    self.$control.css('cursor', 'pointer');
  }"
      )
    )
  )
}


#' Return the class used for dispatch to shiny_vector_filter formatted using
#' pillar
#'
#' @param obj the object whose class for dispatch should be derived
#'
#' @return a pillar formatted class name
#'
#' @importFrom pillar type_sum
#' @keywords internal
#'
#' @examples
#' sapply(datasets::iris,short_class)
#' mtcars |> sapply(short_class)
#' readr::parse_time(c("01:00:20", "03:00:20", "01:20:20", "08:20:20", "21:20:20", "03:02:20")) |> short_class()
#'
short_class <- function(obj) {
  type <- pillar::type_sum(obj)
  if (length(type) == 0L) "unk" else type
}


########
#### Current file: /Users/au301842/FreesearchR/R//cut_var.R 
########

#' Extended cutting function with fall-back to the native base::cut
#'
#' @param x an object inheriting from class "hms"
#' @param ... passed on
#'
#' @export
#' @name cut_var
cut_var <- function(x, ...) {
  UseMethod("cut_var")
}

#' @export
#' @name cut_var
cut_var.default <- function(x, ...) {
  base::cut(x, ...)
}

#' @name cut_var
#'
#' @return factor
#' @export
#'
#' @examples
#' readr::parse_time(c("01:00:20", "03:00:20", "01:20:20", "08:20:20", "21:20:20", "03:02:20")) |> cut_var(2)
#' readr::parse_time(c("01:00:20", "03:00:20", "01:20:20", "08:20:20", "21:20:20", "03:02:20")) |> cut_var("min")
#' readr::parse_time(c("01:00:20", "03:00:20", "01:20:20", "08:20:20", "21:20:20", "03:02:20")) |> cut_var(breaks = "hour")
#' readr::parse_time(c("01:00:20", "03:00:20", "01:20:20", "08:20:20", "21:20:20", "03:02:20")) |> cut_var(breaks = hms::as_hms(c("01:00:00", "03:01:20", "9:20:20")))
#' d_t <- readr::parse_time(c("01:00:20", "03:00:20", "01:20:20", "03:02:20", NA))
#' f <- d_t |> cut_var(2)
#' readr::parse_time(c("01:00:20", "03:00:20", "01:20:20", "03:02:20", NA)) |> cut_var(breaks = lubridate::as_datetime(c(hms::as_hms(levels(f)), hms::as_hms(max(d_t, na.rm = TRUE) + 1))), right = FALSE)
cut_var.hms <- function(x, breaks, ...) {
  ## as_hms keeps returning warnings on tz(); ignored
  suppressWarnings({
    if (hms::is_hms(breaks)) {
      breaks <- lubridate::as_datetime(breaks)
    }
    x <- lubridate::as_datetime(x)
    out <- cut_var.POSIXt(x, breaks = breaks, ...)
    attr(out, which = "brks") <- hms::as_hms(lubridate::as_datetime(attr(
      out,
      which = "brks"
    )))
    attr(
      out,
      which = "levels"
    ) <- as.character(hms::as_hms(lubridate::as_datetime(attr(
      out,
      which = "levels"
    ))))
  })
  out
}

#' @name cut_var
#' @param x an object inheriting from class "POSIXt" or "Date"
#'
#' @export
#' @examples
#' readr::parse_datetime(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20")) |> cut_var(2)
#' readr::parse_datetime(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20")) |> cut_var(breaks = "weekday")
#' readr::parse_datetime(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20")) |> cut_var(breaks = "month_only")
#' readr::parse_datetime(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20")) |> cut_var(breaks = NULL, format = "%A-%H")
#' readr::parse_datetime(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20")) |> cut_var(breaks = NULL, format = "%W")
#' readr::parse_datetime(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20")) |> cut_var(breaks = "week")
#' readr::parse_datetime(c("1992-02-01 01:00:20","1991-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20")) |> cut_var(breaks = NULL, format ="%V")
cut_var.POSIXt <- function(
  x,
  breaks,
  right = FALSE,
  include.lowest = TRUE,
  start.on.monday = TRUE,
  ...
) {
  breaks_o <- breaks
  args <- list(...)

  if (is.numeric(breaks)) {
    breaks <- quantile(
      x,
      probs = seq(0, 1, 1 / breaks),
      right = right,
      include.lowest = include.lowest,
      na.rm = TRUE
    )
  }

  if ("format" %in% names(args)) {
    assertthat::assert_that(is.character(args$format))
    out <- forcats::as_factor(format(x, format = args$format))
  } else if (identical(breaks, "weekday")) {
    ## This is
    ds <- as.Date(1:7) |>
      (\(.x) {
        sort_by(format(.x, "%A"), as.numeric(format(.x, "%w")))
      })()

    if (start.on.monday) {
      ds <- ds[c(7, 1:6)]
    }
    out <- factor(weekdays(x), levels = ds) |> forcats::fct_drop()
  } else if (identical(breaks, "month_only")) {
    ## Simplest way to create a vector of all months in order
    ## which will also follow the locale of the machine
    ms <- paste0("1970-", 1:12, "-01") |>
      as.Date() |>
      months()

    out <- factor(months(x), levels = ms) |> forcats::fct_drop()
  } else if (identical(breaks, "week_only")) {
    ##
    out <- factor(format(x, format = "%V")) |> forcats::fct_drop()

    week_levels <- levels(out)
  } else {
    ## Doesn't really work very well for breaks other than the special character cases as right border is excluded
    out <- base::cut.POSIXt(x, breaks = breaks, right = right, ...) |>
      forcats::fct_drop()
  }

  if (identical(breaks, "week")) {
    week_levels <- levels(out)
    levels(out) <- format(as.Date(week_levels), format = "%Y-%V")
  }

  l <- levels(out)
  if (is.numeric(breaks_o)) {
    l <- breaks
  } else if (
    is.character(breaks) &&
      length(breaks) == 1 &&
      !(identical(breaks, "weekday") | identical(breaks, "month_only"))
  ) {
    if (include.lowest) {
      if (right) {
        l <- c(l, min(as.character(x)))
      } else {
        l <- c(l, max(as.character(x)))
      }
    }
  } else if (length(l) < length(breaks_o)) {
    l <- breaks_o
  }

  attr(out, which = "brks") <- l
  out
}

#' @name cut_var
#' @param x an object inheriting from class "POSIXct"
#' @export
cut_var.POSIXct <- cut_var.POSIXt

#' @name cut_var
#' @param x an object inheriting from class "POSIXct"
#'
#' @export
#' @examples
#' as.Date(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20")) |> cut_var(2)
#' as.Date(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20")) |> cut_var(breaks = "weekday")
#' as.Date(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20")) |> cut_var(format = "%W")
cut_var.Date <- function(x, breaks = NULL, start.on.monday = TRUE, ...) {
  args <- list(...)

  if ("format" %in% names(args)) {
    assertthat::assert_that(is.character(args$format))
    out <- forcats::as_factor(format(x, format = args$format))
  } else if (identical(breaks, "weekday")) {
    ds <- as.Date(1:7) |>
      (\(.x) {
        sort_by(format(.x, "%A"), as.numeric(format(.x, "%w")))
      })()

    if (start.on.monday) {
      ds <- ds[c(7, 1:6)]
    }
    out <- factor(weekdays(x), levels = ds) |> forcats::fct_drop()
  } else if (identical(breaks, "week_only")) {
    ##
    out <- factor(format(x, format = "%V")) |> forcats::fct_drop()
  } else if (identical(breaks, "month_only")) {
    ms <- paste0("1970-", 1:12, "-01") |>
      as.Date() |>
      months()

    out <- factor(months(x), levels = ms) |> forcats::fct_drop()
  } else {
    ## Doesn't really work very well for breaks other than the special character cases as right border is excluded
    out <- base::cut.Date(x, breaks = breaks, ...) |> forcats::fct_drop()
  }

  if (identical(breaks, "week")) {
    week_levels <- levels(out)
    levels(out) <- format(as.Date(week_levels), format = "%Y-%V")
  }

  out
}


#' Simplify a factor to only the top or bottom n levels
#'
#' @param type choose "top" or "bottom". Default is "top".
#'
#' @name cut_var
#'
#' @returns factor
#' @export
#'
#' @examples
#' mtcars$carb |>
#'   as.factor() |>
#'   cut_var(2) |>
#'   table()
#'
#' mtcars$carb |>
#'   as.factor() |>
#'   cut_var(20, "bottom") |>
#'   table()
cut_var.factor <- function(
  x,
  breaks = NULL,
  type = c("top", "bottom"),
  other = "Other",
  ...
) {
  args <- list(...)

  if (is.null(breaks)) {
    return(x)
  }

  type <- match.arg(type)

  tbl <- sort(table(x), decreasing = TRUE)

  if (type == "top") {
    if (length(levels(x)) <= breaks) {
      return(x)
    }
    lvls <- names(tbl[seq_len(breaks)])
  } else if (type == "bottom") {
    freqs_check <- tbl / NROW(x) * 100 < breaks
    if (!any(freqs_check)) {
      return(x)
    }
    lvls <- names(tbl)[!freqs_check]
  }

  # if (other %in% lvls) {
  #   other <- paste(other, "_freesearchr")
  # }

  # Ensure unique new level name
  other <- unique_names(other, lvls)

  ## Relabel and relevel
  out <- forcats::fct_relabel(
    x,
    \(.x) {
      ifelse(.x %in% lvls, .x, other)
    }
  ) |>
    forcats::fct_relevel(lvls, other)

  attr(out, which = "brks") <- breaks
  out
}


#' Subset first part of string to factor
#'
#' @name cut_var
#'
#' @returns factor
#' @export
#'
#' @examples
#' c("Sunday", "This week is short") |> cut_var(breaks = 3)
cut_var.character <- function(
  x,
  breaks = NULL,
  type = c("characters", "words"),
  ...
) {
  args <- list(...)

  if (is.null(breaks)) {
    return(x)
  }

  type <- match.arg(type)

  if (type == "characters") {
    out <- substr(x, start = 1, stop = breaks)
  } else if (type == "words") {
    out <- strsplit(x, " ") |>
      sapply(\(.x) {
        if (length(.x) > breaks) {
          paste(.x[seq_len(breaks)], collapse = " ")
        } else {
          paste(.x, collapse = " ")
        }
      })
  }

  attr(out, which = "brks") <- breaks
  REDCapCAST::as_factor(out)
}

#' Test class
#'
#' @param data data
#' @param class.vec vector of class names to test
#'
#' @return factor
#' @export
#'
#' @examples
#' \dontrun{
#' vapply(REDCapCAST::redcapcast_data, \(.x){
#'   is_any_class(.x, c("hms", "Date", "POSIXct", "POSIXt"))
#' }, logical(1))
#' }
is_any_class <- function(data, class.vec) {
  any(class(data) %in% class.vec)
}

#' Test is date/datetime/time
#'
#' @param data data
#'
#' @return factor
#' @export
#'
#' @examples
#' vapply(REDCapCAST::redcapcast_data, is_datetime, logical(1))
is_datetime <- function(data) {
  is_any_class(data, class.vec = c("hms", "Date", "POSIXct", "POSIXt"))
}


########
#### Current file: /Users/au301842/FreesearchR/R//cut-variable-ext.R 
########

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


########
#### Current file: /Users/au301842/FreesearchR/R//data_plots.R 
########

# source(here::here("functions.R"))

#' Data correlations evaluation module
#'
#' @param id Module id. (Use 'ns("id")')
#'
#' @name data-plots
#' @returns Shiny ui module
#' @export
#'
data_visuals_ui <- function(id, tab_title = "Plots", ...) {
  ns <- shiny::NS(id)

  list(
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        shiny::actionButton(
          inputId = ns("act_plot"),
          label = i18n$t("Plot"),
          width = "100%",
          icon = phosphoricons::ph("paint-brush", weight = "bold"),
          # icon = shiny::icon("palette"),
          disabled = FALSE
        ),
        shiny::helpText(
          i18n$t('Adjust plot input and settings below, then press "Plot".')
        ),
        bslib::accordion(
          id = "acc_plot",
          multiple = FALSE,
          bslib::accordion_panel(
            value = "acc_pan_plot",
            title = i18n$t("Define plot"),
            icon = phosphoricons::ph("chart-line"),
            # icon = bsicons::bs_icon("graph-up"),
            shiny::uiOutput(outputId = ns("primary")),
            shiny::helpText(
              i18n$t(
                'Only non-text variables are available for plotting. Go the "Data" to reclass data to plot.'
              )
            ),
            shiny::tags$br(),
            shiny::uiOutput(outputId = ns("type")),
            shiny::h5(i18n$t("Other variables")),
            shiny::uiOutput(outputId = ns("secondary")),
            shiny::uiOutput(outputId = ns("tertiary"))
          ),
          bslib::accordion_panel(
            value = "acc_pan_params",
            title = i18n$t("Settings"),
            icon = phosphoricons::ph("gear"),
            shiny::uiOutput(outputId = ns("color_palette")),
            shiny::uiOutput(outputId = ns("basic_parameters")),
          ),
          bslib::accordion_panel(
            value = "acc_pan_download",
            title = "Download",
            icon = phosphoricons::ph("download-simple"),
            # icon = bsicons::bs_icon("download"),
            shinyWidgets::noUiSliderInput(
              inputId = ns("height_slide"),
              label = i18n$t("Plot height (mm)"),
              min = 50,
              max = 300,
              value = 100,
              step = 1,
              format = shinyWidgets::wNumbFormat(decimals = 0),
              color = datamods:::get_primary_color(),
              inline = TRUE
            ),
            # shiny::numericInput(
            #   inputId = ns("height_numeric"),
            #   label = "Plot height (mm)",
            #   min = 50,
            #   max = 300,
            #   value = 100
            # ),
            shinyWidgets::noUiSliderInput(
              inputId = ns("width"),
              label = i18n$t("Plot width (mm)"),
              min = 50,
              max = 300,
              value = 100,
              step = 1,
              format = shinyWidgets::wNumbFormat(decimals = 0),
              color = datamods:::get_primary_color()
            ),
            shiny::selectInput(
              inputId = ns("plot_type"),
              label = i18n$t("File format"),
              choices = list("png", "tiff", "eps", "pdf", "jpeg", "svg")
            ),
            shiny::br(),
            # Button
            shiny::downloadButton(
              outputId = ns("download_plot"),
              label = i18n$t("Download plot"),
              icon = phosphoricons::ph("arrow-fat-down")
              # icon = shiny::icon("download")
            )
          )
        ),
        shiny::p(
          "We have collected a few notes on visualising data and details on the options included in FreesearchR:",
          shiny::tags$a(
            href = "https://freesearchr.github.io/FreesearchR-knowledge/app/visuals.html",
            "View notes in new tab",
            target = "_blank",
            rel = "noopener noreferrer"
          )
        )
      ),
      shiny::plotOutput(ns("plot"), height = "65vh"),
      shiny::tags$br(),
      shiny::tags$br(),
      shiny::htmlOutput(outputId = ns("code_plot"))
    )
  )
  # )
}


#'
#' @param data data
#' @param ... ignored
#'
#' @name data-plots
#' @returns shiny server module
#' @export
data_visuals_server <- function(id, data, palettes = color_choices(), ...) {
  shiny::moduleServer(
    id = id,
    module = function(input, output, session) {
      ns <- session$ns

      rv <- shiny::reactiveValues(plot.params = NULL, plot = NULL, code = NULL)

      shiny::observe({
        bslib::accordion_panel_update(
          id = "acc_plot",
          target = "acc_pan_plot",
          title = i18n$t("Create plot")
        )
        bslib::accordion_panel_update(
          id = "acc_plot",
          target = "acc_pan_download",
          title = i18n$t("Download")
        )
      })

      output$primary <- shiny::renderUI({
        shiny::req(data())
        columnSelectInput(
          inputId = ns("primary"),
          col_subset = names(data())[sapply(data(), data_type) != "text"],
          data = data,
          placeholder = i18n$t("Select variable"),
          label = i18n$t("Response variable"),
          multiple = FALSE
        )
      })

      # shiny::observeEvent(data, {
      #   if (is.null(data()) | NROW(data()) == 0) {
      #     shiny::updateActionButton(inputId = "act_plot", disabled = TRUE)
      #   } else {
      #     shiny::updateActionButton(inputId = "act_plot", disabled = FALSE)
      #   }
      # })

      output$type <- shiny::renderUI({
        shiny::req(input$primary)
        shiny::req(data())

        if (!input$primary %in% names(data())) {
          plot_data <- data()[1]
        } else {
          plot_data <- data()[input$primary]
        }

        plots <- possible_plots(
          data = plot_data,
          source_list = available_plots()
        )

        plots_named <- get_input_params(plots) |>
          lapply(\(.x) {
            stats::setNames(.x$descr, .x$note)
          })

        # plots_named <- get_plot_options(plots) |>
        #   lapply(\(.x) {
        #     stats::setNames(.x$descr, .x$note)
        #   })

        vectorSelectInput(
          inputId = ns("type"),
          selected = NULL,
          label = shiny::h5(i18n$t("Plot type")),
          choices = Reduce(c, plots_named),
          multiple = FALSE
        )
      })

      rv$plot.params <- shiny::reactive({
        get_input_params(input$type) |> purrr::pluck(1)
        # get_plot_options(input$type) |> purrr::pluck(1)
      })

      ### Include two additional variable inputs
      output$secondary <- shiny::renderUI({
        shiny::req(input$type)

        # Get the plot function name
        base_params <- rv$plot.params()[["base"]]

        filtered_params <- base_params[sapply(base_params, function(params) {
          params$id %in% "secondary"
        })][[1]]

        filtered_params$exclude <- input$primary

        create_input_element(
          input_id = "secondary",
          ns = ns,
          params = append_list(data(), filtered_params, "data")
        )
      })

      output$tertiary <- shiny::renderUI({
        shiny::req(input$type)
        # Get the plot function name
        base_params <- rv$plot.params()[["base"]]

        filtered_params <- base_params[sapply(base_params, function(params) {
          params$id %in% "tertiary"
        })][[1]]

        filtered_params$exclude <- c(input$primary, input$secondary)

        create_input_element(
          input_id = "tertiary",
          ns = ns,
          params = append_list(data(), filtered_params, "data")
        )
      })

      ### Generating additional parameter inputs if any specified
      output$basic_parameters <- renderUI({
        req(input$type, rv$plot.params)

        # Get the plot function name
        base_params <- rv$plot.params()[["base"]]

        filtered_params <- base_params[sapply(base_params, function(params) {
          !params$id %in% c("secondary", "tertiary")
        })]

        # Create UI elements for base parameters
        base_inputs <- lapply(filtered_params, function(params) {
          input_id <- paste0("base_", params$id)
          params$id <- NULL
          if (params$type %in% "select_variables") {
            params$data <- data()
          }

          create_input_element(params, ns, input_id)
        })
        tagList(base_inputs)
      })

      ### Color option
      output$color_palette <- shiny::renderUI({
        # shiny::req(input$type)
        colorSelectInput(
          inputId = ns("color_palette"),
          label = i18n$t("Choose color palette"),
          choices = palettes,
          previews = 5
        )
      })

      shiny::observeEvent(
        input$act_plot,
        {
          if (NROW(data()) > 0) {
            tryCatch(
              {
                # Get all input values with prefixes
                base_inputs <- reactiveValuesToList(input)[grep(
                  "^base_",
                  names(reactiveValuesToList(input))
                )]
                # advanced_inputs <- reactiveValuesToList(input)[grep("^advanced_", names(reactiveValuesToList(input)))]

                # Remove the prefix from names
                names(base_inputs) <- gsub("^base_", "", names(base_inputs))
                # names(advanced_inputs) <- gsub("^advanced_", "", names(advanced_inputs))

                base_inputs <- c(
                  base_inputs,
                  list(color.palette = input$color_palette)
                )

                # If any of the specified parameters are NULL/missing, the settings
                # accordion/panel was never opened, and they can be ignored, as
                # default settings will the be used.
                if (any(sapply(base_inputs, is.null))) {
                  dynamic_params <- list()
                } else {
                  dynamic_params <- base_inputs
                }

                # Build parameters for plotting function
                parameters <- list(
                  type = rv$plot.params()[["fun"]],
                  pri = input$primary,
                  sec = input$secondary,
                  ter = input$tertiary,
                  grouped_text = i18n$t("Grouped by")
                )

                parameters <- modifyList(parameters, dynamic_params)

                ## If the dictionary holds additional arguments to pass to the
                ## plotting function, these are included
                if (!is.null(rv$plot.params()[["fun.args"]])) {
                  default_params <- rv$plot.params()[["fun.args"]]

                  ## Ensure not to overwrite user defined parameters are overwritten
                  ## This allows to define default parameters.
                  ##
                  ## This will create a strange edge case, where the plot looks in
                  ## one way, when plotted initially, but may change, when the settings
                  ## accordion is opened. Problem for future me. Really mostly an edge case.
                  parameters <- modifyList(
                    parameters,
                    default_params[
                      !names(default_params) %in% names(parameters)
                    ]
                  )
                }

                shiny::withProgress(
                  message = i18n$t(
                    "Drawing the plot. Hold tight for a moment.."
                  ),
                  {
                    rv$plot <- rlang::exec(
                      create_plot,
                      !!!append_list(data(), parameters, "data")
                    )
                  }
                )

                rv$code <- glue::glue(
                  "FreesearchR::create_plot(df,{list2str(parameters)})"
                )
              }, # warning = function(warn) {
              #   showNotification(paste0(warn), type = "warning")
              # },
              error = function(err) {
                showNotification(paste0(err), type = "error")
              }
            )
          }
        },
        ignoreInit = TRUE
      )

      output$code_plot <- shiny::renderUI({
        shiny::req(rv$code)
        prismCodeBlock(paste0(i18n$t("#Plotting\n"), rv$code))
      })

      shiny::observeEvent(list(data()), {
        shiny::req(data())

        rv$plot <- NULL
      })

      output$plot <- shiny::renderPlot({
        # shiny::req(rv$plot)
        # rv$plot
        if (!is.null(rv$plot)) {
          rv$plot
        } else {
          # Create a placeholder plot with instructions using ggplot2
          ggplot2::ggplot() +
            ggplot2::annotate(
              "text",
              x = 0.5,
              y = 0.5,
              label = i18n$t(
                "Select variables and plot type,\nthen click 'Plot' to generate visualization"
              ),
              size = 5,
              color = "gray50",
              lineheight = 0.8
            ) +
            ggplot2::xlim(0, 1) +
            ggplot2::ylim(0, 1) +
            ggplot2::theme_void() +
            ggplot2::theme(
              panel.background = ggplot2::element_rect(fill = "white"),
              plot.background = ggplot2::element_rect(fill = "white")
            )
          # return(NULL)
        }
      })

      # shiny::observeEvent(input$height_numeric, {
      #   shinyWidgets::updateNoUiSliderInput(session, ns("height_slide"), value = input$height_numeric)
      # }, ignoreInit = TRUE)
      # shiny::observeEvent(input$height_slide, {
      #   shiny::updateNumericInput(session, ns("height_numeric"), value = input$height_slide)
      # }, ignoreInit = TRUE)

      output$download_plot <- shiny::downloadHandler(
        filename = shiny::reactive({
          paste0("plot.", input$plot_type)
        }),
        content = function(file) {
          if (inherits(rv$plot, "patchwork")) {
            plot <- rv$plot
          } else if (inherits(rv$plot, "ggplot")) {
            plot <- rv$plot
          } else {
            plot <- rv$plot[[1]]
          }
          shiny::withProgress(
            message = i18n$t("Drawing the plot. Hold tight for a moment.."),
            {
              ggplot2::ggsave(
                filename = file,
                plot = plot,
                width = input$width,
                height = input$height_slide,
                dpi = 300,
                units = "mm",
                scale = 2
              )
            }
          )
        }
      )

      shiny::observe(return(rv$plot))
    }
  )
}


########
#### Current file: /Users/au301842/FreesearchR/R//data-summary.R 
########

#' Data summary module
#'
#' @param id Module id. (Use 'ns("id")')
#'
#' @name data-summary
#' @returns Shiny ui module
#' @export
data_summary_ui <- function(id) {
  ns <- NS(id)

  toastui::datagridOutput(outputId = ns("tbl_summary"))
}


#'
#' @param data data
#' @param color.main main color
#' @param color.sec secondary color
#' @param ... arguments passed to create_overview_datagrid
#'
#' @name data-summary
#' @returns shiny server module
#' @export
data_summary_server <- function(id, data, color.main, color.sec, ...) {
  shiny::moduleServer(
    id = id,
    module = function(input, output, session) {
      ns <- session$ns

      output$tbl_summary <-
        toastui::renderDatagrid(
          {
            shiny::req(data())
            data() |>
              overview_vars() |>
              create_overview_datagrid(...) |>
              add_sparkline(
                column = "vals",
                color.main = color.main,
                color.sec = color.sec
              )
          }
        )
    }
  )
}

#' Add sparkline to datagrid
#'
#' @param grid grid
#' @param column clumn to transform
#'
#' @returns datagrid
#' @export
#'
#' @examples
#' grid <- mtcars |>
#'   default_parsing() |>
#'   overview_vars() |>
#'   toastui::datagrid() |>
#'   add_sparkline()
#' grid
add_sparkline <- function(
  grid,
  column = "vals",
  color.main = "#2a8484",
  color.sec = "#84EF84"
) {
  out <- toastui::grid_sparkline(
    grid = grid,
    column = column,
    renderer = function(data) {
      data_cl <- class(data)
      if (all(sapply(data, is.na))) {
        type <- "line"
        ds <- data.frame(x = NA, y = NA)
        horizontal <- FALSE
      } else if ("factor" %in% data_cl) {
        type <- "column"
        s <- summary(data)
        ds <- data.frame(x = names(s), y = s)
        horizontal <- FALSE
      } else if (identical(data_cl, "logical")) {
        type <- "column"
        s <- table(data)
        ds <- data.frame(x = names(s), y = as.vector(s))
        horizontal <- FALSE
      } else if (any(c("numeric", "integer") %in% data_cl)) {
        if (is_consecutive(data)) {
          type <- "line"
          ds <- data.frame(x = NA, y = NA)
          horizontal <- FALSE
        } else {
          type <- "box"
          ds <- data.frame(x = 1, y = data)
          horizontal <- TRUE
        }
      } else if (
        any(c("Date", "POSIXct", "POSIXt", "hms", "difftime") %in% data_cl)
      ) {
        type <- "line"
        ds <- data.frame(x = seq_along(data), y = data)
        horizontal <- FALSE
      } else {
        type <- "line"
        ds <- data.frame(x = NA, y = NA)
        horizontal <- FALSE
      }
      apexcharter::apex(
        ds,
        apexcharter::aes(x, y),
        type = type,
        auto_update = TRUE
      ) |>
        apexcharter::ax_chart(sparkline = list(enabled = TRUE)) |>
        apexcharter::ax_plotOptions(
          boxPlot = apexcharter::boxplot_opts(
            color.upper = color.sec,
            color.lower = color.main
          ),
          bar = apexcharter::bar_opts(horizontal = horizontal)
        ) |>
        apexcharter::ax_colors(
          c(color.main, color.sec)
        )
    }
  )

  toastui::grid_columns(
    grid = out,
    columns = column,
    minWidth = 200
  )
}

#' Checks if elements in vector are equally spaced as indication of ID
#'
#' @param data vector
#'
#' @returns logical
#' @export
#'
#' @examples
#' 1:10 |> is_consecutive()
#' sample(1:100,40) |> is_consecutive()
is_consecutive <- function(data) {
  suppressWarnings(length(unique(diff(as.numeric(data)))) == 1)
}

#' Create a data overview data.frame ready for sparklines
#'
#' @param data data
#'
#' @returns data.frame
#' @export
#'
#' @examples
#' mtcars |> overview_vars()
overview_vars <- function(data) {
  data <- as.data.frame(data)

  dplyr::tibble(
    icon = get_classes(data),
    class = icon,
    name = names(data),
    n_missing = unname(colSums(is.na(data))),
    p_complete = 1 - n_missing / nrow(data),
    n_unique = get_n_unique(data),
    vals = as.list(data)
  )
}

#' Create a data overview datagrid
#'
#' @param data data
#'
#' @returns datagrid
#' @export
#'
#' @examples
#' mtcars |>
#'   overview_vars() |>
#'   create_overview_datagrid()
create_overview_datagrid <- function(data, ...) {
  gridTheme <- getOption("datagrid.theme")
  if (length(gridTheme) < 1) {
    datamods:::apply_grid_theme()
  }
  on.exit(toastui::reset_grid_theme())

  col.names <- names(data)

  std_names <- c(
    "Name" = "name",
    "Icon" = "icon",
    "Class" = "class",
    "Type" = "type",
    "Missings" = "n_missing",
    "Complete" = "p_complete",
    "Unique" = "n_unique",
    "Distribution" = "vals"
  )

  headers <- lapply(col.names, \(.x) {
    if (.x %in% std_names) {
      names(std_names)[match(.x, std_names)]
    } else {
      .x
    }
  }) |>
    unlist()

  grid <- toastui::datagrid(
    data = data,
    theme = "default",
    colwidths = "fit",
    ...
  )

  grid <- toastui::grid_columns(
    grid = grid,
    columns = col.names,
    header = headers,
    resizable = TRUE
  )

  grid <- toastui::grid_columns(
    grid = grid,
    columns = "vals",
    width = 120
  )

  grid <- toastui::grid_columns(
    grid = grid,
    columns = "icon",
    header = " ",
    align = "center",
    sortable = FALSE,
    width = 40
  )

  grid <- add_class_icon(
    grid = grid,
    column = "icon",
    fun = class_icons
  )

  grid <- toastui::grid_format(
    grid = grid,
    "p_complete",
    formatter = toastui::JS(
      "function(obj) {return (obj.value*100).toFixed(0) + '%';}"
    )
  )

  ## This could obviously be extended, which will added even more complexity.

  grid <- toastui::grid_filters(
    grid = grid,
    column = "name",
    # columns = unname(std_names[std_names!="vals"]),
    showApplyBtn = FALSE,
    showClearBtn = TRUE,
    type = "text"
  )

  return(grid)
}

#' Convert class grid column to icon
#'
#' @param grid grid
#' @param column column
#'
#' @returns datagrid
#' @export
#'
#' @examples
#' mtcars |>
#'   overview_vars() |>
#'   toastui::datagrid() |>
#'   add_class_icon()
add_class_icon <- function(grid, column = "class", fun = class_icons) {
  out <- toastui::grid_format(
    grid = grid,
    column = column,
    formatter = function(value) {
      lapply(
        X = value,
        FUN = fun
      )
    }
  )

  toastui::grid_columns(
    grid = out,
    header = NULL,
    columns = column,
    width = 60
  )
}


#' Get data class icons
#'
#' @param x character vector of data classes
#'
#' @returns list
#' @export
#'
#' @examples
#' "numeric" |> class_icons()|> str()
#' mtcars |> sapply(class) |> class_icons() |> str()
class_icons <- function(x) {
  if (length(x) > 1) {
    lapply(x, class_icons)
  } else {
    if (identical(x, "numeric")) {
      phosphoricons::ph("calculator")
      # shiny::icon("calculator")
    } else if (identical(x, "factor")) {
      phosphoricons::ph("chart-bar")
      # shiny::icon("chart-simple")
    } else if (identical(x, "integer")) {
      phosphoricons::ph("list-numbers")
      # shiny::icon("arrow-down-1-9")
    } else if (identical(x, "character")) {
      phosphoricons::ph("text-aa")
      # shiny::icon("arrow-down-a-z")
    } else if (identical(x, "logical")) {
      phosphoricons::ph("toggle-left")
      # shiny::icon("toggle-off")
    } else if (any("POSIXct", "hms") %in% x) {
      phosphoricons::ph("clock")
      # shiny::icon("clock")
    } else if (any(c("Date", "POSIXt") %in% x)) {
      phosphoricons::ph("calendar")
      # shiny::icon("calendar-days")
    } else {
      phosphoricons::ph("calendar")
      # shiny::icon("table")
    }
  }
}

#' Get data type icons
#'
#' @param x character vector of data classes
#'
#' @returns list
#' @export
#'
#' @examples
#' "ordinal" |> type_icons()
#' default_parsing(mtcars) |> sapply(data_type) |> type_icons()
type_icons <- function(x) {
  if (length(x) > 1) {
    lapply(x, class_icons)
  } else {
    if (identical(x, "continuous")) {
      phosphoricons::ph("calculator")
      # shiny::icon("calculator")
    } else if (identical(x, "categorical")) {
      phosphoricons::ph("chart-bar")
      # shiny::icon("chart-simple")
    } else if (identical(x, "ordinal")) {
      phosphoricons::ph("list-numbers")
      # shiny::icon("arrow-down-1-9")
    } else if (identical(x, "text")) {
      phosphoricons::ph("text-aa")
      # shiny::icon("arrow-down-a-z")
    } else if (identical(x, "dichotomous")) {
      phosphoricons::ph("toggle-left")
      # shiny::icon("toggle-off")
    } else if (identical(x, "datetime")) {
      phosphoricons::ph("calendar")
      # shiny::icon("calendar-days")
    } else if (identical(x, "sequential")) {
      phosphoricons::ph("identification-badge")
      # shiny::icon("id-card")
    } else {
      phosphoricons::ph("table")
      # shiny::icon("table")
    }
  }
}

#' Easily get variable icon based on data type or class
#'
#' @param data variable or data frame
#' @param class.type "type" or "class". Default is "class"
#'
#' @returns svg icon
#' @export
#'
#' @examples
#' mtcars[1] |> get_var_icon("class")
#' default_parsing(mtcars) |> get_var_icon()
get_var_icon <- function(data, class.type = c("class", "type")) {
  if (is.data.frame(data)) {
    lapply(data, get_var_icon)
  } else {
    class.type <- match.arg(class.type)

    switch(
      class.type,
      type = {
        type_icons(data_type(data))
      },
      class = {
        class(data)[1] |> class_icons()
      }
    )
  }
}


########
#### Current file: /Users/au301842/FreesearchR/R//datagrid-infos-mod.R 
########


#' Display a table in a window
#'
#' @param data a data object (either a `matrix` or a `data.frame`).
#' @param title Title to be displayed in window.
#' @param show_classes Show variables classes under variables names in table header.
#' @param type Display table in a pop-up with [shinyWidgets::show_alert()],
#'  in modal window with [shiny::showModal()] or in a WinBox window with [shinyWidgets::WinBox()].
#' @param options Arguments passed to [toastui::datagrid()].
#' @param width Width of the window, only used if `type = "popup"` or `type = "winbox"`.
#' @param ... Additional options, such as `wbOptions = wbOptions()` or `wbControls = wbControls()`.
#'
#' @note
#' If you use `type = "winbox"`, you'll need to use `shinyWidgets::html_dependency_winbox()` somewhere in your UI.
#'
#' @return No value.
#' @export
#'
show_data <- function(data,
                      title = NULL,
                      options = NULL,
                      show_classes = TRUE,
                      type = c("popup", "modal", "winbox"),
                      width = "65%",
                      ...) { # nocov start
  type <- match.arg(type)
  data <- as.data.frame(data)
  args <- list(...)
  gridTheme <- getOption("datagrid.theme")
  if (length(gridTheme) < 1) {
    datamods:::apply_grid_theme()
  }
  on.exit(toastui::reset_grid_theme())

  if (is.null(options))
    options <- list()

  options$height <- 500
  options$minBodyHeight <- 400
  options$data <- data
  options$theme <- "default"
  options$colwidths <- "guess"
  options$guess_colwidths_opts <- list(min_width = 90, max_width = 400, mul = 1, add = 10)
  if (isTRUE(show_classes))
    options$summary <- construct_col_summary(data)
  datatable <- rlang::exec(toastui::datagrid, !!!options)
  datatable <- toastui::grid_columns(datatable, className = "font-monospace")
  if (identical(type, "winbox")) {
    stopifnot(
      "You need shinyWidgets >= 0.8.4" = packageVersion("shinyWidgets") >= "0.8.4"
    )
    wb_options <- if (is.null(args$wbOptions)) {
      shinyWidgets::wbOptions(
        height = "600px",
        width = width,
        modal = TRUE
      )
    } else {
      modifyList(
        shinyWidgets::wbOptions(
          height = "600px",
          width = width,
          modal = TRUE
        ),
        args$wbOptions
      )
    }
    wb_controls <- if (is.null(args$wbControls)) {
      shinyWidgets::wbControls()
    } else {
      args$wbControls
    }
    shinyWidgets::WinBox(
      title = title,
      ui = datatable,
      options = wb_options,
      controls = wb_controls,
      padding = "0 5px"
    )
  } else if (identical(type, "popup")) {
    shinyWidgets::show_alert(
      title = NULL,
      text = tags$div(
        if (!is.null(title)) {
          tagList(
            tags$h3(title),
            tags$hr()
          )
        },
        style = "color: #000 !important;",
        datatable
      ),
      closeOnClickOutside = TRUE,
      showCloseButton = TRUE,
      btn_labels = NA,
      html = TRUE,
      width = width
    )
  } else {
    showModal(modalDialog(
      title = tagList(
        datamods:::button_close_modal(),
        title
      ),
      tags$div(
        style = htmltools::css(minHeight = htmltools::validateCssUnit(options$height)),
        toastui::renderDatagrid2(datatable)
      ),
      size = "xl",
      footer = NULL,
      easyClose = TRUE
    ))
  }
} # nocov end



#' @importFrom htmltools tagList tags css
describe_col_char <- function(x, with_summary = TRUE) {
  tags$div(
    style = htmltools::css(padding = "3px 0", fontSize = "x-small"),
    tags$div(
      style = htmltools::css(fontStyle = "italic"),
      get_var_icon(x),
      # phosphoricons::ph("text-aa"),
      "character"
    ),
    if (with_summary) {
      tagList(
        tags$hr(style = htmltools::css(margin = "3px 0")),
        tags$div(
          i18n$t("Unique:"), length(unique(x))
        ),
        tags$div(
          i18n$t("Missing:"), sum(is.na(x))
        ),
        tags$div(
          style = htmltools::css(whiteSpace = "normal", wordBreak = "break-all"),
          i18n$t("Most Common:"), gsub(
            pattern = "'",
            replacement = "\u07F4",
            x = names(sort(table(x), decreasing = TRUE))[1]
          )
        ),
        tags$div(
          "\u00A0"
        )
      )
    }
  )
}

fmt_p <- function(val, tot) {
  paste0(round(val / tot * 100, 1), "%")
}

describe_col_factor <- function(x, with_summary = TRUE) {
  count <- sort(table(x, useNA = "always"), decreasing = TRUE)
  total <- sum(count)
  one <- count[!is.na(names(count))][1]
  two <- count[!is.na(names(count))][2]
  missing <- count[is.na(names(count))]
  tags$div(
    style = htmltools::css(padding = "3px 0", fontSize = "x-small"),
    tags$div(
      style = htmltools::css(fontStyle = "italic"),
      get_var_icon(x),
      # phosphoricons::ph("list-bullets"),
      class(x)
    ),
    if (with_summary) {
      tagList(
        tags$hr(style = htmltools::css(margin = "3px 0")),
        tags$div(
          names(one), ":", fmt_p(one, total)
        ),
        tags$div(
          names(two), ":", fmt_p(two, total)
        ),
        tags$div(
          i18n$t("Missing:"), fmt_p(missing, total)
        ),
        tags$div(
          "\u00A0"
        )
      )
    }
  )
}

describe_col_num <- function(x, with_summary = TRUE) {
  tags$div(
    style = htmltools::css(padding = "3px 0", fontSize = "x-small"),
    tags$div(
      style = htmltools::css(fontStyle = "italic"),
      get_var_icon(x),
      # phosphoricons::ph("hash"),
      "numeric"
    ),
    if (with_summary) {
      tagList(
        tags$hr(style = htmltools::css(margin = "3px 0")),
        tags$div(
          i18n$t("Min:"), round(min(x, na.rm = TRUE), 2)
        ),
        tags$div(
          i18n$t("Mean:"), round(mean(x, na.rm = TRUE), 2)
        ),
        tags$div(
          i18n$t("Median:"), round(median(x, na.rm = TRUE), 2)
        ),
        tags$div(
          i18n$t("Max:"), round(max(x, na.rm = TRUE), 2)
        ),
        tags$div(
          i18n$t("Missing:"), sum(is.na(x))
        )
      )
    }
  )
}


describe_col_date <- function(x, with_summary = TRUE) {
  tags$div(
    style = htmltools::css(padding = "3px 0", fontSize = "x-small"),
    tags$div(
      style = htmltools::css(fontStyle = "italic"),
      get_var_icon(x),
      # phosphoricons::ph("calendar"),
      "date"
    ),
    if (with_summary) {
      tagList(
        tags$hr(style = htmltools::css(margin = "3px 0")),
        tags$div(
          i18n$t("Min:"), min(x, na.rm = TRUE)
        ),
        tags$div(
          i18n$t("Max:"), max(x, na.rm = TRUE)
        ),
        tags$div(
          i18n$t("Missing:"), sum(is.na(x))
        ),
        tags$div(
          "\u00A0"
        )
      )
    }
  )
}

describe_col_datetime <- function(x, with_summary = TRUE) {
  tags$div(
    style = htmltools::css(padding = "3px 0", fontSize = "x-small"),
    tags$div(
      style = htmltools::css(fontStyle = "italic"),
      get_var_icon(x),
      # phosphoricons::ph("clock"),
      "datetime"
    ),
    if (with_summary) {
      tagList(
        tags$hr(style = htmltools::css(margin = "3px 0")),
        tags$div(
          i18n$t("Min:"), min(x, na.rm = TRUE)
        ),
        tags$div(
          i18n$t("Max:"), max(x, na.rm = TRUE)
        ),
        tags$div(
          i18n$t("Missing:"), sum(is.na(x))
        ),
        tags$div(
          "\u00A0"
        )
      )
    }
  )
}


describe_col_other <- function(x, with_summary = TRUE) {
  tags$div(
    style = htmltools::css(padding = "3px 0", fontSize = "x-small"),
    tags$div(
      style = htmltools::css(fontStyle = "italic"),
      get_var_icon(x),
      # phosphoricons::ph("clock"),
      paste(class(x), collapse = ", ")
    ),
    if (with_summary) {
      tagList(
        tags$hr(style = htmltools::css(margin = "3px 0")),
        tags$div(
          i18n$t("Unique:"), length(unique(x))
        ),
        tags$div(
          i18n$t("Missing:"), sum(is.na(x))
        ),
        tags$div(
          "\u00A0"
        ),
        tags$div(
          "\u00A0"
        )
      )
    }
  )
}

construct_col_summary <- function(data) {
  list(
    position = "top",
    height = 90,
    columnContent = lapply(
      X = setNames(names(data), names(data)),
      FUN = function(col) {
        values <- data[[col]]
        content <- if (inherits(values, "character")) {
          describe_col_char(values)
        } else if (inherits(values, c("factor","logical"))) {
          describe_col_factor(values)
        } else if (inherits(values, c("numeric", "integer"))) {
          describe_col_num(values)
        } else if (inherits(values, c("Date"))) {
          describe_col_date(values)
        } else if (inherits(values, c("POSIXt"))) {
          describe_col_datetime(values)
        } else {
          describe_col_other(values)
        }
        list(
          template = toastui::JS(
            "function(value) {",
            sprintf(
              "return '%s';",
              gsub(replacement = "", pattern = "\n", x = htmltools::doRenderTags(content))
            ),
            "}"
          )
        )
      }
    )
  )
}


########
#### Current file: /Users/au301842/FreesearchR/R//footer_ui.R 
########

footer_ui <- function(i18n) {
  tagList(
    shiny::tags$footer(
      style = "background-color: #14131326; padding: 4px; text-align: center; bottom: 0; width: 100%;",
      shiny::p(
        style = "margin: 1",
        i18n$t("Data is only stored for analyses and deleted when the app is closed.")
      ),
      shiny::p(
        style = "margin: 1",
        i18n$t("Run the FreesearchR app locally when working with sensitive data."), shiny::tags$a(i18n$t("(Read more)"), href = "https://agdamsbo.github.io/FreesearchR/#run-locally-on-your-own-machine", target = "_blank", rel = "noopener noreferrer")
      ),
      # shiny::p(
      #   style = "margin: 1; color: #888;",
      div(
        style = "display: inline-flex; align-items: center; gap: 1px;",
        shiny::tags$a(i18n$t("Documentation"), href = "https://agdamsbo.github.io/FreesearchR/", target = "_blank", rel = "noopener noreferrer"), " | ", div(
          style = "display: inline-block;",
          class = c("smart-dropdown", "text-select"),
          shiny::uiOutput(outputId = "language_select")
        ), " | ", shiny::tags$a(i18n$t("Feedback"), href = "https://redcap.au.dk/surveys/?s=JPCLPTXYDKFA8DA8", target = "_blank", rel = "noopener noreferrer")
      ),
      br(),
      p(
        style = "display: inline-flex; align-items: center; gap: 1px;",
        hosted_version(), " | ", shiny::tags$a(i18n$t("License: AGPLv3"), href = "https://github.com/agdamsbo/FreesearchR/blob/main/LICENSE.md", target = "_blank", rel = "noopener noreferrer"), " | ", shiny::tags$a(i18n$t("Source"), href = "https://github.com/agdamsbo/FreesearchR/", target = "_blank", rel = "noopener noreferrer"),
      )
    )
  )
}


########
#### Current file: /Users/au301842/FreesearchR/R//generate_colors.R 
########

#' Generate N Colors from a Specified Color Palette
#'
#' A flexible wrapper around multiple color palette libraries, returning N
#' colors as a character vector of hex codes. Supports palettes from
#' \pkg{viridisLite}, base R \pkg{grDevices}, and \pkg{RColorBrewer}.
#'
#' @param n \code{integer}. Number of colors to generate. Must be a positive
#'   integer.
#' @param palette \code{character(1)}. Name of the color palette to use.
#'   Case-insensitive. Supported options:
#'   \describe{
#'     \item{\strong{viridisLite}}{`"viridis"`, `"magma"`, `"plasma"`,
#'       `"inferno"`, `"cividis"`, `"mako"`, `"rocket"`, `"turbo"`}
#'     \item{\strong{grDevices}}{`"hcl"`, `"rainbow"`, `"heat"`,
#'       `"terrain"`, `"topo"`}
#'     \item{\strong{RColorBrewer}}{Any palette name from
#'       \code{RColorBrewer::brewer.pal.info}, e.g. `"Set1"`, `"Blues"`,
#'       `"Dark2"`. If \code{n} exceeds the palette maximum, colors are
#'       interpolated via \code{\link[grDevices]{colorRampPalette}}.}
#'   }
#' @param ... Additional arguments passed to the underlying palette function.
#'   For example, \code{alpha}, \code{direction}, \code{begin}, \code{end}
#'   are forwarded to \code{\link[viridisLite]{viridis}}; \code{palette} is
#'   forwarded to \code{\link[grDevices]{hcl.colors}}.
#'
#' @return A \code{character} vector of length \code{n} containing hex color
#'   codes (e.g. \code{"#440154FF"}).
#'
#' @examples
#' # viridisLite palettes
#' generate_colors(5, "viridis")
#' generate_colors(5, "plasma")
#' generate_colors(5, "viridis", alpha = 0.8, direction = -1)
#'
#' # Base R grDevices
#' generate_colors(5, "rainbow")
#' generate_colors(8, "hcl", palette = "Dark 3")
#'
#' # RColorBrewer
#' generate_colors(5, "Set1")
#' generate_colors(5, "Blues")
#' generate_colors(12, "Set1")  # interpolates beyond palette max of 9
#'
#' # Drop-in replacement for viridisLite::viridis()
#' # generate_colors(n = length(levels(data_orig[[pri]])), palette = "viridis")
#'
#' @seealso
#' \code{\link[viridisLite]{viridis}},
#' \code{\link[grDevices]{hcl.colors}},
#' \code{\link[RColorBrewer]{brewer.pal}}
#'
#' @importFrom viridisLite viridis
#' @importFrom grDevices hcl.colors rainbow heat.colors terrain.colors
#'   topo.colors colorRampPalette
#' @importFrom RColorBrewer brewer.pal brewer.pal.info
#'
#' @export
generate_colors <- function(n, palette = "viridis", ...) {

  # --- Input validation -------------------------------------------------------
  if (!is.numeric(n) || length(n) != 1 || n < 1 || n %% 1 != 0) {
    stop("`n` must be a single positive integer.")
  }
  if (!is.function(palette) && (!is.character(palette) || length(palette) != 1)) {
    stop("`palette` must be a single character string or a function.")
  }

  # --- Function passthrough ---------------------------------------------------
  if (is.function(palette)) {
    return(palette(n, ...))
  }

  # --- Named palette dispatch -------------------------------------------------
  palette_lower <- tolower(palette)

  viridis_palettes <- c("viridis", "magma", "plasma", "inferno",
                        "cividis", "mako", "rocket", "turbo")

  if (palette_lower %in% viridis_palettes) {
    viridisLite::viridis(n = n, option = palette_lower, ...)

  } else if (palette_lower == "hcl") {
    grDevices::hcl.colors(n = n, ...)

  } else if (palette_lower == "rainbow") {
    grDevices::rainbow(n = n, ...)

  } else if (palette_lower == "heat") {
    grDevices::heat.colors(n = n, ...)

  } else if (palette_lower == "terrain") {
    grDevices::terrain.colors(n = n, ...)

  } else if (palette_lower == "topo") {
    grDevices::topo.colors(n = n, ...)

  } else {
    # Case-insensitive RColorBrewer lookup
    brewer_names <- rownames(RColorBrewer::brewer.pal.info)
    brewer_match <- brewer_names[match(palette_lower, tolower(brewer_names))]

    if (!is.na(brewer_match)) {
      max_n       <- RColorBrewer::brewer.pal.info[brewer_match, "maxcolors"]
      fetch_n     <- max(min(n, max_n), 3L)
      base_colors <- RColorBrewer::brewer.pal(n = fetch_n, name = brewer_match)
      grDevices::colorRampPalette(base_colors)(n)

    } else {
      # Case-insensitive grDevices palette.pals() lookup
      pal_names <- grDevices::palette.pals()
      pal_match <- pal_names[match(palette_lower, tolower(pal_names))]

      if (!is.na(pal_match)) {
        grDevices::colorRampPalette(grDevices::palette.colors(palette = pal_match))(n)

      } else if (palette %in% grDevices::hcl.pals()) {
        # Named HCL palettes (e.g. "Rocket", "Plasma") — distinct from viridisLite
        grDevices::hcl.colors(n = n, palette = palette, ...)

      } else {
        warning(
          "Unknown palette: '", palette, "'. Falling back to viridis.\n",
          "Available options:\n",
          "  viridisLite  : viridis, magma, plasma, inferno, cividis, mako, rocket, turbo\n",
          "  grDevices    : hcl, rainbow, heat, terrain, topo\n",
          "  grDevices HCL: use grDevices::hcl.pals() to see all options\n",
          "  grDevices    : use grDevices::palette.pals() to see all options\n",
          "  RColorBrewer : use RColorBrewer::brewer.pal.info to see all options"
        )
        viridisLite::viridis(n = n, option = "viridis")
      }
    }
  }
}


#' Create a Continuous Color Function from a Palette
#'
#' Wraps \code{\link{generate_colors}} into a function that accepts a value
#' between 0 and 1 and returns the corresponding color. Useful for mapping
#' continuous variables to colors.
#'
#' @param palette Passed directly to [generate_colors()]. Either a palette
#'   name string or a function.
#' @param n \code{integer}. Resolution of the underlying color ramp — higher
#'   values give smoother gradients. Defaults to 256.
#' @param ... Additional arguments passed to [generate_colors()].
#'
#' @return A function that takes a numeric vector of values in \code{[0, 1]}
#'   and returns a character vector of hex colors.
#'
#' @examples
#' pal <- continuous_colors("viridis")
#' pal(0)    # first color
#' pal(1)    # last color
#' pal(0.5)  # midpoint
#'
#' # Map a continuous variable to colors
#' values <- seq(0, 1, length.out = 10)
#' pal(values)
#'
#' # Works with any palette generate_colors() accepts
#' pal <- continuous_colors("plasma", direction = -1)
#' pal <- continuous_colors(\(n) hcl.colors(n, palette = "Blue-Red"))
#'
#' @seealso [generate_colors()]
#' @export
continuous_colors <- function(palette = "viridis", n = 256, ...) {
  colors <- generate_colors(n, palette, ...)
  ramp   <- grDevices::colorRamp(colors)

  function(x) {
    if (any(x < 0 |
            x > 1, na.rm = TRUE))
      stop("Values must be in [0, 1].")
    rgb_vals <- ramp(x)
    grDevices::rgb(rgb_vals[, 1], rgb_vals[, 2], rgb_vals[, 3], maxColorValue = 255)
  }
}


#' Discrete and Continuous Fill Scale Using generate_colors
#'
#' Drop-in replacement for [viridis::scale_fill_viridis()] that works with
#' any palette supported by [generate_colors()].
#'
#' @param palette Passed to [generate_colors()]. Either a palette name string
#'   or a function.
#' @param discrete \code{logical}. If \code{TRUE} (default), a discrete scale
#'   is returned. If \code{FALSE}, a continuous scale is returned.
#' @param ... Additional arguments passed to [ggplot2::scale_fill_manual()]
#'   (discrete) or [ggplot2::scale_fill_gradientn()] (continuous).
#'
#' @examples
#' library(ggplot2)
#'
#' # Discrete
#' ggplot(mtcars, aes(x = wt, y = mpg, fill = factor(cyl))) +
#'   geom_col() +
#'   scale_fill_generate(palette = "Set1")
#'
#' # Continuous
#' ggplot(mtcars, aes(x = wt, y = mpg, fill = mpg)) +
#'   geom_point(shape = 21, size = 3) +
#'   scale_fill_generate(palette = "viridis", discrete = FALSE)
#'
#' @seealso [scale_color_generate()], [generate_colors()], [continuous_colors()]
#' @export
scale_fill_generate <- function(palette = "viridis",
                                discrete = TRUE,
                                ...) {
  if (discrete) {
    ggplot2::discrete_scale(
      aesthetics = "fill",
      palette    = function(n)
        generate_colors(n, palette),
      ...
    )
  } else {
    ggplot2::scale_fill_gradientn(colors = continuous_colors(palette)(seq(0, 1, length.out = 256)), ...)
  }
}

#' @rdname scale_fill_generate
#' @examples
#' ggplot(mtcars, aes(x = wt, y = mpg, color = factor(cyl))) +
#'   geom_point() +
#'   scale_color_generate(palette = "Set1")
#' @export
scale_color_generate <- function(palette = "viridis",
                                 discrete = TRUE,
                                 ...) {
  if (discrete) {
    ggplot2::discrete_scale(
      aesthetics = "colour",
      palette    = function(n)
        generate_colors(n, palette),
      ...
    )
  } else {
    ggplot2::scale_color_gradientn(colors = continuous_colors(palette)(seq(0, 1, length.out = 256)), ...)
  }
}


color_choices <- function() {
  c(
    "Perceptual (blue-yellow)"   = "viridis",
    "Perceptual (fire)"          = "plasma",
    "Colour-blind friendly"      = "Okabe-Ito",
    "Diverging (red-yellow-green)"= "RdYlGn",
    "Diverging (red-blue)"       = "RdBu",
    "Sequential (blues)"         = "Blues",
    "Qualitative (paired)"       = "Paired",
    "Qualitative (bold)"         = "Dark 2",
    "Rainbow"                    = "Spectral",
    "Generic"                     = "Set1"
  )
}


########
#### Current file: /Users/au301842/FreesearchR/R//helpers.R 
########

#' Wrapper function to get function from character vector referring to function from namespace. Passed to 'do.call()'
#'
#' @description
#' This function follows the idea from this comment: https://stackoverflow.com/questions/38983179/do-call-a-function-in-r-without-loading-the-package
#' @param x function or function name
#'
#' @return function or character vector
#' @export
#'
#' @examples
#' getfun("stats::lm")
getfun <- function(x) {
  if ("character" %in% class(x)) {
    if (length(grep("::", x)) > 0) {
      parts <- strsplit(x, "::")[[1]]
      requireNamespace(parts[1])
      getExportedValue(parts[1], parts[2])
    }
  } else {
    x
  }
}

#' Wrapper to save data in RDS, load into specified qmd and render
#'
#' @param data list to pass to qmd
#' @param ... Passed to `quarto::quarto_render()`
#'
#' @return output file name
#' @export
#'
write_quarto <- function(data, ...) {
  # Exports data to temporary location
  #
  # I assume this is more secure than putting it in the www folder and deleting
  # on session end

  # temp <- base::tempfile(fileext = ".rds")
  # readr::write_rds(data, file = here)

  readr::write_rds(data, file = "www/web_data.rds")

  ## Specifying a output path will make the rendering fail
  ## Ref: https://github.com/quarto-dev/quarto-cli/discussions/4041
  ## Outputs to the same as the .qmd file
  quarto::quarto_render(
    execute_params = list(data.file = "web_data.rds"),
    # execute_params = list(data.file = temp),
    ...
  )
}

write_rmd <- function(data, ..., params.args = NULL) {
  # Exports data to temporary location
  #
  # I assume this is more secure than putting it in the www folder and deleting
  # on session end

  # temp <- base::tempfile(fileext = ".rds")
  # readr::write_rds(data, file = here)

  readr::write_rds(data, file = "www/web_data.rds")

  ## Specifying a output path will make the rendering fail
  ## Ref: https://github.com/quarto-dev/quarto-cli/discussions/4041
  ## Outputs to the same as the .qmd file
  rmarkdown::render(
    params = modifyList(
      list(data.file = "web_data.rds", version = app_version()),
      params.args
    ),
    # execute_params = list(data.file = temp),
    ...
  )
}

#' Flexible file import based on extension
#'
#' @param file file name
#' @param consider.na character vector of strings to consider as NAs
#'
#' @return tibble
#' @export
#'
#' @examples
#' read_input("https://raw.githubusercontent.com/agdamsbo/cognitive.index.lookup/main/data/sample.csv")
read_input <- function(file, consider.na = c("NA", '""', "")) {
  ext <- tools::file_ext(file)

  if (ext == "csv") {
    df <- readr::read_csv(file = file, na = consider.na)
  } else if (ext %in% c("xls", "xlsx")) {
    df <- readxl::read_excel(file = file, na.strings = consider.na)
  } else if (ext == "dta") {
    df <- haven::read_dta(file = file)
  } else if (ext == "ods") {
    df <- readODS::read_ods(path = file)
  } else if (ext == "rds") {
    df <- readr::read_rds(file = file)
  } else {
    stop(
      "Input file format has to be on of:
             '.csv', '.xls', '.xlsx', '.dta', '.ods' or '.rds'"
    )
  }

  df
}

#' Convert string of arguments to list of arguments
#'
#' @description
#' Idea from the answer: https://stackoverflow.com/a/62979238
#'
#' @param string string to convert to list to use with do.call
#'
#' @return list
#' @export
#'
#' @examples
#' argsstring2list("A=1:5,b=2:4")
#'
argsstring2list <- function(string) {
  eval(parse(text = paste0("list(", string, ")")))
}


#' Factorize variables in data.frame
#'
#' @param data data.frame
#' @param vars variables to force factorize
#'
#' @return data.frame
#' @export
#'
#' @examples
#' factorize(mtcars, names(mtcars))
factorize <- function(data, vars) {
  if (!is.null(vars)) {
    data |>
      dplyr::mutate(dplyr::across(dplyr::all_of(vars), REDCapCAST::as_factor))
  } else {
    data
  }
}

dummy_Imports <- function() {
  list(
    MASS::as.fractions(),
    broom::augment(),
    broom.helpers::all_categorical(),
    here::here(),
    cardx::all_of(),
    parameters::ci(),
    DT::addRow(),
    bslib::accordion(),
    NHANES::NHANES(),
    stRoke::add_padding()
  )
  # https://github.com/hadley/r-pkgs/issues/828
}


#' Title
#'
#' @param data data
#' @param output.format output
#' @param filename filename
#' @param ... passed on
#'
#' @returns data
#' @export
#'
file_export <- function(
  data,
  output.format = c("df", "teal", "list"),
  filename,
  ...
) {
  output.format <- match.arg(output.format)

  filename <- gsub("-", "_", filename)

  if (output.format == "teal") {
    out <- within(
      teal_data(),
      {
        assign(
          name,
          value |>
            dplyr::bind_cols(.name_repair = "unique_quiet") |>
            default_parsing()
        )
      },
      value = data,
      name = filename
    )

    datanames(out) <- filename
  } else if (output.format == "df") {
    out <- data |>
      default_parsing()
  } else if (output.format == "list") {
    out <- list(data = data, name = filename)

    out <- c(out, ...)
  }

  out
}


#' Default data parsing
#'
#' @param data data
#'
#' @returns data.frame or tibble
#' @export
#'
#' @examples
#' mtcars |> str()
#' mtcars |>
#'   default_parsing() |>
#'   str()
#' head(starwars, 5) |> str()
#' starwars |>
#'   default_parsing() |>
#'   head(5) |>
#'   str()
default_parsing <- function(data) {
  # name_labels <- lapply(data, \(.x) REDCapCAST::get_attr(.x, attr = "label"))
  with_labels(data, {
    data |>
      setNames(make.names(names(data), unique = TRUE)) |>
      ## Temporary step to avoid nested list and crashing
      remove_nested_list() |>
      REDCapCAST::parse_data() |>
      REDCapCAST::as_factor() |>
      REDCapCAST::numchar2fct(
        numeric.threshold = 8,
        character.throshold = 10
      ) |>
      REDCapCAST::as_logical() #|>
    # REDCapCAST::fct_drop()
  })
  # out <-
  #
  # set_column_label(out, setNames(name_labels, names(out)), overwrite = FALSE)

  # purrr::map2(
  #   out,
  #   name_labels[names(name_labels) %in% names(out)],
  #   \(.x, .l){
  #     if (!(is.na(.l) | .l == "")) {
  #       REDCapCAST::set_attr(.x, .l, attr = "label")
  #     } else {
  #       attr(x = .x, which = "label") <- NULL
  #       .x
  #     }
  #     # REDCapCAST::set_attr(data = .x, label = .l,attr = "label", overwrite = FALSE)
  #   }
  # ) |> dplyr::bind_cols()
}

#' Remove empty/NA attributes
#'
#' @param data data
#'
#' @returns data of same class as input
#' @export
#'
#' @examples
#' ds <- mtcars |>
#'   lapply(\(.x) REDCapCAST::set_attr(.x, label = NA, attr = "label")) |>
#'   dplyr::bind_cols()
#' ds |>
#'   remove_empty_attr() |>
#'   str()
#' mtcars |>
#'   lapply(\(.x) REDCapCAST::set_attr(.x, label = NA, attr = "label")) |>
#'   remove_empty_attr() |>
#'   str()
#'
remove_empty_attr <- function(data) {
  if (is.data.frame(data)) {
    data |>
      lapply(remove_empty_attr) |>
      dplyr::bind_cols()
  } else if (is.list(data)) {
    data |> lapply(remove_empty_attr)
  } else {
    attributes(data)[is.na(attributes(data))] <- NULL
    data
  }
}

#' Removes columns with completenes below cutoff
#'
#' @param data data frame
#' @param cutoff numeric
#'
#' @returns data frame
#' @export
#'
#' @examples
#' data.frame(a = 1:10, b = NA, c = c(2, NA)) |> remove_empty_cols(cutoff = .5)
remove_empty_cols <- function(data, cutoff = .7) {
  filter <- apply(X = data, MARGIN = 2, FUN = \(.x) {
    sum(as.numeric(!is.na(.x))) / length(.x)
  }) >=
    cutoff
  data[filter]
}


#' Append list with named index
#'
#' @param data data to add to list
#' @param list list
#' @param index index name
#'
#' @returns list
#' @export
#'
#' @examples
#' ls_d <- list(test = c(1:20))
#' ls_d <- list()
#' data.frame(letters[1:20], 1:20) |> append_list(ls_d, "letters")
#' letters[1:20] |> append_list(ls_d, "letters")
append_list <- function(data, list, index) {
  ## This will overwrite and not warn
  ## Not very safe, but convenient to append code to list
  if (index %in% names(list)) {
    list[[index]] <- data
    out <- list
  } else {
    out <- setNames(c(list, list(data)), c(names(list), index))
  }
  out
}


#' Get missingsness fraction
#'
#' @param data data
#'
#' @returns numeric vector
#' @export
#'
#' @examples
#' c(NA, 1:10, rep(NA, 3)) |> missing_fraction()
missing_fraction <- function(data) {
  NROW(data[is.na(data)]) / NROW(data)
}


#' Ultra short data description
#'
#' @param data input data.
#'
#' @returns character vector
#' @export
#'
#' @examples
#' data.frame(
#'   sample(1:8, 20, TRUE),
#'   sample(c(1:8, NA), 20, TRUE)
#' ) |> data_description()
data_description <- function(data, data_text = "Data") {
  # Resolve reactive once
  if (shiny::is.reactive(data)) {
    data <- data()
  }

  # Early return if null
  if (is.null(data)) {
    return(i18n$t("No data present."))
  }

  n <- nrow(data)

  # Early return if empty
  if (n == 0L) {
    return(i18n$t("No data present."))
  }

  n_var <- ncol(data)

  # Faster complete.cases alternative using rowSums on NA matrix
  n_complete <- n - sum(rowSums(is.na(data)) > 0L)
  p_complete <- signif(100 * n_complete / n, 3)

  glue::glue(
    i18n$t(
      "{data_text} has {n} observations and {n_var} variables, with {n_complete} ({p_complete} %) complete cases."
    )
  )
}


#' Filter function to filter data set by variable type
#'
#' @param data data frame
#' @param type vector of data types (recognised: data_types)
#'
#' @returns data.frame
#' @export
#'
#' @examples
#' default_parsing(mtcars) |>
#'   data_type_filter(type = c("categorical", "continuous")) |>
#'   attributes()
#' default_parsing(mtcars) |>
#'   data_type_filter(type = NULL) |>
#'   attributes()
#' \dontrun{
#' default_parsing(mtcars) |> data_type_filter(type = c("test", "categorical", "continuous"))
#' }
data_type_filter <- function(data, type) {
  ## Please ensure to only provide recognised data types
  assertthat::assert_that(all(type %in% names(data_types())))

  if (!is.null(type)) {
    out <- data[data_type(data) %in% type]
    code <- rlang::call2(
      "data_type_filter",
      !!!list(type = type),
      .ns = "FreesearchR"
    )
    attr(out, "code") <- code
  } else {
    out <- data
  }
  out
}

#' Drop-in replacement for the base::sort_by with option to remove NAs
#'
#' @param x x
#' @param y y
#' @param na.rm remove NAs
#' @param ... passed to base_sort_by
#'
#' @returns vector
#' @export
#'
#' @examples
#' sort_by(c("Multivariable", "Univariable"), c("Univariable", "Minimal", "Multivariable"))
sort_by <- function(x, y, na.rm = FALSE, ...) {
  out <- base::sort_by(x, y, ...)
  if (na.rm == TRUE) {
    out[!is.na(out)]
  } else {
    out
  }
}


get_ggplot_label <- function(data, label) {
  assertthat::assert_that(ggplot2::is_ggplot(data))
  data$labels[[label]]
}


#' Return if available
#'
#' @param data vector
#' @param default assigned value for missings
#'
#' @returns vector
#' @export
#'
#' @examples
#' NULL |> if_not_missing("new")
#' c(2, "a", NA) |> if_not_missing()
#' "See" |> if_not_missing()
if_not_missing <- function(data, default = NULL) {
  if (length(data) > 1) {
    Reduce(c, lapply(data, if_not_missing))
  } else if (is.na(data) || is.null(data)) {
    return(default)
  } else {
    return(data)
  }
}


#' Merge list of expressions
#'
#' @param data list
#'
#' @returns expression
#' @export
#'
#' @examples
#' list(
#'   rlang::call2(.fn = "select", !!!list(c("cyl", "disp")), .ns = "dplyr"),
#'   rlang::call2(.fn = "default_parsing", .ns = "FreesearchR")
#' ) |> merge_expression()
merge_expression <- function(data) {
  Reduce(
    f = function(x, y) {
      rlang::expr(!!x %>% !!y)
    },
    x = data
  )
}

#' Reduce character vector with the native pipe operator or character string
#'
#' @param data list
#'
#' @returns character string
#' @export
#'
#' @examples
#' list(
#'   "mtcars",
#'   rlang::call2(.fn = "select", !!!list(c("cyl", "disp")), .ns = "dplyr"),
#'   rlang::call2(.fn = "default_parsing", .ns = "FreesearchR")
#' ) |>
#'   lapply(expression_string) |>
#'   pipe_string() |>
#'   expression_string("data<-")
pipe_string <- function(data, collapse = "|>\n") {
  if (is.list(data)) {
    Reduce(
      f = function(x, y) {
        glue::glue("{x}{collapse}{y}")
      },
      x = data
    )
  } else {
    data
  }
}

#' Deparses expression as string, substitutes native pipe and adds assign
#'
#' @param data expression
#'
#' @returns string
#' @export
#'
#' @examples
#' list(
#'   as.symbol(paste0("mtcars$", "mpg")),
#'   rlang::call2(.fn = "select", !!!list(c("cyl", "di  sp")), .ns = "dplyr"),
#'   rlang::call2(.fn = "default_parsing", .ns = "FreesearchR")
#' ) |>
#'   merge_expression() |>
#'   expression_string()
expression_string <- function(data, assign.str = "") {
  exp.str <- if (is.call(data)) {
    deparse(data)
  } else {
    data
  }

  out <- paste0(
    assign.str,
    gsub(
      "%>%",
      "|>\n",
      paste(
        gsub(
          '"',
          "'",
          paste(exp.str, collapse = "")
        ),
        collapse = ""
      )
    )
  )
  out <- collapse_spaces(out, preserve_newlines = FALSE)
  gsub("`", "", out)
}

#' Substitue spaces/tabs with single space excluding text within quotes
#'
#' @description
#' Written assisted by Claude.ai. It is long and possibly too complicated,
#' but it works
#'
#'
#' @param x character string
#' @param preserve_newlines flag to preserve new lines
#'
#' @returns character string
#'
#' @examples
#' collapse_spaces(c("cyl", "di sp","s e   d","d  e'dl  e'"))
collapse_spaces <- function(x, preserve_newlines = TRUE) {
  # Function to process a single string
  process_string <- function(text) {
    # Pattern to match single-quoted strings
    quote_pattern <- "'[^']*'"

    # Find all quoted strings and their positions
    quotes <- gregexpr(quote_pattern, text, perl = TRUE)[[1]]

    if (quotes[1] == -1) {
      # No quoted strings, process entire text
      if (preserve_newlines) {
        return(gsub("[ \\t]{1,}", " ", text))
      } else {
        return(gsub("\\s{1,}", " ", text))
      }
    }

    # Extract quoted strings
    quote_lengths <- attr(quotes, "match.length")
    quoted_parts <- substring(text, quotes, quotes + quote_lengths - 1)

    # Create placeholders
    placeholders <- paste0("__QUOTE_", seq_along(quoted_parts), "__")

    # Replace quoted strings with placeholders
    result <- text
    for (i in seq_along(quoted_parts)) {
      result <- sub(quote_pattern, placeholders[i], result, perl = TRUE)
    }

    # Collapse spaces in non-quoted parts
    if (preserve_newlines) {
      result <- gsub("[ \\t]{2,}", "", result)
    } else {
      result <- gsub("\\s{2,}", "", result)
    }

    # Restore quoted strings
    for (i in seq_along(quoted_parts)) {
      result <- sub(placeholders[i], quoted_parts[i], result, fixed = TRUE)
    }

    return(result)
  }

  # Apply to each element of vector
  sapply(x, process_string, USE.NAMES = FALSE)
}

#' Very simple function to remove nested lists, like when uploading .rds
#'
#' @param data data
#'
#' @returns data.frame
#' @export
#'
#' @examples
#' dplyr::tibble(a = 1:10, b = rep(list("a"), 10)) |> remove_nested_list()
#' dplyr::tibble(a = 1:10, b = rep(list(c("a", "b")), 10)) |> as.data.frame()
remove_nested_list <- function(data) {
  data[!sapply(data, is.list)]
}


#' (Re)label columns in data.frame
#'
#' @param data data.frame to be labelled
#' @param label named list or vector
#'
#' @returns data.frame
#' @export
#'
#' @examples
#' ls <- list("mpg" = "", "cyl" = "Cylinders", "disp" = "", "hp" = "", "drat" = "", "wt" = "", "qsec" = "", "vs" = "", "am" = "", "gear" = "", "carb" = "")
#' ls2 <- c("mpg" = "", "cyl" = "Cylinders", "disp" = "", "hp" = "Horses", "drat" = "", "wt" = "", "qsec" = "", "vs" = "", "am" = "", "gear" = "", "carb" = "")
#' ls3 <- c("mpg" = "", "cyl" = "", "disp" = "", "hp" = "Horses", "drat" = "", "wt" = "", "qsec" = "", "vs" = "", "am" = "", "gear" = "", "carb" = "")
#' mtcars |>
#'   set_column_label(ls) |>
#'   set_column_label(ls2) |>
#'   set_column_label(ls3)
#' rlang::expr(FreesearchR::set_column_label(label = !!ls3)) |> expression_string()
set_column_label <- function(data, label, overwrite = TRUE) {
  purrr::imap(data, function(.data, .name) {
    ls <- if (is.list(label)) {
      unlist(label)
    } else {
      label
    }
    ls[ls == ""] <- NA
    if (.name %in% names(ls)) {
      out <- REDCapCAST::set_attr(
        .data,
        unname(ls[.name]),
        attr = "label",
        overwrite = overwrite
      )
      remove_empty_attr(out)
    } else {
      .data
    }
  }) |>
    dplyr::bind_cols(.name_repair = "unique_quiet")
}


#' Append a column to a data.frame
#'
#' @param data data
#' @param column new column (vector) or data.frame with 1 column
#' @param name new name (pre-fix)
#' @param index desired location. May be "left", "right" or numeric index.
#'
#' @returns data.frame
#' @export
#'
#' @examples
#' mtcars |>
#'   dplyr::mutate(mpg_cut = mpg) |>
#'   append_column(mtcars$mpg, "mpg_cutter")
append_column <- function(data, column, name, index = "right") {
  assertthat::assert_that(NCOL(column) == 1)
  assertthat::assert_that(length(index) == 1)

  if (index == "right") {
    index <- ncol(data) + 1
  } else if (index == "left") {
    index <- 1
  } else if (is.numeric(index)) {
    if (index > ncol(data)) {
      index <- ncol(data) + 1
    }
  } else {
    index <- ncol(data) + 1
  }

  ## Identifying potential naming conflicts
  nm_conflicts <- names(data)[startsWith(names(data), name)]
  ## Simple attemt to create new unique name
  if (length(nm_conflicts) > 0) {
    name <- glue::glue("{name}_{length(nm_conflicts)+1}")
  }
  ## If the above not achieves a unique name, the generic approach is used
  if (name %in% names(data)) {
    name <- make.names(c(name, names(data)), unique = TRUE)[1]
  }
  new_df <- setNames(data.frame(column), name)

  list(
    data[seq_len(index - 1)],
    new_df,
    if (!index > ncol(data)) {
      data[index:ncol(data)]
    }
  ) |>
    dplyr::bind_cols()
}


#' Test if element is identical to the previous
#'
#' @param data data. vector, data.frame or list
#' @param no.name logical to remove names attribute before testing
#'
#' @returns logical vector
#' @export
#'
#' @examples
#' c(1, 1, 2, 3, 3, 2, 4, 4) |> is_identical_to_previous()
#' mtcars[c(1, 1, 2, 3, 3, 2, 4, 4)] |> is_identical_to_previous()
#' list(1, 1, list(2), "A", "a", "a") |> is_identical_to_previous()
is_identical_to_previous <- function(data, no.name = TRUE) {
  if (is.data.frame(data)) {
    lagged <- data.frame(FALSE, data[seq_len(length(data) - 1)])
  } else {
    lagged <- c(FALSE, data[seq_len(length(data) - 1)])
  }

  vapply(
    seq_len(length(data)),
    \(.x) {
      if (isTRUE(no.name)) {
        identical(unname(lagged[.x]), unname(data[.x]))
      } else {
        identical(lagged[.x], data[.x])
      }
    },
    FUN.VALUE = logical(1)
  )
}


#' Simplified version of the snakecase packages to_snake_case
#'
#' @param data character string vector
#'
#' @returns vector
#' @export
#'
#' @examples
#' c("foo bar", "fooBar21", "!!Foo'B'a-r", "foo_bar", "F  OO bar") |> simple_snake()
simple_snake <- function(data) {
  gsub(
    "[\\s+]",
    "_",
    gsub("[^\\w\\s:-]", "", tolower(data), perl = TRUE),
    perl = TRUE
  )
}

#' Data type assessment.
#'
#' @description
#' These are more overall than the native typeof. This is used to assess a more
#' meaningful "clinical" data type.
#'
#' @param data vector or data.frame. if data frame, each column is evaluated.
#'
#' @returns outcome type
#' @export
#'
#' @examples
#' mtcars |>
#'   default_parsing() |>
#'   lapply(data_type)
#' mtcars |>
#'   default_parsing() |>
#'   data_type()
#' c(1, 2) |> data_type()
#' 1 |> data_type()
#' c(rep(NA, 10)) |> data_type()
#' sample(1:100, 50) |> data_type()
#' factor(letters[1:20]) |> data_type()
#' as.Date(1:20) |> data_type()
data_type <- function(data) {
  if (is.data.frame(data)) {
    sapply(data, data_type)
  } else {
    cl_d <- class(data)
    l_unique <- length(unique(na.omit(data)))
    if (all(is.na(data))) {
      out <- "empty"
    } else if (l_unique < 2) {
      out <- "monotone"
    } else if (
      any(c("factor", "logical") %in% cl_d) |
        l_unique == 2
    ) {
      if (identical("logical", cl_d) | l_unique == 2) {
        out <- "dichotomous"
      } else {
        # if (is.ordered(data)) {
        #   out <- "ordinal"
        # } else {
        out <- "categorical"
        # }
      }
    } else if (identical(cl_d, "character")) {
      out <- "text"
    } else if (any(c("hms", "Date", "POSIXct", "POSIXt") %in% cl_d)) {
      out <- "datetime"
    } else if (
      any(c("numeric", "integer") %in% cl_d) & is.sequential(data)
    ) {
      out <-  "sequential"
    } else if (l_unique > 2) {
      ## Previously had all thinkable classes
      ## Now just assumes the class has not been defined above
      ## any(c("numeric", "integer", "hms", "Date", "timediff") %in% cl_d) &
      out <- "continuous"
    } else {
      out <- "unknown"
    }

    out
  }
}


#' Test if variable is increasing sequential order
#'
#' @description
#' Defaults to loose testing, by testing difference to previous
#' is positive. Set an interval for more strict testing.
#'
#' @param x variable
#' @param interval numeric interval for strict testing. Default is NULL.
#'
#' @returns logical
#' @export
#'
#' @examples
#' 1:10 |> is.sequential()
#' 20:10 |> is.sequential()
#' c(1,3,4,5,9)|> is.sequential()
#' c(1,3,4,5,9)|> is.sequential(interval=2)
is.sequential <- function(x, interval = NULL) {
  if (!is.null(interval) & is.numeric(NULL) & length(interval) == 1) {
    # Strict testing
    all(diff(x) == interval)
  } else {
    # Loose testing
    all(diff(x) > 0)
  }
}

#' Recognised data types from data_type
#'
#' @returns vector
#' @export
#'
#' @examples
#' data_types()
data_types <- function() {
  list(
    "empty" = list(descr = "Variable of all NAs", classes = "Any class"),
    "monotone" = list(
      descr = "Variable with only one unique value",
      classes = "Any class"
    ),
    "dichotomous" = list(
      descr = "Variable with only two unique values",
      classes = "Any class"
    ),
    "categorical" = list(
      descr = "Factor variable",
      classes = "factor (ordered or unordered)"
    ),
    "text" = list(descr = "Character variable", classes = "character"),
    "datetime" = list(
      descr = "Variable of time, date or datetime values",
      classes = "hms, Date, POSIXct and POSIXt"
    ),
    "continuous" = list(
      descr = "Numeric variable",
      classes = "numeric, integer or double"
    ),
    "sequential" = list(
      descr = "An increasing sequence (like IDs)",
      classes = "numeric, integer or double"
    ),
    "unknown" = list(
      descr = "Anything not falling within the previous",
      classes = "Any other class"
    )
  )
}

non_character_cols <- function(df) {
  if (shiny::is.reactive(df)) {
    df <- df()
  }
  df[, !sapply(df, is.character), drop = FALSE]
}

apply_idea_filter <- function(
  filtered_reactive,
  df_target,
  env = parent.frame()
) {
  # If this ever brakes, the solution will have to be to modify the original filter function
  if (shiny::is.reactive(df_target)) {
    df_target <- df_target()
  }

  result <- if (shiny::is.reactive(filtered_reactive)) {
    filtered_reactive()
  } else {
    filtered_reactive
  }
  filter_code <- attr(result, "code")

  if (is.null(filter_code)) {
    return(df_target)
  }

  deparsed <- paste(deparse(filter_code), collapse = "")

  if (is.symbol(filter_code) || !grepl("filter(", deparsed, fixed = TRUE)) {
    return(df_target)
  }

  extract_filters <- function(code) {
    filters <- list()
    while (!is.symbol(code) && deparse(code[[1]]) == "%>%") {
      rhs <- code[[3]]
      if (deparse(rhs[[1]]) == "filter") {
        filters <- c(list(rhs), filters)
      }
      code <- code[[2]]
    }
    if (!is.symbol(code) && deparse(code[[1]]) == "filter") {
      filters <- c(list(code), filters)
    }
    filters
  }

  tryCatch(
    {
      out <- df_target
      for (f in extract_filters(filter_code)) {
        args <- lapply(rlang::call_args(f), function(arg) {
          rlang::new_quosure(arg, env = env)
        })
        out <- dplyr::filter(out, !!!args)
      }
      out
    },
    error = function(e) {
      warning("Could not apply filter: ", conditionMessage(e))
      df_target
    }
  )
}


########
#### Current file: /Users/au301842/FreesearchR/R//hosted_version.R 
########

hosted_version <- function()'v26.12.6'


########
#### Current file: /Users/au301842/FreesearchR/R//html_dependency_freesearchr.R 
########

html_dependency_FreesearchR <- function() {
  htmltools::htmlDependency(
    name = "FreesearchR",
    version = packageVersion("FreesearchR"),
    src = list(href = "FreesearchR", file = "assets"),
    package = "FreesearchR",
    script = "js/FreesearchR.js",
    stylesheet = "css/FreesearchR.css"
  )
}


########
#### Current file: /Users/au301842/FreesearchR/R//import_globalenv-ext.R 
########




#' @title Import data from an Environment
#'
#' @description Let the user select a dataset from its own environment or from a package's environment.
#' Modified from datamods
#'
#' @param id Module's ID.
#' @param globalenv Search for data in Global environment.
#' @param packages Name of packages in which to search data.
#' @param title Module's title, if `TRUE` use the default title,
#'  use `NULL` for no title or a `shiny.tag` for a custom one.
#'
#' @export
#'
#' @name import-globalenv
#'
import_globalenv_ui <- function(id,
                                globalenv = TRUE,
                                packages = datamods::get_data_packages(),
                                title = TRUE) {
  ns <- NS(id)

  choices <- list()
  if (isTRUE(globalenv)) {
    choices <- append(choices, "Global Environment")
  }
  if (!is.null(packages)) {
    choices <- append(choices, list(Packages = as.character(packages)))
  }

  if (isTRUE(globalenv)) {
    selected <- "Global Environment"
    select_label <- i18n$t("Select a dataset from your environment or sample dataset from a package.")
  } else {
    selected <- packages[1]
    select_label <- i18n$t("Select a sample dataset from a package.")
  }

  if (isTRUE(title)) {
    title <- tags$h4(i18n$t("Import a dataset from an environment"), class = "datamods-title")
  }

  tags$div(
    class = "datamods-import",
    datamods:::html_dependency_datamods(),
    title,
    shinyWidgets::pickerInput(
      inputId = ns("env"),
      label = i18n$t("Select a data source:"),
      choices = choices,
      selected = selected,
      width = "100%",
      options = list(
        "title" = i18n$t("Select source"),
        "live-search" = TRUE,
        "size" = 10
      )
    ),
    shinyWidgets::pickerInput(
      inputId = ns("data"),
      label = i18n$t("Select a dataset:"),
      # selected = character(0),
      choices = NULL,
      # options = list(title = i18n$t("List of datasets...")),
      width = "100%"
    ),
    tags$div(
      id = ns("import-placeholder"),
      shinyWidgets::alert(
        id = ns("import-result"),
        status = "info",
        tags$b(i18n$t("No data selected!")),
        select_label,
        dismissible = TRUE
      )
    ),
    uiOutput(
      outputId = ns("container_valid_btn"),
      style = "margin-top: 20px;"
    )
  )
}



#' @param btn_show_data Display or not a button to display data in a modal window if import is successful.
#'
#' @param show_data_in Where to display data: in a `"popup"` or in a `"modal"` window.
#' @param trigger_return When to update selected data:
#'  `"button"` (when user click on button) or
#'  `"change"` (each time user select a dataset in the list).
#' @param return_class Class of returned data: `data.frame`, `data.table`, `tbl_df` (tibble) or `raw`.
#' @param reset A `reactive` function that when triggered resets the data.
#' @param limit_data upper limit to imported data
#'
#' @export
#'
#' @importFrom shiny moduleServer reactiveValues observeEvent reactive removeUI is.reactive icon actionLink isTruthy
#' @importFrom htmltools tags tagList
#' @importFrom shinyWidgets updatePickerInput
#'
#' @rdname import-globalenv
import_globalenv_server <- function(id,
                                    btn_show_data = TRUE,
                                    show_data_in = c("popup", "modal"),
                                    trigger_return = c("button", "change"),
                                    return_class = c("data.frame", "data.table", "tbl_df", "raw"),
                                    reset = reactive(NULL),
                                    limit_data = NULL) {
  trigger_return <- match.arg(trigger_return)
  return_class <- match.arg(return_class)

  module <- function(input, output, session) {
    ns <- session$ns
    imported_rv <- reactiveValues(data = NULL, name = NULL)
    temporary_rv <- reactiveValues(data = NULL,
                                   name = NULL,
                                   status = NULL)

    observeEvent(reset(), {
      temporary_rv$data <- NULL
      temporary_rv$name <- NULL
      temporary_rv$status <- NULL
    })

    output$container_valid_btn <- renderUI({
      if (identical(trigger_return, "button")) {
        button_import()
      }
    })

    observeEvent(input$env, {

      if (identical(input$env, "Global Environment")) {
        choices <- datamods:::search_obj("data.frame")
      } else {
        choices <- datamods:::list_pkg_data(input$env)
      }
      if (is.null(choices)) {
        choices <- i18n$t("No dataset here...")
        choicesOpt <- list(disabled = TRUE)
      } else {
        choicesOpt <- list(subtext = get_dimensions(choices,filter_df=TRUE))

        ## choices are corrected if GlobalEnv is not chosen
        if (!identical(input$env, "Global Environment")) {
          choices <- structure(names(choicesOpt$subtext),
                               package = attr(choices, "package"))
        }

      }
      temporary_rv$package <- attr(choices, "package")
      shinyWidgets::updatePickerInput(
        session = session,
        inputId = "data",
        selected = character(0),
        choices = choices,
        choicesOpt = choicesOpt,
        options = list(
          title = i18n$t("List of datasets..."),
          "live-search" = TRUE
        )
      )
    })

    observe(
      shinyWidgets::alert(
        id = "import-result",
        status = "info",
        tags$b(i18n$t("No data selected!")),
        i18n$t(
          "Use a dataset from your environment or from the environment of a package."
        ),
        dismissible = TRUE
      )
    )


    observeEvent(input$trigger, {
      if (identical(trigger_return, "change")) {
        datamods:::hideUI(selector = paste0("#", ns("container_valid_btn")))
      }
    })



    observeEvent(input$data,
                 {
                   if (!isTruthy(input$data)) {
                     datamods:::toggle_widget(inputId = "confirm", enable = FALSE)
                     datamods:::insert_alert(
                       selector = ns("import"),
                       status = "info",
                       tags$b(i18n$t("No data selected!")),
                       i18n$t(
                         "Use a dataset from your environment or from the environment of a package."
                       )
                     )
                   } else {

                     name_df <- input$data

                     if (!is.null(temporary_rv$package)) {
                       attr(name_df, "package") <- temporary_rv$package
                     }

                     imported <- try(get_env_data(name_df), silent = TRUE)

                     if (inherits(imported, "try-error") ||
                         NROW(imported) < 1) {
                       datamods:::toggle_widget(inputId = "confirm", enable = FALSE)
                       datamods:::insert_error(mssg = i18n$t(attr(imported, "condition")$message))
                       temporary_rv$status <- "error"
                       temporary_rv$data <- NULL
                       temporary_rv$name <- NULL
                     } else {
                       datamods:::toggle_widget(inputId = "confirm", enable = TRUE)
                       datamods:::insert_alert(
                         selector = ns("import"),
                         status = "success",
                         make_success_alert(
                           data = imported,
                           trigger_return = trigger_return,
                           btn_show_data = btn_show_data
                         )
                       )
                       pkg <- attr(name_df, "package")
                       if (!is.null(pkg)) {
                         name <- paste(pkg, input$data, sep = "::")
                       } else {
                         name <- input$data
                       }
                       name <- trimws(sub("\\(([^\\)]+)\\)", "", name))
                       temporary_rv$status <- "success"

                       temporary_rv$data <- limit_data_size(imported,limit = limit_data)
                       temporary_rv$name <- name
                     }
                   }
                 },
                 ignoreInit = TRUE,
                 ignoreNULL = FALSE)


    observeEvent(input$see_data, {
      show_data(temporary_rv$data,
                title = i18n$t("Imported data"),
                type = show_data_in)
    })

    observeEvent(input$confirm, {
      imported_rv$data <- temporary_rv$data
      imported_rv$name <- temporary_rv$name
    })


    if (identical(trigger_return, "button")) {
      return(list(
        status = reactive(temporary_rv$status),
        name = reactive(imported_rv$name),
        data = reactive(datamods:::as_out(imported_rv$data, return_class))
      ))
    } else {
      return(list(
        status = reactive(temporary_rv$status),
        name = reactive(temporary_rv$name),
        data = reactive(datamods:::as_out(temporary_rv$data, return_class))
      ))
    }
  }

  moduleServer(id = id, module = module)
}







# utils -------------------------------------------------------------------


#' Get packages containing datasets
#'
#' @return a character vector of packages names
#' @export
#'
#' @importFrom utils data
#'
#' @examples
#' if (interactive()) {
#'
#'   get_data_packages()
#'
#' }
get_data_packages <- function() {
  suppressWarnings({
    pkgs <- data(package = .packages(all.available = TRUE))
  })
  unique(pkgs$results[, 1])
}


#' List dataset contained in a package
#'
#' @param pkg Name of the package, must be installed.
#'
#' @return a \code{character} vector or \code{NULL}.
#' @export
#'
#' @importFrom utils data
#'
#' @examples
#'
#' list_pkg_data("ggplot2")
list_pkg_data <- function(pkg) {
  if (isTRUE(requireNamespace(pkg, quietly = TRUE))) {
    list_data <- data(package = pkg, envir = environment())$results[, "Item"]
    list_data <- sort(list_data)
    attr(list_data, "package") <- pkg
    if (length(list_data) < 1) {
      NULL
    } else {
      unname(list_data)
    }
  } else {
    NULL
  }
}

#' @importFrom utils data
get_env_data <- function(obj, env = globalenv()) {
  pkg <- attr(obj, "package")
  re <- regexpr(pattern = "\\(([^\\)]+)\\)", text = obj)
  obj_ <- substr(
    x = obj,
    start = re + 1,
    stop = re + attr(re, "match.length") - 2
  )
  obj <- gsub(pattern = "\\s.*",
              replacement = "",
              x = obj)
  if (obj %in% ls(name = env)) {
    get(x = obj, envir = env)
  } else if (!is.null(pkg) && !identical(pkg, "")) {
    res <- suppressWarnings(try(get(utils::data(
      list = obj,
      package = pkg,
      envir = environment()
    )), silent = TRUE))
    if (!inherits(res, "try-error"))
      return(res)
    data(list = obj_,
         package = pkg,
         envir = environment())
    get(obj, envir = environment())
  } else {
    NULL
  }
}


#' Extension of the helper function from datamods
#'
#' @param objs objs
#' @param filter_df flag to only include data frames
#'
#' @returns vector of data frames with the package names as attr
get_dimensions <- function(objs,filter_df=TRUE) {
  if (is.null(objs)){
    return(NULL)
    }
  dataframes_dims <- Map(
    f = function(name, pkg) {
      attr(name, "package") <- pkg
      tmp <- suppressWarnings(get_env_data(name))
      if (is.data.frame(tmp)) {
        sprintf("%d obs. of  %d variables", nrow(tmp), ncol(tmp))
      } else if (isFALSE(filter_df)) {
        i18n$t("Not a data.frame")
      }
    },
    name = objs,
    pkg = if (!is.null(attr(objs, "package"))) {
      attr(objs, "package")
    } else {
      character(1)
    }
  )
  unlist(dataframes_dims)
}


########
#### Current file: /Users/au301842/FreesearchR/R//import-file-ext.R 
########

#' @title Import data from a file
#'
#' @description Let user upload a file and import data
#'
#' @param preview_data Show or not a preview of the data under the file input.
#' @param file_extensions File extensions accepted by [shiny::fileInput()], can also be MIME type.
#' @param layout_params How to display import parameters : in a dropdown button or inline below file input.
#'
#' @export
#'
#' @name import-file
#'
#'
import_file_ui <- function(id,
                           title = "",
                           preview_data = TRUE,
                           file_extensions = c(".csv",
                                               ".txt",
                                               ".xls",
                                               ".xlsx",
                                               ".rds",
                                               ".fst",
                                               ".sas7bdat",
                                               ".sav"),
                           layout_params = c("dropdown", "inline"),
                           limit_default = 10000,
                           limit_upper = 10000,
                           limit_lower = 0) {
  ns <- shiny::NS(id)

  if (!is.null(layout_params)) {
    layout_params <- match.arg(layout_params)
  }

  if (isTRUE(title)) {
    title <- shiny::tags$h4("Import a file", class = "datamods-title")
  }


  params_ui <- shiny::fluidRow(
    shiny::column(
      width = 6,
      shinyWidgets::numericInputIcon(
        inputId = ns("skip_rows"),
        label = i18n$t("Rows to skip before reading data:"),
        value = 0,
        min = 0,
        icon = list("n ="),
        size = "sm",
        width = "100%"
      ),
      shiny::tagAppendChild(
        shinyWidgets::textInputIcon(
          inputId = ns("na_label"),
          label = i18n$t("Missing values character(s):"),
          value = "NA,,'',na",
          icon = list("NA"),
          size = "sm",
          width = "100%"
        ),
        shiny::helpText(
          phosphoricons::ph("info"),
          i18n$t("if several use a comma (',') to separate them")
        )
      ),
      shiny::tagAppendChild(
        shinyWidgets::numericInputIcon(
          inputId = ns("size_limit"),
          label = i18n$t("Maximum number of observations:"),
          value = limit_default,
          min = limit_lower,
          max = limit_upper,
          icon = list("n ="),
          size = "sm",
          width = "100%"
        ),
        shiny::helpText(
          phosphoricons::ph("info"),
          i18n$t("setting to 0 includes all")
        )
      )
    ),
    shiny::column(
      width = 6,
      shinyWidgets::textInputIcon(
        inputId = ns("dec"),
        label = i18n$t("Decimal separator:"),
        value = ".",
        icon = list("0.00"),
        size = "sm",
        width = "100%"
      ),
      selectInputIcon(
        inputId = ns("encoding"),
        label = i18n$t("Encoding:"),
        choices = c("UTF-8" = "UTF-8", "Latin1" = "latin1"),
        icon = phosphoricons::ph("text-aa"),
        size = "sm",
        width = "100%"
      )
    )
  )

  file_ui <- shiny::tagAppendAttributes(
    shiny::fileInput(
      inputId = ns("file"),
      label = i18n$t("Upload a file:"),
      buttonLabel = i18n$t("Browse..."),
      placeholder = "No file selected; maximum file size is 5 mb",
      accept = file_extensions,
      width = "100%",
      ## A solution to allow multiple file upload is being considered
      multiple = FALSE
    ),
    class = "mb-0"
  )
  if (identical(layout_params, "dropdown")) {
    file_ui <- shiny::tags$div(
      style = htmltools::css(
        display = "grid",
        gridTemplateColumns = "1fr 50px",
        gridColumnGap = "10px"
      ),
      file_ui,
      shiny::tags$div(
        class = "shiny-input-container",
        shiny::tags$label(
          class = "control-label",
          `for` = ns("dropdown_params"),
          "...",
          style = htmltools::css(visibility = "hidden")
        ),
        shinyWidgets::dropMenu(
          shiny::actionButton(
            inputId = ns("dropdown_params"),
            label = phosphoricons::ph("gear", title = "Parameters"),
            width = "50px",
            class = "px-1"
          ),
          params_ui
        )
      )
    )
  }
  shiny::tags$div(
    class = "datamods-import",
    datamods:::html_dependency_datamods(),
    title,
    file_ui,
    if (identical(layout_params, "inline"))
      params_ui,
    shiny::tags$div(
      class = "hidden",
      id = ns("sheet-container"),
      shinyWidgets::pickerInput(
        inputId = ns("sheet"),
        label = i18n$t("Select sheet to import:"),
        choices = NULL,
        width = "100%",
        multiple = TRUE
      )
    ),
    shiny::tags$div(
      id = ns("import-placeholder"),
      shinyWidgets::alert(
        id = ns("import-result"),
        status = "info",
        shiny::tags$b(i18n$t("No file selected.")),
        # shiny::textOutput(ns("trans_format_text")),
        # This is the easiest solution, though not gramatically perfect
        i18n$t("You can choose between these file types:"),
        paste(file_extensions, collapse = ", "),
        # sprintf("You can import %s files", paste(file_extensions, collapse = ", ")),
        dismissible = TRUE
      )
    ),
    if (isTRUE(preview_data)) {
      toastui::datagridOutput2(outputId = ns("table"))
    },
    shiny::uiOutput(
      outputId = ns("container_confirm_btn"),
      style = "margin-top: 20px;"
    ),
    tags$div(
      style = htmltools::css(display = "none"),
      shiny::checkboxInput(
        inputId = ns("preview_data"),
        label = NULL,
        value = isTRUE(preview_data)
      )
    )
  )
}

#'
#' @export
#'
#'
#' @rdname import-file
import_file_server <- function(id,
                               btn_show_data = TRUE,
                               show_data_in = c("popup", "modal"),
                               trigger_return = c("button", "change"),
                               return_class = c("data.frame", "data.table", "tbl_df", "raw"),
                               reset = reactive(NULL)) {
  read_fns <- list(
    ods = "import_ods",
    dta = "import_dta",
    csv = "import_delim",
    tsv = "import_delim",
    txt = "import_delim",
    xls = "import_xls",
    xlsx = "import_xls",
    rds = "import_rds"
  )

  trigger_return <- match.arg(trigger_return)
  return_class <- match.arg(return_class)

  module <- function(input, output, session) {
    ns <- session$ns
    imported_rv <- shiny::reactiveValues(data = NULL, name = NULL)
    temporary_rv <- shiny::reactiveValues(
      data = NULL,
      name = NULL,
      status = NULL,
      sheets = 1
    )

    shiny::observeEvent(reset(), {
      temporary_rv$data <- NULL
      temporary_rv$name <- NULL
      temporary_rv$status <- NULL
    })

    output$container_confirm_btn <- shiny::renderUI({
      if (identical(trigger_return, "button")) {
        datamods:::button_import()
      }
    })

    # ## Translations
    # shiny::observe({
    #   output$trans_format_text <- shiny::renderText(glue::glue(i18n$t("You can import {file_extensions_text} files")))
    # })

    shiny::observeEvent(input$file, {
      ## Several steps are taken to ensure no errors on changed input file
      temporary_rv$sheets <- 1
      if (isTRUE(is_workbook(input$file$datapath))) {
        if (isTRUE(is_excel(input$file$datapath))) {
          temporary_rv$sheets <- readxl::excel_sheets(input$file$datapath)
        } else if (isTRUE(is_ods(input$file$datapath))) {
          temporary_rv$sheets <- readODS::ods_sheets(input$file$datapath)
        }
        selected <- temporary_rv$sheets[1]

        shinyWidgets::updatePickerInput(
          session = session,
          inputId = "sheet",
          selected = selected,
          choices = temporary_rv$sheets
        )
        datamods:::showUI(paste0("#", ns("sheet-container")))
      } else {
        datamods:::hideUI(paste0("#", ns("sheet-container")))
      }
    })

    observeEvent(
      list(
        input$file,
        input$sheet,
        input$skip_rows,
        input$dec,
        input$encoding,
        input$na_label,
        input$size_limit
      ),
      {
        req(input$file)
        req(input$size_limit)

        if (!all(input$sheet %in% temporary_rv$sheets)) {
          sheets <- 1
        } else {
          sheets <- input$sheet
        }

        extension <- tools::file_ext(input$file$datapath)

        parameters <- list(
          file = input$file$datapath,
          sheet = sheets,
          skip = input$skip_rows,
          dec = input$dec,
          encoding = input$encoding,
          na.strings = datamods:::split_char(input$na_label)
        )

        parameters <- parameters[which(names(parameters) %in% rlang::fn_fmls_names(get(read_fns[[extension]])))]
        # parameters <- parameters[which(names(parameters) %in% rlang::fn_fmls_names(read_fns[[extension]]))]
        imported <- try(rlang::exec(read_fns[[extension]], !!!parameters), silent = TRUE)
        code <- rlang::call2(read_fns[[extension]], !!!modifyList(parameters, list(file = input$file$name)), .ns = "FreesearchR")

        if (inherits(imported, "try-error")) {
          imported <- try(rlang::exec(rio::import, !!!parameters[1]), silent = TRUE)
          code <- rlang::call2("import", !!!list(file = input$file$name), .ns = "rio")
        }

        if (inherits(imported, "try-error") || NROW(imported) < 1) {
          datamods:::toggle_widget(inputId = "confirm", enable = FALSE)
          datamods:::insert_error(mssg = i18n$t(attr(imported, "condition")$message))
          temporary_rv$status <- "error"
          temporary_rv$data <- NULL
          temporary_rv$name <- NULL
          temporary_rv$code <- NULL
        } else {
          datamods:::toggle_widget(inputId = "confirm", enable = TRUE)

          datamods:::insert_alert(
            selector = ns("import"),
            status = "success",
            make_success_alert(
              data = imported,
              trigger_return = trigger_return,
              btn_show_data = btn_show_data,
              extra = if (isTRUE(input$preview_data))
                i18n$t("First five rows are shown below:")
            )
          )

          ## As a protective measure, the dataset size is capped at cell limit
          imported <- limit_data_size(imported, limit = input$size_limit)

          temporary_rv$status <- "success"
          temporary_rv$data <- imported
          temporary_rv$name <- input$file$name
          temporary_rv$code <- code
        }
      },
      ignoreInit = TRUE
    )

    observeEvent(input$see_data, {
      tryCatch({
        datamods:::show_data(
          default_parsing(temporary_rv$data),
          title = i18n$t("Imported data"),
          type = show_data_in
        )
      }, # warning = function(warn) {
      #     showNotification(warn, type = "warning")
      # },
      error = function(err) {
        showNotification(err, type = "error")
      })
    })

    output$table <- toastui::renderDatagrid2({
      req(temporary_rv$data)
      tryCatch({
        toastui::datagrid(
          data = setNames(
            head(temporary_rv$data, 5),
            make.names(names(temporary_rv$data), unique = TRUE)
          ),
          theme = "striped",
          colwidths = "guess",
          minBodyHeight = 250
        )
      }, error = function(err) {
        showNotification(err, type = "error")
      })
    })

    observeEvent(input$confirm, {
      imported_rv$data <- temporary_rv$data
      imported_rv$name <- temporary_rv$name
      imported_rv$code <- temporary_rv$code
    })

    if (identical(trigger_return, "button")) {
      return(list(
        status = reactive(temporary_rv$status),
        name = reactive(imported_rv$name),
        code = reactive(imported_rv$code),
        data = reactive(datamods:::as_out(imported_rv$data, return_class))
      ))
    } else {
      return(list(
        status = reactive(temporary_rv$status),
        name = reactive(temporary_rv$name),
        code = reactive(temporary_rv$code),
        data = reactive(datamods:::as_out(temporary_rv$data, return_class))
      ))
    }
  }

  moduleServer(id = id, module = module)
}

# utils -------------------------------------------------------------------

is_excel <- function(path) {
  isTRUE(tools::file_ext(path) %in% c("xls", "xlsx"))
}

is_ods <- function(path) {
  isTRUE(tools::file_ext(path) %in% c("ods"))
}

is_sas <- function(path) {
  isTRUE(tools::file_ext(path) %in% c("sas7bdat"))
}

is_workbook <- function(path) {
  is_excel(path) || is_ods(path)
}


# File import functions ---------------------------------------------------

#' Wrapper to ease data file import
#'
#' @param file path to the file
#' @param sheet for Excel files, sheet to read
#' @param skip number of row to skip
#' @param encoding file encoding
#' @param na.strings character(s) to interpret as missing values.
#'
#'
#' @name import-file-type
#'
#' @returns data.frame
#' @export
#'
import_delim <- function(file, skip, encoding, na.strings) {
  data.table::fread(
    file = file,
    na.strings = na.strings,
    skip = skip,
    check.names = TRUE,
    encoding = encoding,
    data.table = FALSE,
    logical01 = TRUE,
    logicalYN = TRUE,
    keepLeadingZeros = TRUE
  )
}


#' @name import-file-type
#'
#' @returns data.frame
#' @export
#'
import_xls <- function(file, sheet, skip, na.strings) {
  tryCatch({
    ## If sheet is null, this allows purrr::map to run
    if (is.null(sheet))
      sheet <- 1

    sheet |>
      purrr::map(\(.x) {
        readxl::read_excel(
          path = file,
          sheet = .x,
          na = na.strings,
          skip = skip,
          .name_repair = "unique_quiet",
          trim_ws = TRUE
        )

        # openxlsx2::read_xlsx(
        #   file = file,
        #   sheet = .x,
        #   skip_empty_rows = TRUE,
        #   start_row = skip - 1,
        #   na.strings = na.strings
        # )
      }) |>
      purrr::reduce(dplyr::full_join)
  }, # warning = function(warn) {
  #   showNotification(paste0(warn), type = "warning")
  # },
  error = function(err) {
    showNotification(paste0(err), type = "error")
  })
}


#' @name import-file-type
#'
#' @returns data.frame
#' @export
#'
import_ods <- function(file, sheet, skip, na.strings) {
  tryCatch({
    if (is.null(sheet))
      sheet <- 1
    sheet |>
      purrr::map(\(.x) {
        readODS::read_ods(
          path = file,
          sheet = .x,
          skip = skip,
          na = na.strings
        )
      }) |>
      purrr::reduce(dplyr::full_join)
  }, # warning = function(warn) {
  #   showNotification(paste0(warn), type = "warning")
  # },
  error = function(err) {
    ?showNotification(paste0(err), type = "error")
  })
}

#' @name import-file-type
#'
#' @returns data.frame
#' @export
#'
import_dta <- function(file) {
  haven::read_dta(file = file, .name_repair = "unique_quiet")
}

#' @name import-file-type
#'
#' @returns data.frame
#' @export
#'
import_rds <- function(file) {
  out <- readr::read_rds(file = file)

  if (is.data.frame(out)) {
    out
  } else if (is.vector(out) && !is.null(dim(out))) {
    ## If the data is a simple vector (simple test), it is coerced to a data.frame
    as.data.frame(out)
  } else {
    ## If not a data.frame and not a vector (probably a list of elements)
    ## Flattened to ensure no nested lists
    as.data.frame(purrr::list_flatten(out)[[1]])
  }
}

#' @title Create a select input control with icon(s)
#'
#' @description Extend form controls by adding text or icons before,
#'  after, or on both sides of a classic `selectInput`.
#'
#' @inheritParams shiny::selectInput
#'
#' @return A numeric input control that can be added to a UI definition.
#' @export
#'
#' @importFrom shiny restoreInput
#' @importFrom htmltools tags validateCssUnit css
#'
selectInputIcon <- function(inputId,
                            label,
                            choices,
                            selected = NULL,
                            multiple = FALSE,
                            selectize = TRUE,
                            size = NULL,
                            width = NULL,
                            icon = NULL) {
  selected <- shiny::restoreInput(id = inputId, default = selected)
  shiny::tags$div(
    class = "form-group shiny-input-container",
    shinyWidgets:::label_input(inputId, label),
    style = htmltools:::css(width = htmltools:::validateCssUnit(width)),
    shiny::tags$div(
      class = "input-group",
      class = shinyWidgets:::validate_size(size),
      shinyWidgets:::markup_input_group(icon, "left", theme_func = shiny::getCurrentTheme),
      shiny::tags$select(
        id = inputId,
        class = "form-control select-input-icon",
        shiny:::selectOptions(choices, selected, inputId, selectize)
      ),
      shinyWidgets:::markup_input_group(icon, "right", theme_func = shiny::getCurrentTheme)
    ),
    shinyWidgets:::html_dependency_input_icons()
  )
}


#' Test app for the import_file module
#'
#' @rdname import-file_module
#'
#' @examples
#' \dontrun{
#' import_file_demo_app()
#' }
import_file_demo_app <- function() {
  ui <- shiny::fluidPage(
    # theme = bslib::bs_theme(version = 5L),
    # theme = bslib::bs_theme(version = 5L, preset = "bootstrap"),
    shiny::tags$h3("Import data from a file"),
    shiny::fluidRow(
      shiny::column(
        width = 4,
        import_file_ui(
          id = "myid",
          file_extensions = c(
            ".csv",
            ".tsv",
            ".txt",
            ".xls",
            ".xlsx",
            ".rds",
            ".sas7bdat",
            ".ods",
            ".dta"
          ),
          layout_params = "dropdown" # "inline" # or "dropdown"
        )
      ),
      shiny::column(
        width = 8,
        shiny::tags$b("Import status:"),
        shiny::verbatimTextOutput(outputId = "status"),
        shiny::tags$b("Name:"),
        shiny::verbatimTextOutput(outputId = "name"),
        shiny::tags$b("Code:"),
        shiny::verbatimTextOutput(outputId = "code"),
        shiny::tags$b("Data:"),
        shiny::verbatimTextOutput(outputId = "data")
      )
    )
  )
  server <- function(input, output, session) {
    imported <- import_file_server(
      id = "myid",
      show_data_in = "popup",
      trigger_return = "change",
      return_class = "data.frame"
    )

    output$status <- shiny::renderPrint({
      imported$status()
    })
    output$name <- shiny::renderPrint({
      imported$name()
    })
    output$code <- shiny::renderPrint({
      imported$code()
    })
    output$data <- shiny::renderPrint({
      imported$data()
    })
  }
  shiny::shinyApp(ui, server)
}


#' Limit the allowed data set size by number of cells
#'
#' @description
#' This function may act to guard a hosted app against very large data sets in
#' addition to the file size limitations.
#' The function will limit the data set by dropping rows.
#' If limit is set to 0 or NULL, the original data set is returned.
#'
#'
#' @param data data.frame
#' @param limit cell number limit. Default is NULL.
#'
#' @returns data.frame
#' @export
#'
#' @examples
#' prod(dim(mtcars))
#' limit_data_size(mtcars,2)
#' limit_data_size(mtcars,100)
limit_data_size <- function(data, limit = NULL) {
  ## Add security to reduce large datasets to n observations below limit.
  ## Ideally this should only go for the hosted version

  if (is.null(limit) || limit == 0) {
    return(data)
  }

  data_dim <- dim(data)

  ## If the limit is below nrow, the first observations from the first row
  ## is included for a very pessimistic selection.
  ## A more optimistic selection would just use ceiling instead of floor.
  if (limit < data_dim[2]) {
    head(data, 1)[seq_len(limit)]
  } else if (prod(data_dim) > limit) {
    head(data, floor(limit / data_dim[2]))
  } else {
    data
  }
}


#' @importFrom htmltools tagList tags
#' @importFrom shiny icon getDefaultReactiveDomain
make_success_alert <- function(data,
                               trigger_return,
                               btn_show_data,
                               extra = NULL,
                               session = shiny::getDefaultReactiveDomain()) {
  if (identical(trigger_return, "button")) {
    success_message <- tagList(tags$b(
      phosphoricons::ph("check", weight = "bold"),
      i18n$t("Data ready to be imported!")
    ),
    sprintf(
      i18n$t("The data set has %s obs. in %s variables."),
      nrow(data),
      ncol(data)
    ),
    extra)
  } else {
    success_message <- tagList(tags$b(
      phosphoricons::ph("check", weight = "bold"),
      i18n$t("Data successfully imported!")
    ),
    sprintf(
      i18n$t("The data set has %s obs. in %s variables."),
      nrow(data),
      ncol(data)
    ),
    extra)
  }
  if (isTRUE(btn_show_data)) {
    success_message <- tagList(success_message,
                               tags$br(),
                               actionLink(
                                 inputId = session$ns("see_data"),
                                 label = tagList(phosphoricons::ph("table"), i18n$t("Click to see data"))
                               ))
  }
  return(success_message)
}


########
#### Current file: /Users/au301842/FreesearchR/R//landing_page_ui.R 
########

#' Tag list of elements for the FreesearchR landing page
#'
#' @param i18n i18n function loaded in the UI
#'
#' @returns tag list
#'
landing_page_ui <- function(i18n) {
  tagList(
    # Header section
    div(
      class = "container-fluid py-4",
      # style = "background: linear-gradient(135deg, #1E4A8F 0%, #8A4FFF 100%); color: white;",
      div(
        class = "row align-items-center",
        div(
          class = "col-md-8",
          h1(i18n$t("Welcome to FreesearchR"), style = "font-weight: 700; margin-bottom: 10px;"),
          h4(i18n$t("A free data analysis tool for clinicians, students, and learners"),
             style = "font-weight: 300; opacity: 0.95;"),
          p(
            class = "lead",
            i18n$t("Start with FreesearchR for basic data evaluation and analysis."),
            i18n$t("The app contains a selelct number of features and will guide you through key analyses."),
            i18n$t("When you need more advanced tools, you'll be prepared to use R directly."),
            shiny::actionLink(inputId = "act_data",label = i18n$t("Start by loading data.")),
            style = "font-size: 1.2rem; color: #555;"
          )
        ),
        div(
          class = "col-md-4 text-end",
          img(src = "FreesearchR-logo.png", style = "max-width: 200px; height: auto;")
        )
      )
    ),

    # # Main content
    div(
      class = "container my-5",

      # Core Features Section
      h2(i18n$t("Core Features"), class = "text-center mb-4",
         style = "color: #1E4A8F; font-weight: 600;"),

      div(
        class = "row g-4 mb-5",

        # Import Data
        div(
          class = "col-md-4",
          div(
            class = "card h-100 shadow-sm hover-card",
            style = "border: none; transition: transform 0.2s;",
            div(
              class = "card-body text-center p-4",
              div(
                style = "font-size: 3rem; color: #1E4A8F; margin-bottom: 15px;",
                phosphoricons::ph("folder-simple-plus", weight = "bold")
                # fa("file-import")
              ),
              h4(i18n$t("Import Data"), class = "card-title", style = "color: #2D2D42; font-weight: 600;"),
              p(
                class = "card-text",
                i18n$t("Load data from spreadsheets, REDCap servers, or try with sample data. Multiple sources supported for maximum flexibility.")
              )
            )
          )
        ),

        # Data Management
        div(
          class = "col-md-4",
          div(
            class = "card h-100 shadow-sm hover-card",
            style = "border: none;",
            div(
              class = "card-body text-center p-4",
              div(
                style = "font-size: 3rem; color: #1E4A8F; margin-bottom: 15px;",
                phosphoricons::ph("note-pencil", weight = "bold")
                # fa("pen-to-square")
              ),
              h4(i18n$t("Data Management"), class = "card-title", style = "color: #2D2D42; font-weight: 600;"),
              p(
                class = "card-text",
                i18n$t("Filter, modify, and create new variables. Prepare your data efficiently for analysis.")
              )
            )
          )
        ),

        # Descriptive Statistics
        div(
          class = "col-md-4",
          div(
            class = "card h-100 shadow-sm hover-card",
            style = "border: none;",
            div(
              class = "card-body text-center p-4",
              div(
                style = "font-size: 3rem; color: #1E4A8F; margin-bottom: 15px;",
                phosphoricons::ph("magnifying-glass", weight = "bold")
                # fa("magnifying-glass-chart")
              ),
              h4(i18n$t("Descriptive Statistics"), class = "card-title", style = "color: #2D2D42; font-weight: 600;"),
              p(
                class = "card-text",
                i18n$t("Evaluate data with descriptive analyses, inspect correlations, and review missing observations effectively.")
              )
            )
          )
        )
      ),

      # Advanced Features Section
      h3(i18n$t("Additional Capabilities"), class = "text-center mb-4 mt-5",
         style = "color: #2D2D42; font-weight: 500; font-size: 1.5rem;"),

      div(
        class = "row g-3 mb-5",
        div(
          class = "col-md-6",
          div(
            class = "card shadow-sm",
            style = "border-left: 4px solid #8A4FFF;",
            div(
              class = "card-body",
              h5(phosphoricons::ph("chart-line", weight = "bold"), " ", i18n$t("Data Visualization"), class = "card-title", style = "color: #2D2D42;"),
              p(class = "card-text small", i18n$t("Create simple, clean plots for quick insights and overview"))
            )
          )
        ),
        div(
          class = "col-md-6",
          div(
            class = "card shadow-sm",
            style = "border-left: 4px solid #8A4FFF;",
            div(
              class = "card-body",
              h5(phosphoricons::ph("calculator", weight = "bold"), " ", i18n$t("Regression Models"), class = "card-title", style = "color: #2D2D42;"),
              p(class = "card-text small", i18n$t("Build simple regression models for advanced analysis"))
            )
          )
        )
      ),

      # Export & Learning Section
      div(
        class = "row mb-5",
        div(
          class = "col-12",
          div(
            class = "card shadow",
            style = "background: linear-gradient(135deg, #f5f7fa 0%, #c3cfe2 100%); border: none;",
            div(
              class = "card-body p-4",
              h4(phosphoricons::ph("book-bookmark", weight = "bold"), " ", i18n$t("Export & Learn"), class = "text-center mb-3", style = "color: #1E4A8F;"),
              div(
                class = "row text-center",
                div(
                  class = "col-md-4",
                  p(strong(i18n$t("Download Results")), br(), i18n$t("Export results directly to your text editor"))
                ),
                div(
                  class = "col-md-4",
                  p(strong(i18n$t("Get Modified Data")), br(), i18n$t("Save your processed datasets for later"))
                ),
                div(
                  class = "col-md-4",
                  p(strong(i18n$t("Reproducible Code")), br(), i18n$t("Learn and reproduce results in R"))
                )
              )
            )
          )
        )
      )#,

      # Footer links
    #   div(
    #     class = "row mt-5 pt-4 border-top",
    #     div(
    #       class = "col-md-4 text-center mb-3",
    #       a(
    #         href = "https://agdamsbo.github.io/FreesearchR/",
    #         target = "_blank",
    #         class = "btn btn-outline-primary",
    #         fa("book"), " ", i18n$t("Full Documentation")
    #       )
    #     ),
    #     div(
    #       class = "col-md-4 text-center mb-3",
    #       a(
    #         href = "https://redcap.au.dk/surveys/?s=JPCLPTXYDKFA8DA8",
    #         target = "_blank",
    #         class = "btn btn-outline-success",
    #         fa("comments"), " ", i18n$t("Share Feedback")
    #       )
    #     ),
    #     div(
    #       class = "col-md-4 text-center mb-3",
    #       a(
    #         href = "mailto:info@freesearchr.org",
    #         class = "btn btn-outline-info",
    #         fa("envelope"), " ", i18n$t("Contact Us")
    #       )
    #     )
    #   ),
    #
    #   # Translation notice
    #   div(
    #     class = "row mt-4",
    #     div(
    #       class = "col-12 text-center",
    #       p(
    #         class = "text-muted small",
    #         em(i18n$t("FreesearchR is available in multiple languages. To help with translations, please contact us at info@freesearchr.org"))
    #       )
    #     )
    #   )
    ),

    # Custom CSS for hover effects
    tags$style(HTML("
      .hover-card:hover {
        transform: translateY(-5px);
        box-shadow: 0 .5rem 1rem rgba(0,0,0,.15)!important;
      }
    "))
  )
}

# Example usage in a Shiny app with nav_panel:
#
# ui <- page_navbar(
#   title = "FreesearchR",
#   theme = bs_theme(
#     version = 5,
#     bootswatch = "flatly",
#     primary = "#2C3E50",
#     base_font = font_google("Roboto")
#   ),
#   nav_panel(
#     title = i18n$t("Home"),
#     landing_page_ui(i18n)
#   ),
#   nav_panel(
#     title = i18n$t("Import Data"),
#     # Import data UI
#   ),
#   # ... other nav_panels
# )


########
#### Current file: /Users/au301842/FreesearchR/R//launch_FreesearchR.R 
########

#' Easily launch the FreesearchR app
#'
#' @description
#' All data.frames in the global environment will be accessible through the app.
#'
#' @param include_globalenv flag to include global env (local data) as option
#' when loading data
#' @param missingness_cutoff set default missing cutoff percentage. Default is 30.
#' @param data_limit_default default data set observations limit
#' @param data_limit_upper data set observations upper limit
#' @param data_limit_lower data set observations lower limit
#' @param check_app_version always attempt to check app version against latest
#' release on GitHub. Default is FALSE
#' @param ... passed on to `shiny::runApp()`
#'
#' @returns shiny app
#' @export
#'
#' @examples
#' \dontrun{
#' data(mtcars)
#' launch_FreesearchR(launch.browser = TRUE, check_app_version=TRUE)
#' }
launch_FreesearchR <- function(
  include_globalenv = TRUE,
  missingness_cutoff = 30,
  data_limit_default = 1000,
  data_limit_upper = 100000,
  data_limit_lower = 1,
  check_app_version = TRUE,
  ...
) {
  if (missingness_cutoff < 0 | missingness_cutoff > 100) {
    message(
      "missingness_cutoff should be between 0-100. Default of 30 was set."
    )
    missingness_cutoff <- 30
  }

  Sys.setenv(
    INCLUDE_GLOBALENV = include_globalenv,
    MISSINGNESS_CUTOFF = missingness_cutoff,
    DATA_LIMIT_DEFAULT = data_limit_default,
    DATA_LIMIT_UPPER = data_limit_upper,
    DATA_LIMIT_LOWER = data_limit_lower,
    CHECK_APP_VERSION = check_app_version
  )

  appDir <- system.file("apps", "FreesearchR", package = "FreesearchR")
  if (appDir == "") {
    stop(
      "Could not find the app directory. Try re-installing `FreesearchR`.",
      call. = FALSE
    )
  }

  a <- shiny::runApp(appDir = paste0(appDir, "/app.R"), ...)
  return(invisible(a))
}


## Helper to set env variables
get_config <- function(var_name, default = NULL) {
  val <- Sys.getenv(var_name, unset = NA_character_)

  # Only use env var if it is explicitly set and non-empty
  if (!is.na(val) && nzchar(trimws(val))) {
    if (is.logical(default)) {
      return(to_logical(val))
    }
    if (is.numeric(default)) {
      return(as.numeric(val))
    }
    return(val)
  }

  if (!is.null(default)) {
    return(default)
  }

  stop(paste("Required config variable not set:", var_name))
}

to_logical <- function(x) {
  result <- switch(
    tolower(trimws(as.character(x))),
    "true" = ,
    "1" = ,
    "yes" = TRUE,
    "false" = ,
    "0" = ,
    "no" = FALSE,
    NA
  )
  if (is.na(result)) {
    stop(paste("Cannot coerce to logical:", x))
  }
  result
}


## File loader - based on the module, uses hard coded default values
load_file <- function(path) {
  read_fns <- list(
    ods = "import_ods",
    dta = "import_dta",
    csv = "import_delim",
    tsv = "import_delim",
    txt = "import_delim",
    xls = "import_xls",
    xlsx = "import_xls",
    rds = "import_rds"
  )

  ext <- tolower(tools::file_ext(path))

  if (!ext %in% names(read_fns)) {
    message(
      "Unsupported file type, skipping: ",
      basename(path),
      " (.",
      ext,
      ")"
    )
    return(NULL)
  }

  read_fn <- read_fns[[ext]]

  parameters <- list(
    file = path,
    sheet = 1,
    skip = 0,
    dec = ".",
    encoding = "unknown"
  )

  # Trim parameters to only those accepted by the target function
  parameters <- parameters[which(
    names(parameters) %in% rlang::fn_fmls_names(get(read_fn))
  )]

  result <- tryCatch(
    rlang::exec(read_fn, !!!parameters),
    error = function(e) {
      # Fall back to rio::import
      message(
        "Primary loader failed for ",
        basename(path),
        ", trying rio::import"
      )
      tryCatch(
        rio::import(path),
        error = function(e2) {
          message("Failed to load ", basename(path), ": ", e2$message)
          NULL
        }
      )
    }
  )

  if (!is.null(result) && NROW(result) < 1) {
    message("File loaded but contains no rows, skipping: ", basename(path))
    return(NULL)
  }

  result
}


load_folder <- function(folder = "/app/data", envir = .GlobalEnv) {
  if (is.null(folder) || !dir.exists(folder)) {
    message("No data folder found, skipping load")
    return(invisible(NULL))
  }

  files <- list.files(folder, full.names = TRUE)
  if (length(files) == 0) {
    message("Data folder is empty, skipping load")
    return(invisible(NULL))
  }

  loaded <- vapply(
    files,
    function(file) {
      result <- load_file(file)
      if (is.null(result)) {
        return(FALSE)
      }
      name <- tools::file_path_sans_ext(basename(file))
      assign(name, default_parsing(result), envir = envir)
      TRUE
    },
    logical(1)
  )

  message(sprintf(
    "Loaded %d/%d files from %s",
    sum(loaded),
    length(files),
    folder
  ))
  invisible(loaded)
}


########
#### Current file: /Users/au301842/FreesearchR/R//missings-module.R 
########

#' Data correlations evaluation module
#'
#' @param id Module id
#' @param ... additional UI elements to show before the table overview
#'
#' @name data-missings
#' @returns Shiny ui module
#' @export
data_missings_ui <- function(id, ...) {
  ns <- shiny::NS(id)

  list(bslib::layout_sidebar(
    uiOutput(outputId = ns("feedback")),
    sidebar = bslib::sidebar(
      bslib::accordion(
        id = ns("acc_mis"),
        open = "acc_chars",
        multiple = FALSE,
        bslib::accordion_panel(
          value = "acc_pan_mis",
          title = "Settings",
          icon = phosphoricons::ph("gear"),
          # icon = bsicons::bs_icon("gear"),
          shiny::conditionalPanel(
            condition = "output.missings == true",
            shiny::uiOutput(ns("missings_method")),
            shiny::uiOutput(ns("missings_var")),
            ns = ns
          ),
          shiny::helpText(
            i18n$t(
              "Evaluate missingness by either comparing missing values across variables (optionally grouped by af categorical or dichotomous variable) or compare variables grouped by the missing status (missing or not) of an outcome variable. If there is a significant difference i the missingness, this may cause a bias in you data and should be considered carefully interpreting the data and analyses as data may not be missing at random."
            )
          ),
          shiny::br(),
          shiny::actionButton(
            inputId = ns("act_miss"),
            label = i18n$t("Evaluate"),
            width = "100%",
            icon = phosphoricons::ph("calculator",weight = "bold"),
            # icon = shiny::icon("calculator"),
            disabled = TRUE
          )
        ),
        do.call(bslib::accordion_panel, c(
          list(
            title = "Download",
            icon = phosphoricons::ph("download-simple")
            # icon = bsicons::bs_icon("file-earmark-arrow-down")
          ),
          table_download_ui(id = ns("tbl_dwn"), title = NULL)
        ))
      )
    ),
    ...,
    gt::gt_output(outputId = ns("missings_table"))
  ))
}

## This should really just be rebuild to only contain a function

#'
#' @param data data
#' @param output.format output format
#'
#' @name data-missings
#' @returns shiny server module
#' @export
data_missings_server <- function(id, data, max_level = 20, ...) {
  shiny::moduleServer(
    id = id,
    module = function(input, output, session) {
      ns <- session$ns

      datar <- if (is.reactive(data))
        data
      else
        reactive(data)

      rv <- shiny::reactiveValues(data = NULL,
                                  table = NULL,
                                  feedback = NULL)

      ## Case with no missings

      info_alert <- shinyWidgets::alert(
        status = "info",
        phosphoricons::ph("question"),
        i18n$t("You have provided a complete dataset with no missing values.")
      )

      output$missings <- shiny::reactive({
        # shiny::req(data())
        any(is.na(datar()))
      })
      shiny::outputOptions(output, "missings", suspendWhenHidden = FALSE)

      shiny::observeEvent(list(datar(), input$missings_method, input$missings_var),
                   {
                     # shiny::req(data())

                     if (!any(is.na(datar()))) {
                       rv$feedback <- info_alert
                       shiny::updateActionButton(inputId = "act_miss", disabled = TRUE)
                       rv$table <- NULL
                       output$missings_table <- gt::render_gt({ NULL })
                     } else {
                       rv$feedback <- NULL
                       shiny::updateActionButton(inputId = "act_miss", disabled = FALSE)
                     }
                   },ignoreInit = TRUE)


      output$feedback <- renderUI(rv$feedback)

      ## Notes
      ##
      ## Code export is still missing
      ## Direct table export would be nice

      shiny::observe(output$missings_method <- shiny::renderUI({
        shiny::req(datar())
        vectorSelectInput(
          inputId = ns("missings_method"),
          label = i18n$t("Analysis method for missingness overview"),
          choices = setNames(c("predictors", "outcome"), c(
            i18n$t("Overview of missings across variables"),
            i18n$t(
              "Overview of difference in variables by missing status in outcome"
            )
          ))
        )
      }))

      shiny::observe({
        output$missings_var <- shiny::renderUI({
          shiny::req(datar())
          shiny::req(input$missings_method)

          if (input$missings_method == "predictors") {
            label <- i18n$t("Select a variable for grouped overview")
            df <- data_type_filter(datar(), type = c("categorical", "dichotomous"))
            col_subset <- c("none", names(df))
          } else {
            label <- i18n$t("Select outcome variable for overview")
            df <- datar()[apply(datar(), 2, anyNA)]
            col_subset <- names(df)
          }
          columnSelectInput(
            inputId = ns("missings_var"),
            label = label,
            data = df,
            col_subset = col_subset,
            none_label = i18n$t("No variable")
          )
        })
      })


      shiny::observeEvent(list(input$act_miss), {
        shiny::req(datar())
        shiny::req(input$missings_var)

        df_tbl <- datar()
        by_var <- input$missings_var

        parameters <- list(
          by_var = by_var,
          max_level = max_level,
          type = input$missings_method
        )

        tryCatch({
          shiny::withProgress(message = i18n$t("Calculating. Hold tight for a moment.."), {
            out <- do.call(compare_missings, modifyList(parameters, list(data = df_tbl)))
          })
        }, error = function(err) {
          showNotification(paste0("Error: ", err), type = "error")
        })

        if (is.null(input$missings_var) ||
            input$missings_var == "" ||
            !input$missings_var %in% names(datar()) ||
            input$missings_var == "none") {
          # if (is.null(variabler()) || variabler() == "" || !variabler() %in% names(data()) || variabler() == "none") {
          # tbl <- rv$data()
          if (anyNA(datar())) {
            if (input$missings_method == "predictors") {
              title <- i18n$t("Overview of missing observations")
            } else {
              title <- i18n$t("No outcome measure chosen")
            }
          } else {
            title <- i18n$t("No missing observations")
          }
        } else {
          ## Due to reactivity, the table updates too quickly. this mitigates that issue..
          if (input$missings_method == "predictors") {
            title <- glue::glue(
              i18n$t(
                "Missing observations across variables grouped by **'{input$missings_var}'**"
              )
            )
          } else {
            title <- glue::glue(
              i18n$t(
                "Differences by missing vs non-missing observations in **'{input$missings_var}'**"
              )
            )
          }
        }

        attr(out, "tbl_title") <- title

        rv$data <- shiny::reactive(out)
      })

      shiny::observeEvent(list(
        # input$act_miss
        rv$data
      ), {
        output$missings_table <- gt::render_gt({
          shiny::req(rv$data)
          # shiny::req(input$missings_var)

          if ("p.value" %in% names(rv$data()[["table_body"]])) {
            tbl <- rv$data() |>
              gtsummary::bold_p()
          } else {
            tbl <- rv$data()
          }


          out <- tbl |>
            gtsummary::as_gt() |>
            gt::tab_header(title = gt::md(attr(tbl, "tbl_title")))

          attr(out, "strat_var") <- input$missings_var

          rv$table <- out

          out
        })
      })


      table_download_server(
        id = "tbl_dwn",
        data = shiny::reactive(rv$table),
        file_name = "missings_table"
      )

      return(shiny::reactive(rv$table))
    }
  )
}


missing_demo_app <- function() {
  ui <- do.call(bslib::page, c(
    list(
      title = i18n$t("Missings"),
      icon = bsicons::bs_icon("x-circle")
    ),
    data_missings_ui(id = "data"),
    gt::gt_output("table_p")
  ))
  server <- function(input, output, session) {
    data_demo <- mtcars
    data_demo[sample(1:32, 10), "cyl"] <- NA
    data_demo[sample(1:32, 8), "vs"] <- NA

    rv <- shiny::reactiveValues(table = NULL)

    rv$table <- data_missings_server(id = "data", data = data_demo)

    output$table_p <- gt::render_gt({
      rv$table
    })

    # visual_summary_server(id = "visual", data = data_demo)

    # observeEvent(input$modal_missings, {
    #   tryCatch(
    #     {
    #       modal_visual_summary(id = "visual")
    #     },
    #     error = function(err) {
    #       showNotification(paste0("We encountered the following error browsing your data: ", err), type = "err")
    #     }
    #   )
    # })
  }
  shiny::shinyApp(ui, server)
}

# missing_demo_app()

#' Pairwise comparison of missings across covariables
#'
#' @param data data frame
#' @param by_var variable to stratify by missingness
#'
#' @returns gtsummary list object
#' @export
#'
compare_missings <- function(data,
                             by_var,
                             max_level = 20,
                             type = c("predictors", "outcome")) {
  type <- match.arg(type)

  if (!is.null(by_var) && by_var != "" && by_var %in% names(data)) {
    data <- data |>
      lapply(\(.x) {
        if (is.factor(.x)) {
          cut_var(.x, breaks = 20, type = "top")
        } else {
          .x
        }
      }) |>
      dplyr::bind_cols()

    if (type == "predictors") {
      data <- missings_logic_across(data, exclude = by_var)
    } else {
      data[[by_var]] <- ifelse(is.na(data[[by_var]]), "Missing", "Non-missing")
    }

    out <- gtsummary::tbl_summary(data, by = by_var) |>
      gtsummary::add_p()
  } else {
    if (type == "predictors") {
      data <- missings_logic_across(data)
    }

    out <- gtsummary::tbl_summary(data)
  }

  out
}

#' Converting all variables to logicals by missing status
#'
#' @param data data
#' @param exclude character vector of variable names to be excluded
#'
#' @returns data frame
#' @export
#'
#' @examples
#' mtcars |> missings_logic_across("cyl")
#' ## gtsummary::trial |>
#' ##   missings_logic_across() |>
#' ##   gtsummary::tbl_summary()
missings_logic_across <- function(data, exclude = NULL) {
  # This function includes a way to preserve variable labels
  with_labels(data,{
  names(data) |>
    lapply(\(.x) {
      if (!.x %in% exclude) {
        is.na(data[[.x]])
      } else {
        data[[.x]]
      }
    }) |>
    dplyr::bind_cols(.name_repair = "unique_quiet") |>
    setNames(names(data))
  })
}


########
#### Current file: /Users/au301842/FreesearchR/R//plot_bar.R 
########

#' Title
#'
#' @name data-plots
#'
#' @param style barplot style passed to geom_bar position argument.
#' One of c("stack", "dodge", "fill")
#'
#' @returns ggplot list object
#' @export
#'
#' @examples
#' mtcars |>
#'   dplyr::mutate(cyl = factor(cyl), am = factor(am)) |>
#'   plot_bar(pri = "cyl", sec = "am", style = "fill")
#'
#' mtcars |>
#'   dplyr::mutate(dplyr::across(tidyselect::all_of(c("cyl","am","gear")),factor)) |>
#'   plot_bar(pri = "cyl", sec = "gear", ter = "am", style = "stack",color.palette="turbo")
plot_bar <- function(
  data,
  pri,
  sec = NULL,
  ter = NULL,
  style = c("stack", "dodge", "fill"),
  color.palette = "viridis",
  max_level = 30,
  grouped_text = "Grouped by",
  ...
) {
  style <- match.arg(style)

  if (!is.null(ter)) {
    ds <- split(data, data[ter])
  } else {
    ds <- list(data)
  }

  out <- lapply(ds, \(.ds) {
    plot_bar_single(
      data = .ds,
      pri = pri,
      sec = sec,
      style = style,
      max_level = max_level,
      color.palette = color.palette,
      ...
    )
  })

  wrap_plot_list(
    out,
    title = paste(grouped_text, get_label(data, ter)),
    y.axis.percentage = TRUE
  )
}


#' Single vertical barplot
#'
#' @param style barplot style passed to geom_bar position argument.
#' One of c("stack", "dodge", "fill")
#'
#' @name data-plots
#'
#' @returns ggplot object
#' @export
#'
#' @examples
#' mtcars |>
#'   dplyr::mutate(cyl = factor(cyl), am = factor(am)) |>
#'   plot_bar_single(pri = "cyl", sec = "am", style = "fill")
#'
#' mtcars |>
#'   dplyr::mutate(cyl = factor(cyl), am = factor(am)) |>
#'   plot_bar_single(pri = "cyl", style = "stack",color.palette="turbo")
#'
#' mtcars |>
#'   dplyr::mutate(cyl = factor(cyl), am = factor(am)) |>
#'   plot_bar_single(pri = "cyl", style = "dodge",color.palette="turbo")
plot_bar_single <- function(
  data,
  pri,
  sec = NULL,
  style = c("stack", "dodge", "fill"),
  max_level = 30,
  color.palette = "viridis"
) {
  style <- match.arg(style)

  if (identical(style, "stack")) {
    legend_position <- "none"
  } else {
    legend_position <- "right"
  }

  if (identical(sec, "none")) {
    sec <- NULL
  }

  p_data <- as.data.frame(table(data[c(pri, sec)])) |>
    dplyr::mutate(
      dplyr::across(tidyselect::any_of(c(pri, sec)), forcats::as_factor),
      p = Freq / NROW(data)
    )

  if (nrow(p_data) > max_level) {
    p_data <- sort_by(p_data, p_data[["Freq"]], decreasing = TRUE) |>
      head(max_level)
  }

  ## Shortens long level names
  p_data[[pri]] <- forcats::as_factor(unique_short(
    as.character(p_data[[pri]]),
    max = 20
  ))

  if (!is.null(sec)) {
    fill <- sec
  } else {
    fill <- pri
  }

  p <- ggplot2::ggplot(
    p_data,
    ggplot2::aes(x = .data[[pri]], y = p, fill = .data[[fill]])
  ) +
    ggplot2::geom_bar(position = style, stat = "identity") +
    scale_fill_generate(palette = color.palette) +
    ggplot2::xlab(get_label(data, pri)) +
    ggplot2::guides(fill = ggplot2::guide_legend(title = get_label(data, fill)))

  ## To handle large number of levels and long level names

  if (
    nrow(p_data) > 10 |
      any(nchar(as.character(p_data[[pri]])) > 6)
  ) {
    p <- p +
      # ggplot2::guides(fill = "none") +
      ggplot2::theme(
        axis.text.x = ggplot2::element_text(
          angle = 90,
          vjust = 1,
          hjust = 1
        )
      ) +
      ggplot2::theme(axis.text.x = ggplot2::element_text(vjust = 0.5))

    if (is.null(sec)) {
      p <- p +
        ggplot2::guides(fill = "none")
    }
  }
  p +
    ggplot2::scale_y_continuous(labels = scales::percent) +
    ggplot2::ylab("Percentage") +
    ggplot2::theme_bw(base_size = 24) +
    ggplot2::theme(
      legend.position = legend_position,
      # panel.grid.major = element_blank(),
      # panel.grid.minor = element_blank(),
      # axis.text.y = element_blank(),
      # axis.title.y = element_blank(),
      # text = ggplot2::element_text(size = 20),
      # axis.text = ggplot2::element_blank(),
      # plot.title = element_blank(),
      panel.background = ggplot2::element_rect(fill = "white"),
      plot.background = ggplot2::element_rect(fill = "white"),
      panel.border = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(colour = "black"),
      axis.ticks = ggplot2::element_line(colour = "black")
    )
}


########
#### Current file: /Users/au301842/FreesearchR/R//plot_box.R 
########

#' Beautiful box plot(s)
#'
#' @param data data frame
#' @param pri primary variable
#' @param sec secondary variable
#' @param ter tertiary variable
#' @param color.palette color palette. Character vector. Dafault is "viridis".
#' @param grouped_text Text to print in grouped plot. Default is "Grouped by".
#' @param ... passed on to single plotting function
#'
#' @returns ggplot2 object
#' @export
#'
#' @name data-plots
#'
#' @examples
#' mtcars |> plot_box(pri = "mpg", sec = "gear")
#' mtcars |> plot_box(pri = "mpg", sec="cyl")
#' mtcars |>
#'   default_parsing() |>
#'   plot_box(pri = "mpg", sec = "cyl", ter = "gear")
#' mtcars |>
#'   default_parsing() |>
#'   plot_box(pri = "mpg", sec = "cyl", ter = "gear",axis.font.family="mono")
plot_box <- function(
  data,
  pri,
  sec,
  ter = NULL,
  color.palette = "viridis",
  grouped_text = "Grouped by",
  ...
) {
  if (!is.null(ter)) {
    ds <- split(data, data[ter])
  } else {
    ds <- list(data)
  }

  out <- lapply(ds, \(.ds) {
    plot_box_single(
      data = .ds,
      pri = pri,
      sec = sec,
      color.palette = color.palette,
      ...
    )
  })

  wrap_plot_list(
    out,
    title = paste(grouped_text, get_label(data, ter))
  )
}


#' Create nice box-plots
#'
#' @name data-plots
#'
#' @returns ggplot object
#' @export
#'
#' @examples
#' mtcars |> plot_box_single("mpg")
#' mtcars |> plot_box_single("mpg","cyl",color.palette="Blues")
#' stRoke::trial |> plot_box_single("age","active",color.palette="Blues")
#' gtsummary::trial |> plot_box_single("age","trt")
plot_box_single <- function(
  data,
  pri,
  sec = NULL,
  seed = 2103,
  color.palette = "viridis"
) {
  set.seed(seed)

  if (is.null(sec)) {
    sec <- "All"
    data[[sec]] <- sec
  }

  discrete <- !data_type(data[[sec]]) %in% "continuous"

  data |>
    ggplot2::ggplot(ggplot2::aes(
      x = !!dplyr::sym(pri),
      y = !!dplyr::sym(sec),
      fill = !!dplyr::sym(sec),
      group = !!dplyr::sym(sec)
    )) +
    ggplot2::geom_boxplot(linewidth = 1.8, outliers = FALSE) +
    ## THis could be optional in future
    ggplot2::geom_jitter(
      color = "black",
      size = 2,
      alpha = 0.9,
      width = 0.1,
      height = .2
    ) +
    ggplot2::xlab(get_label(data, pri)) +
    ggplot2::ylab(get_label(data, sec)) +
    ggplot2::coord_flip() +
    scale_fill_generate(discrete = discrete, palette = color.palette) +
    # ggplot2::theme_void() +
    ggplot2::theme_bw(base_size = 24) +
    ggplot2::theme(
      legend.position = "none",
      # panel.grid.major = element_blank(),
      # panel.grid.minor = element_blank(),
      # axis.text.y = element_blank(),
      # axis.title.y = element_blank(),
      # text = ggplot2::element_text(size = 20),
      # axis.text = ggplot2::element_blank(),
      # plot.title = element_blank(),
      panel.background = ggplot2::element_rect(fill = "white"),
      plot.background = ggplot2::element_rect(fill = "white"),
      panel.border = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(colour = "black"),
      axis.ticks = ggplot2::element_line(colour = "black")
    )
}


########
#### Current file: /Users/au301842/FreesearchR/R//plot_euler.R 
########

#' Area proportional venn diagrams
#'
#' @description
#' This is slightly modified from https://gist.github.com/danlooo/d23d8bcf8856c7dd8e86266097404ded
#'
#' This functions uses eulerr::euler to plot area proportional venn diagramms
#' but plots it using ggplot2
#'
#' @param combinations set relationships as a named numeric vector, matrix, or
#' data.frame(See `eulerr::euler`)
#' @param show_quantities whether to show number of intersecting elements
#' @param show_labels whether to show set names
#' @param ... further arguments passed to eulerr::euler
#'
#' @include data_plots.R
ggeulerr <- function(
  combinations,
  show_quantities = TRUE,
  show_labels = TRUE,
  ...
) {
  ## Extracting labels
  labs <- sapply(names(combinations), \(.x) {
    get_label(combinations, .x)
  })

  data <-
    ## Set labels as variable names for nicer plotting
    setNames(as.data.frame(combinations), labs) |>
    eulerr::euler(...) |>
    plot(quantities = show_quantities) |>
    purrr::pluck("data")

  tibble::as_tibble(data$ellipses, rownames = "Variables") |>
    ggplot2::ggplot() +
    ggforce::geom_ellipse(
      mapping = ggplot2::aes(
        x0 = h,
        y0 = k,
        a = a,
        b = b,
        angle = 0,
        fill = Variables
      ),
      alpha = 0.5,
      linewidth = 1.5
    ) +
    ggplot2::geom_text(
      data = {
        data$centers |>
          dplyr::mutate(
            label = labels |>
              purrr::map2(
                quantities,
                ~ {
                  if (!is.na(.x) && !is.na(.y) && show_labels) {
                    paste0(.x, "\n", sprintf(.y, fmt = "%.4g"))
                    # glue::glue("{.x}\n{round(.y,0)}")
                  } else if (!is.na(.x) && show_labels) {
                    .x
                  } else if (!is.na(.y)) {
                    .y
                  } else {
                    ""
                  }
                }
              )
          )
      },
      mapping = ggplot2::aes(x = x, y = y, label = label),
      size = 8
    ) +
    ggplot2::theme(panel.grid = ggplot2::element_blank()) +
    ggplot2::coord_fixed() +
    ggplot2::scale_fill_hue()
}

#' Easily plot euler diagrams
#'
#' @param seed seed
#'
#' @name data-plots
#'
#' @returns patchwork object
#' @export
#'
#' @examples
#' data.frame(
#'   A = sample(c(TRUE, TRUE, FALSE), 50, TRUE),
#'   B = sample(c("A", "C"), 50, TRUE),
#'   C = sample(c(TRUE, FALSE, FALSE, FALSE), 50, TRUE),
#'   D = sample(c(TRUE, FALSE, FALSE, FALSE), 50, TRUE)
#' ) |> plot_euler("A", c("B", "C"), "D", seed = 4)
#' mtcars |> plot_euler("vs", "am", seed = 1)
#' mtcars |> plot_euler("vs", "am", "cyl", seed = 1)
#' stRoke::trial |>
#'   dplyr::mutate(
#'     mfi_cut = cut(mfi_6, c(0, 12, max(mfi_6, na.rm = TRUE))),
#'     mdi_cut = cut(mdi_6, c(0, 20, max(mdi_6, na.rm = TRUE)))
#'   ) |>
#'   purrr::map2(
#'     c(sapply(stRoke::trial, \(.x)REDCapCAST::get_attr(.x, attr = "label")), "Fatigue", "Depression"),
#'     \(.x, .y){
#'       REDCapCAST::set_attr(.x, .y, "label")
#'     }
#'   ) |>
#'   dplyr::bind_cols() |>
#'   plot_euler("mfi_cut", "mdi_cut")
#' stRoke::trial |>
#'   plot_euler(pri="male", sec=c("hypertension"))
plot_euler <- function(
  data,
  pri,
  sec,
  ter = NULL,
  seed = 2103,
  color.palette = "viridis",
  grouped_text = "Grouped by",
  ...
) {
  set.seed(seed = seed)
  if (!is.null(ter)) {
    ds <- split(data, data[ter])
  } else {
    ds <- list(data)
  }
  out <- lapply(ds, \(.x) {
    .x[c(pri, sec)] |>
      na.omit() |>
      plot_euler_single(color.palette = color.palette, ...)
  })

  wrap_plot_list(out, title = paste(grouped_text, get_label(data, ter)))
}

#' Easily plot single euler diagrams
#'
#' @returns ggplot2 object
#' @export
#'
#' @examples
#' data.frame(
#'   A = sample(c(TRUE, TRUE, FALSE), 50, TRUE),
#'   B = sample(c("A", "C"), 50, TRUE),
#'   C = sample(c(TRUE, FALSE, FALSE, FALSE), 50, TRUE),
#'   D = sample(c(TRUE, FALSE, FALSE, FALSE), 50, TRUE)
#' ) |> plot_euler_single()
#' mtcars[c("vs", "am")] |> plot_euler_single("magma")
plot_euler_single <- function(data, color.palette = "viridis", ...) {
  data |>
    ggeulerr(shape = "circle") +
    scale_fill_generate(palette = color.palette) +
    ggplot2::theme_void() +
    ggplot2::theme(
      legend.position = "none",
      # panel.grid.major = element_blank(),
      # panel.grid.minor = element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.title.y = ggplot2::element_blank(),
      text = ggplot2::element_text(size = 20),
      axis.text = ggplot2::element_blank(),
      # plot.title = element_blank(),
      # panel.background = ggplot2::element_rect(fill = "white"),
      plot.background = ggplot2::element_rect(fill = "white"),
      panel.border = ggplot2::element_blank()
    )
}


########
#### Current file: /Users/au301842/FreesearchR/R//plot_hbar.R 
########

#' Nice horizontal stacked bars (Grotta bars)
#'
#' @returns ggplot2 object
#' @export
#'
#' @name data-plots
#'
#' @examples
#' mtcars |> plot_hbars(pri = "carb", sec = "cyl")
#' mtcars |> plot_hbars(pri = "carb", sec = "cyl", ter="am")
#' mtcars |> plot_hbars(pri = "carb", sec = NULL,color.palette="Blues")
#' mtcars |> plot_hbars(pri = "carb", sec = NULL,color.palette="Magma")
#' mtcars |> plot_hbars(pri = "carb", sec = "am",color.palette="Viridis")
plot_hbars <- function(
  data,
  pri,
  sec,
  ter = NULL,
  color.palette = "viridis",
  grouped_name = "Grouped by",
  ...
) {
  vertical_stacked_bars(
    data = data,
    score = pri,
    group = sec,
    strata = ter,
    color.palette = color.palette,
    ...
  )
}


#' Vertical stacked bar plot wrapper
#'
#' @param data data.frame
#' @param score outcome variable
#' @param group grouping variable
#' @param strata stratifying variable
#' @param t.size text size
#'
#' @return ggplot2 object
#' @export
#'
vertical_stacked_bars <- function(
  data,
  score = "full_score",
  group = "pase_0_q",
  strata = NULL,
  t.size = 8,
  l.color = "black",
  l.size = .5,
  draw.lines = TRUE,
  label.str = "{n}\n{round(100 * p,0)}%",
  color.palette = "viridis",
  reverse = TRUE
) {
  if (is.null(group)) {
    df.table <- data[c(score, group, strata)] |>
      dplyr::mutate("All" = 1) |>
      table()
    group <- "All"
    draw.lines <- FALSE
  } else {
    df.table <- data[c(score, group, strata)] |>
      table()
  }

  p <- df.table |>
    rankinPlot::grottaBar(
      scoreName = score,
      groupName = group,
      textColor = c("black", "white"),
      strataName = strata,
      textCut = 6,
      textSize = 20,
      printNumbers = "none",
      lineSize = l.size,
      returnData = TRUE
    )

  colors <- generate_colors(n = nrow(df.table), palette = color.palette)
  ## Colors are reversed by default as that usually gives the best result
  if (isTRUE(reverse) | reverse == "TRUE") {
    colors <- rev(colors)
  }

  score_label <- data |> get_label(var = score)
  group_label <- data |> get_label(var = group)

  p |>
    (\(.x) {
      .x$plot +
        ggplot2::geom_text(
          data = .x$rectData[which(.x$rectData$n > 0), ],
          size = t.size,
          fontface = "plain",
          ggplot2::aes(
            x = group,
            y = p_prev + 0.49 * p,
            color = contrast_text(colors[as.numeric(score)], threshold = .3),
            # label = paste0(sprintf("%2.0f", 100 * p),"%"),
            # label = sprintf("%2.0f", 100 * p)
            label = glue::glue(label.str)
          )
        ) +
        ggplot2::labs(fill = score_label) +
        ggplot2::scale_fill_manual(values = colors) +
        ggplot2::theme(
          legend.position = "bottom",
          axis.title = ggplot2::element_text(),
        ) +
        ggplot2::xlab(group_label) +
        ggplot2::ylab(NULL)
    })()
}


########
#### Current file: /Users/au301842/FreesearchR/R//plot_likert.R 
########

#' Nice horizontal bar plot centred on the central category
#'
#' @returns ggplot2 object
#' @export
#'
#' @name data-plots
#'
#' @examples
#' mtcars |> plot_likert(pri = "carb", sec = "cyl")
#' mtcars |> plot_likert(pri = "carb", sec = "cyl", ter="am")
#' mtcars |> plot_likert(pri = "cyl",color.palette="Blues")
#' mtcars |> plot_likert(pri = "carb", sec = NULL,color.palette="Magma")
#' mtcars |> plot_likert(pri = "carb", sec = c("cyl","am"),color.palette="Viridis")
plot_likert <- function(
  data,
  pri,
  sec = NULL,
  ter = NULL,
  color.palette = "viridis",
  grouped_text = "Grouped by",
  ...
) {
  if (!is.null(ter)) {
    ds <- split(data, data[ter])
  } else {
    ds <- list(data)
  }
  out <- lapply(ds, \(.x) {
    plot_likert_single(
      data = .x,
      include = tidyselect::any_of(c(pri, sec)),
      color.palette = color.palette,
      ...
    )
  })

  wrap_plot_list(
    out,
    title = paste(grouped_text, get_label(data, ter))
  )
}


plot_likert_single <- function(
  data,
  include = dplyr::everything(),
  color.palette = "viridis",
  ...
) {
  data |>
    dplyr::as_tibble() |>
    ggstats::gglikert(include = include, ...) +
    scale_fill_generate(palette = color.palette) +
    ggplot2::theme(
      # legend.position = "none",
      # panel.grid.major = element_blank(),
      # panel.grid.minor = element_blank(),
      # axis.text.y = ggplot2::element_blank(),
      # axis.title.y = ggplot2::element_blank(),
      text = ggplot2::element_text(size = 12)
      # axis.text = ggplot2::element_blank(),
      # plot.title = element_blank(),
      # panel.background = ggplot2::element_rect(fill = "white"),
      # plot.background = ggplot2::element_rect(fill = "white"),
      # panel.border = ggplot2::element_blank()
    )
}


########
#### Current file: /Users/au301842/FreesearchR/R//plot_ridge.R 
########

#' Plot nice ridge plot
#'
#' @returns ggplot2 object
#' @export
#'
#' @name data-plots
#'
#' @examples
#' mtcars |>
#'   default_parsing() |>
#'   plot_ridge(x = "mpg", y = "cyl")
#' mtcars |> plot_ridge(x = "mpg", y = "cyl", z = "gear")
plot_ridge <- function(
  data,
  x,
  y,
  z = NULL,
  color.palette = "viridis",
  grouped_text = "Grouped by",
  ...
) {
  if (!is.null(z)) {
    ds <- split(data, data[z])
  } else {
    ds <- list(data)
  }

  out <- lapply(ds, \(.ds) {
    ggplot2::ggplot(
      .ds,
      ggplot2::aes(
        x = !!dplyr::sym(x),
        y = !!dplyr::sym(y),
        fill = !!dplyr::sym(y)
      )
    ) +
      ggridges::geom_density_ridges() +
      ggridges::theme_ridges() +
      scale_fill_generate(palette = color.palette) +
      ggplot2::theme(legend.position = "none") |> rempsyc:::theme_apa()
  })

  patchwork::wrap_plots(out) +
    patchwork::plot_annotation(
      title = paste(grouped_text, get_label(data, ter))
    )
}


########
#### Current file: /Users/au301842/FreesearchR/R//plot_sankey.R 
########

#' Readying data for sankey plot
#'
#' @name data-plots
#'
#' @returns data.frame
#' @export
#'
#' @examples
#' ds <- data.frame(g = sample(LETTERS[1:2], 100, TRUE), first = REDCapCAST::as_factor(sample(letters[1:4], 100, TRUE)), last = sample(c(letters[1:4], NA), 100, TRUE, prob = c(rep(.23, 4), .08)))
#' ds |> sankey_ready("first", "last")
#' ds |> sankey_ready("first", "last", numbers = "percentage")
#' data.frame(
#'   g = sample(LETTERS[1:2], 100, TRUE),
#'   first = REDCapCAST::as_factor(sample(letters[1:4], 100, TRUE)),
#'   last = sample(c(TRUE, FALSE, FALSE), 100, TRUE)
#' ) |>
#'   sankey_ready("first", "last")
sankey_ready <- function(data, pri, sec, numbers = "count", ...) {
  ## TODO: Ensure ordering x and y

  ## Ensure all are factors
  data <- data[c(pri, sec)] |>
    dplyr::mutate(dplyr::across(!dplyr::where(is.factor), forcats::as_factor))

  out <- dplyr::count(data, !!dplyr::sym(pri), !!dplyr::sym(sec), .drop = FALSE)

  out <- out |>
    dplyr::group_by(!!dplyr::sym(pri)) |>
    dplyr::mutate(gx.sum = sum(n)) |>
    dplyr::ungroup() |>
    dplyr::group_by(!!dplyr::sym(sec)) |>
    dplyr::mutate(gy.sum = sum(n)) |>
    dplyr::ungroup()

  if (numbers == "count") {
    out <- out |>
      dplyr::mutate(
        lx = factor(paste0(
          !!dplyr::sym(pri),
          "\n(n=",
          gx.sum,
          ")"
        )),
        ly = factor(paste0(
          !!dplyr::sym(sec),
          "\n(n=",
          gy.sum,
          ")"
        ))
      )
  } else if (numbers == "percentage") {
    out <- out |>
      dplyr::mutate(
        lx = factor(paste0(
          !!dplyr::sym(pri),
          "\n(",
          round((gx.sum / sum(n)) * 100, 1),
          "%)"
        )),
        ly = factor(paste0(
          !!dplyr::sym(sec),
          "\n(",
          round((gy.sum / sum(n)) * 100, 1),
          "%)"
        ))
      )
  }

  if (is.factor(data[[pri]])) {
    index <- match(levels(data[[pri]]), str_remove_last(levels(out$lx), "\n"))
    out$lx <- factor(out$lx, levels = levels(out$lx)[index])
  }

  if (is.factor(data[[sec]])) {
    index <- match(levels(data[[sec]]), str_remove_last(levels(out$ly), "\n"))
    out$ly <- factor(out$ly, levels = levels(out$ly)[index])
  }

  out
}

str_remove_last <- function(data, pattern = "\n") {
  strsplit(data, split = pattern) |>
    lapply(\(.x) paste(unlist(.x[[-length(.x)]]), collapse = pattern)) |>
    unlist()
}

#' Beautiful sankey plot with option to split by a tertiary group
#'
#' @returns ggplot2 object
#' @export
#'
#' @name data-plots
#'
#' @examples
#' ds <- data.frame(g = sample(LETTERS[1:2], 100, TRUE), first = REDCapCAST::as_factor(sample(letters[1:4], 100, TRUE)), last = REDCapCAST::as_factor(sample(letters[1:4], 100, TRUE)))
#' ds |> plot_sankey("first", "last")
#' ds |> plot_sankey("first", "last", color.group = "sec")
#' ds |> plot_sankey("first", "last", ter = "g", color.group = "sec")
#' mtcars |>
#'   default_parsing() |>
#'   plot_sankey("cyl", "gear", "am", color.group = "pri")
#' ## In this case, the last plot as the secondary variable in wrong order
#' ## Dont know why...
#' mtcars |>
#'   default_parsing() |>
#'   plot_sankey("cyl", "gear", "vs", color.group = "pri",color.palette="inferno")
plot_sankey <- function(
  data,
  pri,
  sec,
  ter = NULL,
  color.group = "pri",
  colors = NULL,
  color.palette = "viridis",
  default.color = "#2986cc",
  box.color = "#1E4B66",
  na.color = "grey80",
  missing.level = "Missing",
  grouped_text = "Grouped by",
  ...
) {
  if (!is.null(ter)) {
    ds <- split(data, data[ter])
  } else {
    ds <- list(data)
  }

  out <- lapply(ds, \(.ds) {
    plot_sankey_single(
      .ds,
      pri = pri,
      sec = sec,
      color.palette = color.palette,
      color.group = color.group,
      colors = colors,
      missing.level = missing.level
    )
  })

  patchwork::wrap_plots(out) +
    patchwork::plot_annotation(
      title = paste(grouped_text, get_label(data, ter))
    )
}


#' Beautiful sankey plot
#'
#' @param color.group set group to colour by. "x" or "y".
#' @param colors optinally specify colors. Give NA color, color for each level
#' in primary group and color for each level in secondary group.
#' @param ... passed to sankey_ready()
#'
#' @returns ggplot2 object
#' @export
#'
#' @examples
#' ds <- data.frame(g = sample(LETTERS[1:2], 100, TRUE), first = REDCapCAST::as_factor(sample(letters[1:4], 100, TRUE)), last = REDCapCAST::as_factor(sample(letters[1:4], 100, TRUE)))
#' ds |> plot_sankey_single("first", "last")
#' ds |> plot_sankey_single("first", "last", color.group = "sec")
#' data.frame(
#'   g = sample(LETTERS[1:2], 100, TRUE),
#'   first = REDCapCAST::as_factor(sample(letters[1:4], 100, TRUE)),
#'   last = sample(c(TRUE, FALSE, FALSE), 100, TRUE)
#' ) |>
#'   plot_sankey_single("first", "last", color.group = "pri")
#' mtcars |>
#'   default_parsing() |>
#'   plot_sankey_single("cyl", "vs", color.group = "pri")
#' stRoke::trial |>
#'   default_parsing() |>
#'   plot_sankey_single("diabetes", "hypertension")
#'
#'
#'  # stRoke::trial |> plot_sankey_single("mrs_1", "mrs_6", color.palette="magma")
#'  # stRoke::trial |> plot_sankey_single("active", "male")
#'  # stRoke::trial |> plot_sankey_single("diabetes", "active", color.group="sec")
#'  # stRoke::trial |> plot_sankey_single("active", "diabetes", color.group="sec", color.palette="topo")
plot_sankey_single <- function(
  data,
  pri,
  sec,
  color.group = c("pri", "sec"),
  color.palette = "viridis",
  colors = NULL,
  missing.level = "Missing",
  default.color = "#2986cc",
  box.color = "#1E4B66",
  na.color = "grey80",
  ...
) {
  color.group <- match.arg(color.group)

  data_orig <- data

  data[c(pri, sec)] <- with_labels(data, {
    data[c(pri, sec)] |>
      to_clean_levels() |>
      missing_to_text_levels(missing.text = missing.level)
  })

  ## Aggregate data
  data_aggr <- data |> sankey_ready(pri = pri, sec = sec, ...)

  default.color <- default.color
  box.color <- box.color
  na.color <- na.color

  if (is.null(colors)) {
    if (color.group == "sec") {
      main.colors <- color_levels_gen(data_orig[[sec]], palette = color.palette)

      secondary.colors <- rep(default.color, length(levels(data[[pri]])))
      label.colors <- Reduce(
        c,
        lapply(
          list(
            secondary.colors,
            rev(main.colors)
          ),
          contrast_text
        )
      )
    } else {
      main.colors <- color_levels_gen(data_orig[[pri]], palette = color.palette)

      secondary.colors <- rep(default.color, length(levels(data[[sec]])))
      label.colors <- Reduce(
        c,
        lapply(
          list(
            rev(main.colors),
            secondary.colors
          ),
          contrast_text
        )
      )
    }
    colors <- c(default.color, main.colors, secondary.colors)
    colors[is.na(colors)] <- na.color
  } else {
    label.colors <- contrast_text(colors)
  }

  group_labels <- c(get_label(data, pri), get_label(data, sec)) |>
    sapply(line_break) |>
    unname()

  p <- ggplot2::ggplot(data_aggr, ggplot2::aes(y = n, axis1 = lx, axis2 = ly))

  if (color.group == "sec") {
    p <- p +
      ggalluvial::geom_alluvium(
        ggplot2::aes(
          fill = !!dplyr::sym(sec) # ,
          ## Including will print strings when levels are empty
          # color = !!dplyr::sym(sec)
        ),
        width = 1 / 16,
        alpha = .8,
        knot.pos = 0.4,
        curve_type = "sigmoid"
      ) +
      ggalluvial::geom_stratum(
        ggplot2::aes(fill = !!dplyr::sym(sec)),
        size = 2,
        width = 1 / 3.4
      )
  } else {
    p <- p +
      ggalluvial::geom_alluvium(
        ggplot2::aes(
          fill = !!dplyr::sym(pri) # ,
          # color = !!dplyr::sym(pri)
        ),
        width = 1 / 16,
        alpha = .8,
        knot.pos = 0.4,
        curve_type = "sigmoid"
      ) +
      ggalluvial::geom_stratum(
        ggplot2::aes(fill = !!dplyr::sym(pri)),
        size = 2,
        width = 1 / 3.4
      )
  }

  ## Will fail to use stat="stratum" if library is not loaded.
  library(ggalluvial)
  p +
    ggplot2::geom_text(
      stat = "stratum",
      ggplot2::aes(label = after_stat(stratum)),
      colour = label.colors,
      size = 6,
      lineheight = 1
    ) +
    ggplot2::scale_x_continuous(breaks = 1:2, labels = group_labels) +
    ggplot2::scale_fill_manual(values = colors[-1], na.value = colors[1]) +
    # ggplot2::scale_color_manual(values = main.colors) +
    ggplot2::theme_void() +
    ggplot2::theme(
      legend.position = "none",
      # panel.grid.major = element_blank(),
      # panel.grid.minor = element_blank(),
      # axis.text.y = element_blank(),
      # axis.title.y = element_blank(),
      axis.text.x = ggplot2::element_text(size = 20),
      # text = element_text(size = 5),
      # plot.title = element_blank(),
      # panel.background = ggplot2::element_rect(fill = "white"),
      plot.background = ggplot2::element_rect(fill = "white"),
      panel.border = ggplot2::element_blank()
    )
}


# stRoke::trial["male"] |> to_clean_levels()
to_clean_levels <- function(data, missing.text = "Missing") {
  if (is.data.frame(data)) {
    data |>
      lapply(all_levels_clean) |>
      dplyr::bind_cols()
  } else {
    data |>
      all_levels_clean()
  }
}

# stRoke::trial["mrs_1"] |> missing_to_text_levels()
missing_to_text_levels <- function(data, missing.text = "Missing") {
  data |>
    dplyr::mutate(
      dplyr::across(dplyr::where(is.factor), \(.x) {
        if (anyNA(.x)) forcats::fct_na_value_to_level(.x, missing.text) else .x
      })
    )
}

all_levels_clean <- function(data) {
  data |>
    (\(.x) {
      if (is.logical(.x)) as.factor(.x) else .x
    })() |>
    (\(.x) {
      if (is.factor(.x)) forcats::fct_drop(.x) else .x
    })()
}

# stRoke::trial$mrs_1 |> color_levels_gen()
color_levels_gen <- function(data, na.color = "grey80", palette = "viridis") {
  out <- generate_colors(
    n = length(levels(to_clean_levels(data))),
    palette = palette
  )
  if (anyNA(data)) {
    out <- c(out, na.color)
  }
  out
}


########
#### Current file: /Users/au301842/FreesearchR/R//plot_scatter.R 
########

#' Beautiful violin plot
#'
#' @returns ggplot2 object
#' @export
#'
#' @name data-plots
#'
#' @examples
#' mtcars |> plot_scatter(pri = "mpg", sec = "wt")
#' mtcars |> plot_scatter(pri = "mpg", sec = "wt",ter="carb")
plot_scatter <- function(
  data,
  pri,
  sec,
  ter = NULL,
  color.palette = "viridis",
  grouped_text = "Grouped by",
  ...
) {
  if (is.null(ter)) {
    rempsyc::nice_scatter(
      data = data,
      predictor = sec,
      response = pri,
      xtitle = get_label(data, var = sec),
      ytitle = get_label(data, var = pri)
    )
  } else {
    rempsyc::nice_scatter(
      data = data,
      predictor = sec,
      response = pri,
      group = ter,
      xtitle = get_label(data, var = sec),
      ytitle = get_label(data, var = pri)
    ) +
      scale_color_generate(palette = color.palette)
  }
}


########
#### Current file: /Users/au301842/FreesearchR/R//plot_violin.R 
########

#' Beautiful violin plot
#'
#' @returns ggplot2 object
#' @export
#'
#' @name data-plots
#'
#' @examples
#' mtcars |> plot_violin(pri = "mpg", sec = "cyl")
#' mtcars |> plot_violin(pri = "mpg", sec = "cyl", ter = "gear", color.palette="Blues")
plot_violin <- function(
  data,
  pri,
  sec,
  ter = NULL,
  color.palette = "viridis",
  grouped_text = "Grouped by",
  ...
) {
  if (!is.null(ter)) {
    ds <- split(data, data[ter])
  } else {
    ds <- list(data)
  }

  suppressWarnings({
    out <- lapply(ds, \(.ds) {
      rempsyc::nice_violin(
        data = .ds,
        group = sec,
        response = pri,
        xtitle = get_label(data, var = sec),
        ytitle = get_label(data, var = pri),
        ...
      ) +
        scale_fill_generate(palette = color.palette)
    })

    wrap_plot_list(out, title = paste(grouped_text, get_label(data, ter)))
  })
  # patchwork::wrap_plots(out,guides = "collect")
}


########
#### Current file: /Users/au301842/FreesearchR/R//plot-download-module.R 
########

## This module has currently not been implemented

plot_download_ui <- regression_ui <- function(id, ...) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shinyWidgets::noUiSliderInput(
      inputId = ns("plot_height"),
      label = "Plot height (mm)",
      min = 50,
      max = 300,
      value = 100,
      step = 1,
      format = shinyWidgets::wNumbFormat(decimals = 0),
      color = datamods:::get_primary_color()
    ),
    shinyWidgets::noUiSliderInput(
      inputId = ns("plot_width"),
      label = "Plot width (mm)",
      min = 50,
      max = 300,
      value = 100,
      step = 1,
      format = shinyWidgets::wNumbFormat(decimals = 0),
      color = datamods:::get_primary_color()
    ),
    shinyWidgets::noUiSliderInput(
      inputId = ns("plot_scale"),
      label = "Plot scale",
      min = 0.1,
      max = 5,
      value = 2,
      step = .1,
      format = shinyWidgets::wNumbFormat(decimals = 1),
      color = datamods:::get_primary_color()
    ),
    shiny::selectInput(
      inputId = ns("plot_type"),
      label = "File format",
      choices = list(
        "png",
        "tiff",
        "eps",
        "pdf",
        "jpeg",
        "svg"
      )
    ),
    shiny::br(),
    # Button
    shiny::downloadButton(
      outputId = ns("download_plot"),
      label = "Download plot",
      icon = phosphoricons::ph("arrow-fat-down")
      # icon = shiny::icon("download")
    )
  )
}

plot_download_server <- function(id, data, file_name = "reg_plot", ...) {
  shiny::moduleServer(
    id = id,
    module = function(input, output, session) {
      output$download_plot <- shiny::downloadHandler(
        filename = function() {
          paste0(file_name, ".", input$plot_type)
        },
        content = function(file) {
          shiny::withProgress(message = "Saving the plot. Hold on for a moment..", {
            ggplot2::ggsave(
              filename = file,
              plot = data,
              width = input$plot_width,
              height = input$plot_height,
              dpi = 300,
              units = "mm",
              scale = input$plot_scale
            )
          })
        }
      )
    }
  )
}


plot_download_demo_app <- function() {
  ui <- bslib::page_fillable(
    title = "Plot Download Demo",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        title = "Download Settings",
        plot_download_ui(id = "plot_dwn")
      ),
      bslib::card(
        bslib::card_header("Sample Plot"),
        shiny::plotOutput("demo_plot", height = "500px")
      )
    )
  )

  server <- function(input, output, session) {
    # Create a sample ggplot
    sample_plot <- ggplot2::ggplot(
      mtcars,
      ggplot2::aes(x = wt, y = mpg, color = factor(cyl))
    ) +
      ggplot2::geom_point(size = 3) +
      ggplot2::geom_smooth(method = "lm", se = TRUE) +
      ggplot2::labs(
        title = "Car Weight vs MPG",
        x = "Weight (1000 lbs)",
        y = "Miles per Gallon",
        color = "Cylinders"
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(size = 16, face = "bold"),
        legend.position = "bottom"
      )

    # Display the plot
    output$demo_plot <- shiny::renderPlot({
      sample_plot
    })

    # Connect to download module
    plot_download_server(
      id = "plot_dwn",
      data = sample_plot,
      file_name = "mtcars_plot"
    )
  }

  shiny::shinyApp(ui, server)
}

# Run the demo
# plot_download_demo_app()


########
#### Current file: /Users/au301842/FreesearchR/R//plot-helpers.R 
########

#' Implemented functions
#'
#' @description
#' Library of supported functions. The list name and "descr" element should be
#' unique for each element on list.
#'
#' -   fun: the plotting function
#'
#' -   fun.args: default parameters for the plotting function
#'
#' -   descr: Plot description
#'
#' -   note: Short note/description of the function for displaying in ui and docs
#'
#' -   primary.type: Primary variable data type (see [data_type])
#'
#' -   base: holds a list of parameters for plot input fields generation
#'     Secondary and tertiary variable input fields are mandatory.
#'
#'
#' @returns list
#' @export
#'
#' @examples
#' available_plots() |> str()
available_plots <- function() {
  list(
    plot_bar_rel = list(
      fun = "plot_bar",
      fun.args = list(style = "fill"),
      descr = i18n$t("Stacked relative barplot"),
      note = i18n$t(
        "Create relative stacked barplots to show the distribution of categorical levels"
      ),
      primary.type = c("dichotomous", "categorical"),
      ### Input definitions ###
      base = list(
        list(
          id = "secondary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          allow_none = FALSE,
          # inputId = "sec",
          label = i18n$t("Additional variable"),
          multiple = FALSE
        ),
        list(
          id = "tertiary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          # inputId = "sec",
          label = i18n$t("Grouping variable"),
          multiple = FALSE
        )
      ),
      advanced = list()
      #########
    ),
    plot_bar_abs = list(
      fun = "plot_bar",
      fun.args = list(style = "dodge"),
      descr = i18n$t("Side-by-side barplot"),
      note = i18n$t(
        "Create side-by-side barplot to show the distribution of categorical levels"
      ),
      primary.type = c("dichotomous", "categorical"),
      ### Input definitions ###
      base = list(
        list(
          id = "secondary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          allow_none = TRUE,
          # inputId = "sec",
          label = i18n$t("Secondary variable"),
          multiple = FALSE
        ),
        list(
          id = "tertiary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          # inputId = "sec",
          label = i18n$t("Grouping variable"),
          multiple = FALSE
        )
      ),
      advanced = list()
      #########
    ),
    plot_hbars = list(
      fun = "plot_hbars",
      descr = i18n$t("Stacked horizontal bars"),
      note = i18n$t(
        "A classical way of visualising the distribution of an ordinal scale like the modified Ranking Scale and known as Grotta bars"
      ),
      primary.type = c("dichotomous", "categorical"),
      ### Input definitions ###
      base = list(
        list(
          id = "secondary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          allow_none = TRUE,
          # inputId = "sec",
          label = i18n$t("Secondary variable"),
          multiple = FALSE
        ),
        list(
          id = "tertiary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          # inputId = "sec",
          label = i18n$t("Grouping variable"),
          multiple = FALSE
        ),
        list(
          id = "reverse",
          type = "select_input",
          label = i18n$t("Reverse colors"),
          choices = c(yes = TRUE, no = FALSE)
        )
      ),
      advanced = list()
      #########
    ),
    plot_violin = list(
      fun = "plot_violin",
      descr = i18n$t("Violin plot"),
      note = i18n$t(
        "A modern alternative to the classic boxplot to visualise data distribution"
      ),
      primary.type = c("datetime", "continuous", "sequential"),
      ### Input definitions ###
      base = list(
        list(
          id = "secondary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          allow_none = TRUE,
          # inputId = "sec",
          label = i18n$t("Secondary variable"),
          multiple = FALSE
        ),
        list(
          id = "tertiary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          # inputId = "sec",
          label = i18n$t("Grouping variable"),
          multiple = FALSE
        )
      ),
      advanced = list()
      #########
    ),
    plot_sankey = list(
      fun = "plot_sankey",
      descr = i18n$t("Sankey plot"),
      note = i18n$t("A way of visualising change between groups"),
      primary.type = c("dichotomous", "categorical"),
      ### Input definitions ###
      base = list(
        list(
          id = "secondary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          allow_none = FALSE,
          # inputId = "sec",
          label = i18n$t("Secondary variable"),
          multiple = FALSE
        ),
        list(
          id = "tertiary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          # inputId = "sec",
          label = i18n$t("Grouping variable"),
          multiple = FALSE
        )
      ),
      advanced = list()
      #########
    ),
    plot_scatter = list(
      fun = "plot_scatter",
      descr = i18n$t("Scatter plot"),
      note = i18n$t("A classic way of showing the association between to variables"),
      primary.type = c("datetime", "continuous"),
      ### Input definitions ###
      base = list(
        list(
          id = "secondary",
          type = "select_variables",
          var_types = c("datetime", "continuous", "categorical"),
          allow_none = FALSE,
          # inputId = "sec",
          label = i18n$t("Secondary variable"),
          multiple = FALSE
        ),
        list(
          id = "tertiary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          # inputId = "sec",
          label = i18n$t("Grouping variable"),
          multiple = FALSE
        )
      ),
      advanced = list()
      #########
    ),
    plot_box = list(
      fun = "plot_box",
      descr = i18n$t("Box plot"),
      note = i18n$t("A classic way to plot data distribution by groups"),
      primary.type = c("datetime", "continuous"),
      ### Input definitions ###
      base = list(
        list(
          id = "secondary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          allow_none = TRUE,
          # inputId = "sec",
          label = i18n$t("Secondary variable"),
          multiple = FALSE
        ),
        list(
          id = "tertiary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          # inputId = "sec",
          label = i18n$t("Grouping variable"),
          multiple = FALSE
        )
      ),
      advanced = list()
      #########
    ),
    plot_euler = list(
      fun = "plot_euler",
      descr = i18n$t("Euler diagram"),
      note = i18n$t(
        "Generate area-proportional Euler diagrams to display set relationships"
      ),
      primary.type = c("dichotomous"),
      ### Input definitions ###
      base = list(
        list(
          id = "secondary",
          type = "select_variables",
          var_types = c("dichotomous"),
          allow_none = FALSE,
          # inputId = "sec",
          label = i18n$t("Secondary variable"),
          multiple = TRUE,
          maxItems = 4
        ),
        list(
          id = "tertiary",
          type = "select_variables",
          var_types = c("dichotomous"),
          # inputId = "sec",
          label = i18n$t("Grouping variable"),
          multiple = FALSE
        )
      ),
      advanced = list()
      #########
    ),
    plot_likert = list(
      fun = "plot_likert",
      descr = i18n$t("Likert diagram"),
      note = i18n$t("Plot survey results"),
      primary.type = c("dichotomous", "categorical"),
      ### Input definitions ###
      base = list(
        list(
          id = "secondary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          allow_none = TRUE,
          # inputId = "sec",
          label = i18n$t("Additional variables"),
          multiple = TRUE
        ),
        list(
          id = "tertiary",
          type = "select_variables",
          var_types = c("dichotomous", "categorical"),
          # inputId = "sec",
          label = i18n$t("Grouping variable"),
          multiple = FALSE
        )
      ),
      advanced = list()
      #########
    )
  )
}

# Helper function to create input elements dynamically
create_input_element <- function(params, ns, input_id) {
  # Add the namespaced inputId to the arguments
  params$inputId <- ns(input_id)

  # Map input types to Shiny functions
  input_function <- switch(
    params$type,
    "numeric_input" = shiny::numericInput,
    "select_input" = shiny::selectInput,
    "checkbox_input" = shiny::checkboxInput,
    "slider_input" = shiny::sliderInput,
    "text_input" = shiny::textInput,
    "select_variables" = selectPlotVariables
  )

  params$type <- NULL
  params$id <- NULL


  # Call the function with all arguments
  do.call(input_function, params)
}

#' Wrapper for columnSelectInput
#'
selectPlotVariables <- function(data,
                                exclude = NULL,
                                allow_none = TRUE,
                                var_types,
                                ...) {
  datar <- if (is.reactive(data)) {
    data
  } else {
    reactive(data)
  }

  cols <- all_but(colnames(subset_types(datar(), var_types)), exclude)

  if (isTRUE(allow_none)) {
    cols <- c("none", cols)
  }

  params <- list(...)

  params$none_label <- i18n$t("No variable")
  params$col_subset <- cols

  rlang::exec(columnSelectInput, !!!append_list(datar(), params, "data"))
}



#' Select all from vector but
#'
#' @param data vector
#' @param ... exclude
#'
#' @returns vector
#' @export
#'
#' @examples
#' all_but(1:10, c(2, 3), 11, 5)
all_but <- function(data, ...) {
  data[!data %in% c(...)]
}

#' Easily subset by data type function
#'
#' @param data data
#' @param types desired types
#' @param type.fun function to get type. Default is outcome_type
#'
#' @returns vector
#' @export
#'
#' @examples
#' default_parsing(mtcars) |> subset_types("ordinal")
#' default_parsing(mtcars) |> subset_types(c("dichotomous", "categorical"))
#' #' default_parsing(mtcars) |> subset_types("factor",class)
subset_types <- function(data, types, type.fun = data_type) {
  data[sapply(data, type.fun) %in% types]
}


#' Implemented functions
#'
#' @description
#' Library of supported functions. The list name and "descr" element should be
#' unique for each element on list.
#'
#' -   descr: Plot description
#'
#' -   primary.type: Primary variable data type (continuous, dichotomous or ordinal)
#'
#' -   secondary.type: Secondary variable data type (continuous, dichotomous or ordinal)
#'
#' -   secondary.extra: "none" or NULL to have option to choose none.
#'
#' -   tertiary.type: Tertiary variable data type (continuous, dichotomous or ordinal)
#'
#'
#' @returns list
#' @export
#'
#' @examples
#' supported_plots() |> str()
supported_plots <- function() {
  list(
    plot_bar_rel = list(
      fun = "plot_bar",
      fun.args = list(style = "fill"),
      descr = i18n$t("Stacked relative barplot"),
      note = i18n$t(
        "Create relative stacked barplots to show the distribution of categorical levels"
      ),
      primary.type = c("dichotomous", "categorical"),
      secondary.type = c("dichotomous", "categorical"),
      secondary.multi = FALSE,
      tertiary.type = c("dichotomous", "categorical"),
      secondary.extra = NULL
    ),
    plot_bar_abs = list(
      fun = "plot_bar",
      fun.args = list(style = "dodge"),
      descr = i18n$t("Side-by-side barplot"),
      note = i18n$t(
        "Create side-by-side barplot to show the distribution of categorical levels"
      ),
      primary.type = c("dichotomous", "categorical"),
      secondary.type = c("dichotomous", "categorical"),
      secondary.multi = FALSE,
      tertiary.type = c("dichotomous", "categorical"),
      secondary.extra = "none"
    ),
    plot_hbars = list(
      fun = "plot_hbars",
      descr = i18n$t("Stacked horizontal bars"),
      note = i18n$t(
        "A classical way of visualising the distribution of an ordinal scale like the modified Ranking Scale and known as Grotta bars"
      ),
      primary.type = c("dichotomous", "categorical"),
      secondary.type = c("dichotomous", "categorical"),
      secondary.multi = FALSE,
      tertiary.type = c("dichotomous", "categorical"),
      secondary.extra = "none"
    ),
    plot_violin = list(
      fun = "plot_violin",
      descr = i18n$t("Violin plot"),
      note = i18n$t(
        "A modern alternative to the classic boxplot to visualise data distribution"
      ),
      primary.type = c("datetime", "continuous"),
      secondary.type = c("dichotomous", "categorical"),
      secondary.multi = FALSE,
      secondary.extra = "none",
      tertiary.type = c("dichotomous", "categorical")
    ),
    # plot_ridge = list(
    #   descr = "Ridge plot",
    #   note = "An alternative option to visualise data distribution",
    #   primary.type = "continuous",
    #   secondary.type = c("dichotomous" ,"categorical"),
    #   tertiary.type = c("dichotomous" ,"categorical"),
    #   secondary.extra = NULL
    # ),
    plot_sankey = list(
      fun = "plot_sankey",
      descr = i18n$t("Sankey plot"),
      note = i18n$t("A way of visualising change between groups"),
      primary.type = c("dichotomous", "categorical"),
      secondary.type = c("dichotomous", "categorical"),
      secondary.multi = FALSE,
      secondary.extra = NULL,
      tertiary.type = c("dichotomous", "categorical")
    ),
    plot_scatter = list(
      fun = "plot_scatter",
      descr = i18n$t("Scatter plot"),
      note = i18n$t("A classic way of showing the association between to variables"),
      primary.type = c("datetime", "continuous"),
      secondary.type = c("datetime", "continuous", "categorical"),
      secondary.multi = FALSE,
      tertiary.type = c("dichotomous", "categorical"),
      secondary.extra = NULL
    ),
    plot_box = list(
      fun = "plot_box",
      descr = i18n$t("Box plot"),
      note = i18n$t("A classic way to plot data distribution by groups"),
      primary.type = c("datetime", "continuous"),
      secondary.type = c("dichotomous", "categorical"),
      secondary.multi = FALSE,
      tertiary.type = c("dichotomous", "categorical"),
      secondary.extra = "none"
    ),
    plot_euler = list(
      fun = "plot_euler",
      descr = i18n$t("Euler diagram"),
      note = i18n$t(
        "Generate area-proportional Euler diagrams to display set relationships"
      ),
      primary.type = c("dichotomous"),
      secondary.type = c("dichotomous"),
      secondary.multi = TRUE,
      secondary.max = 4,
      tertiary.type = c("dichotomous"),
      secondary.extra = NULL
    ),
    plot_likert = list(
      fun = "plot_likert",
      descr = i18n$t("Likert diagram"),
      note = i18n$t("Plot survey results"),
      primary.type = c("dichotomous", "categorical"),
      secondary.type = c("dichotomous", "categorical"),
      secondary.multi = TRUE,
      secondary.extra = NULL,
      tertiary.type = c("dichotomous", "categorical"),
      secondary.extra = NULL
    )
  )
}

#' Get possible regression models
#'
#' @param data data
#'
#' @returns character vector
#' @export
#'
#' @examples
#' mtcars |>
#'   default_parsing() |>
#'   dplyr::pull("cyl") |>
#'   possible_plots()
#'
#' mtcars |>
#'   default_parsing() |>
#'   dplyr::select("mpg") |>
#'   possible_plots()
possible_plots <- function(data, source_list = supported_plots()) {
  # data <- if (is.reactive(data)) data() else data
  if (is.data.frame(data)) {
    data <- data[[1]]
  }

  type <- data_type(data)

  if (type == "unknown") {
    out <- type
  } else {
    out <- source_list |>
      lapply(\(.x) {
        if (type %in% .x$primary.type) {
          .x$descr
        }
      }) |>
      unlist()
  }
  unname(out)
}

#' Get the function options based on the selected function description
#'
#' @param data vector
#'
#' @returns list
#' @export
#'
#' @examples
#' ls <- mtcars |>
#'   default_parsing() |>
#'   dplyr::pull(mpg) |>
#'   possible_plots() |>
#'   (\(.x){
#'     .x[[1]]
#'   })() |>
#'   get_plot_options()
get_plot_options <- function(data) {
  descrs <- supported_plots() |>
    lapply(\(.x) {
      .x$descr
    }) |>
    unlist()
  supported_plots() |>
    (\(.x) {
      .x[match(data, descrs)]
    })()
}

#' Get the function parameters based on the selected function description
#'
#' @param data vector
#'
#' @returns list
#' @export
#'
#' @examples
#' ls <- mtcars |>
#'   default_parsing() |>
#'   dplyr::pull(mpg) |>
#'   possible_plots() |>
#'   (\(.x){
#'     .x[[1]]
#'   })() |>
#'   get_input_params()
get_input_params <- function(data) {
  descr <- available_plots() |>
    lapply(\(.x) {
      .x$descr
    }) |>
    unlist()
  available_plots() |>
    (\(.x) {
      .x[match(data, descr)]
    })()
}


#' Wrapper to create plot based on provided type
#'
#' @param data data.frame
#' @param pri primary variable
#' @param sec secondary variable
#' @param ter tertiary variable
#' @param type plot type (derived from possible_plots() and matches custom function)
#' @param color.palette choose color palette. See \code{\link{plot_colors}} for support.
#' @param ... ignored for now
#'
#' @name data-plots
#'
#' @returns ggplot2 object
#' @export
#'
#' @examples
#' create_plot(mtcars, "plot_violin", "mpg", "cyl") |> attributes()
create_plot <- function(data,
                        type,
                        pri,
                        sec,
                        ter = NULL,
                        color.palette = "viridis",
                        ...) {
  if (!is.null(sec)) {
    if (!any(sec %in% names(data))) {
      sec <- NULL
    }
  }

  if (!is.null(ter)) {
    if (!ter %in% names(data)) {
      ter <- NULL
    }
  }

  parameters <- list(
    pri = pri,
    sec = sec,
    ter = ter,
    color.palette = color.palette,
    ...
  )

  out <- do.call(type, modifyList(parameters, list(data = data)))

  code <- rlang::call2(type, !!!parameters, .ns = "FreesearchR")

  attr(out, "code") <- code
  out
}

#' Print label, and if missing print variable name for plots
#'
#' @param data vector or data frame
#' @param var variable name. Optional.
#'
#' @returns character string
#' @export
#'
#' @examples
#' mtcars |> get_label(var = "mpg")
#' mtcars |> get_label()
#' mtcars$mpg |> get_label()
#' gtsummary::trial |> get_label(var = "trt")
#' gtsummary::trial$trt |> get_label()
#' 1:10 |> get_label()
get_label <- function(data, var = NULL) {
  # data <- if (is.reactive(data)) data() else data
  if (!is.null(var) & is.data.frame(data)) {
    data <- data[[var]]
  }
  out <- REDCapCAST::get_attr(data = data, attr = "label")
  if (is.na(out)) {
    if (is.null(var)) {
      out <- deparse(substitute(data))
    } else {
      if (is.symbol(var)) {
        out <- gsub('\"', "", deparse(substitute(var)))
      } else {
        out <- var
      }
    }
  }
  out
}


#' Line breaking at given number of characters for nicely plotting labels
#'
#' @param data string
#' @param lineLength maximum line length
#' @param fixed flag to force split at exactly the value given in lineLength.
#' Default is FALSE, only splitting at spaces.
#'
#' @returns character string
#' @export
#'
#' @examples
#' "Lorem ipsum... you know the routine" |> line_break()
#' paste(sample(letters[1:10], 100, TRUE), collapse = "") |> line_break(force = TRUE)
line_break <- function(data,
                       lineLength = 20,
                       force = FALSE) {
  if (isTRUE(force)) {
    ## This eats some letters when splitting a sentence... ??
    gsub(paste0("(.{1,", lineLength, "})(\\s|[[:alnum:]])"),
         "\\1\n",
         data)
  } else {
    paste(strwrap(data, lineLength), collapse = "\n")
  }
  ## https://stackoverflow.com/a/29847221
}


#' Wrapping
#'
#' @param data list of ggplot2 objects
#' @param tag_levels passed to patchwork::plot_annotation if given. Default is NULL
#' @param title panel title
#' @param guides passed to patchwork::wrap_plots()
#' @param axes passed to patchwork::wrap_plots()
#' @param axis_titles passed to patchwork::wrap_plots()
#' @param ... passed to patchwork::wrap_plots()
#'
#' @returns list of ggplot2 objects
#' @export
#'
wrap_plot_list <- function(data,
                           tag_levels = NULL,
                           title = NULL,
                           axis.font.family = NULL,
                           guides = "collect",
                           axes = "collect",
                           axis_titles = "collect",
                           y.axis.percentage = FALSE,
                           ...) {
  if (ggplot2::is_ggplot(data[[1]])) {
    if (length(data) > 1) {
      out <- data |>
        (\(.x) {
          if (rlang::is_named(.x)) {
            purrr::imap(.x, \(.y, .i) {
              .y + ggplot2::ggtitle(.i)
            })
          } else {
            .x
          }
        })() |>
        align_axes(percentage = y.axis.percentage) |>
        patchwork::wrap_plots(guides = guides,
                              axes = axes,
                              axis_titles = axis_titles,
                              ...)
      if (!is.null(tag_levels)) {
        out <- out + patchwork::plot_annotation(tag_levels = tag_levels)
      }
      if (!is.null(title)) {
        out <- out +
          patchwork::plot_annotation(
            title = title,
            theme = ggplot2::theme(plot.title = ggplot2::element_text(size = 25))
          )
      }
    } else {
      out <- data[[1]]
    }
  } else {
    cli::cli_abort("Can only wrap lists of {.cls ggplot} objects")
  }

  if (!is.null(axis.font.family)) {
    if (inherits(x = out, what = "patchwork")) {
      out <- out &
        ggplot2::theme(axis.text = ggplot2::element_text(family = axis.font.family))
    } else {
      out <- out +
        ggplot2::theme(axis.text = ggplot2::element_text(family = axis.font.family))
    }
  }

  out
}


#' Aligns axes between plots
#'
#' @param ... ggplot2 objects or list of ggplot2 objects
#'
#' @returns list of ggplot2 objects
#' @export
#'
align_axes <- function(...,
                       x.axis = TRUE,
                       y.axis = TRUE,
                       percentage = FALSE) {
  # https://stackoverflow.com/questions/62818776/get-axis-limits-from-ggplot-object
  # https://github.com/thomasp85/patchwork/blob/main/R/plot_multipage.R#L150
  if (ggplot2::is_ggplot(..1)) {
    ## Assumes list of ggplots
    p <- list(...)
  } else if (is.list(..1)) {
    ## Assumes list with list of ggplots
    p <- ..1
  } else {
    cli::cli_abort("Can only align {.cls ggplot} objects or a list of them")
  }

  yr <- clean_common_axis(p, "y")

  xr <- clean_common_axis(p, "x")

  suppressWarnings({
    p_out <- purrr::map(p, \(.x) {
      out <- .x
      if (isTRUE(x.axis)) {
        out <- out + ggplot2::xlim(xr)
      }
      if (isTRUE(y.axis)) {
        out <- out + ggplot2::ylim(yr)
      }
      out
    })
  })

  if (isTRUE(percentage)) {
    lapply(p_out, \(.x) {
      .x +
        ggplot2::scale_y_continuous(labels = scales::percent)
    })
  } else {
    p_out
  }
}

#' Extract and clean axis ranges
#'
#' @param p plot
#' @param axis axis. x or y.
#'
#' @returns vector
#' @export
#'
clean_common_axis <- function(p, axis) {
  purrr::map(p, ~ ggplot2::layer_scales(.x)[[axis]]$get_limits()) |>
    unlist() |>
    (\(.x) {
      if (is.numeric(.x)) {
        range(.x)
      } else {
        as.character(.x)
      }
    })() |>
    unique()
}


########
#### Current file: /Users/au301842/FreesearchR/R//redcap_read_shiny_module.R 
########

#' Shiny module to browser and export REDCap data
#'
#' @param id Namespace id
#' @param include_title logical to include title
#'
#' @rdname redcap_read_shiny_module
#'
#' @return shiny ui element
#' @export
m_redcap_readUI <- function(id, title = TRUE, url = NULL) {
  ns <- shiny::NS(id)

  if (isTRUE(title)) {
    title <- shiny::tags$h4(i18n$t("Import data from REDCap"), class = "redcap-module-title")
  }

  server_ui <- shiny::tagList(
    shiny::tags$h4(i18n$t("REDCap server")),
    shiny::textInput(
      inputId = ns("uri"),
      label = i18n$t("Web address"),
      value = if_not_missing(url, "https://redcap.your.institution/"),
      width = "100%"
    ),
    shiny::helpText(
      i18n$t(
        "Format should be either 'https://redcap.your.institution/' or 'https://your.institution/redcap/'"
      )
    ),
    shiny::br(),
    shiny::br(),
    shiny::passwordInput(
      inputId = ns("api"),
      label = i18n$t("API token"),
      value = "",
      width = "100%"
    ),
    shiny::helpText(i18n$t(
      "The token is a string of 32 numbers and letters."
    )),
    shiny::br(),
    shiny::br(),
    shiny::actionButton(
      inputId = ns("data_connect"),
      label = i18n$t("Connect"),
      icon = phosphoricons::ph("link",weight = "bold"),
      # icon = shiny::icon("link", lib = "glyphicon"),
      width = "100%",
      disabled = TRUE
    ),
    shiny::br(),
    shiny::br(),
    tags$div(
      id = ns("connect-placeholder"),
      shinyWidgets::alert(
        id = ns("connect-result"),
        status = "info",
        tags$p(
          phosphoricons::ph("info", weight = "bold"),
          i18n$t("Please fill in web address and API token, then press 'Connect'.")
        )
      ),
      dismissible = TRUE
    ),
    shiny::br()
  )

  filter_ui <-
    shiny::tagList(
      # width = 6,
      shiny::uiOutput(outputId = ns("arms")),
      shiny::textInput(
        inputId = ns("filter"),
        label = i18n$t("Optional filter logic (e.g., ⁠[gender] = 'female')")
      ),
      uiOutput(ns("filter_feedback"))
    )

  params_ui <-
    shiny::tagList(
      shiny::tags$h4(i18n$t("Data import parameters")),
      shiny::tags$div(
        ####
        #### All below was deactivated to deactivate filtering
        ####
        style = htmltools::css(
          display = "grid",
          gridTemplateColumns = "1fr 50px",
          gridColumnGap = "10px"
        ),
        shiny::uiOutput(outputId = ns("fields")),
        shiny::tags$div(
          class = "shiny-input-container",
          shiny::tags$label(
            class = "control-label",
            `for` = ns("dropdown_params"),
            "...",
            style = htmltools::css(visibility = "hidden")
          ),
          shinyWidgets::dropMenu(
            shiny::actionButton(
              inputId = ns("dropdown_params"),
              label = phosphoricons::ph("funnel",weight = "bold"),
              # label = shiny::icon("filter"),
              width = "50px"
            ),
            filter_ui
          )
        )
      ),
      shiny::helpText(
        i18n$t(
          "Select fields/variables to import and click the funnel to apply optional filters"
        )
      ),
      shiny::tags$br(),
      shiny::tags$br(),
      shiny::uiOutput(outputId = ns("data_type")),
      shiny::uiOutput(outputId = ns("fill")),
      shiny::actionButton(
        inputId = ns("data_import"),
        label = i18n$t("Import"),
        icon = phosphoricons::ph("download-simple",weight = "bold"),
        # icon = shiny::icon("download", lib = "glyphicon"),
        width = "100%",
        disabled = TRUE
      ),
      shiny::tags$br(),
      shiny::tags$br(),
      tags$div(
        id = ns("retrieved-placeholder"),
        shinyWidgets::alert(
          id = ns("retrieved-result"),
          status = "info",
          tags$p(
            phosphoricons::ph("info", weight = "bold"),
            "Please specify data to download, then press 'Import'."
          )
        ),
        dismissible = TRUE
      )
    )


  shiny::fluidPage(
    title = title,
    server_ui,
    # shiny::uiOutput(ns("params_ui")),
    shiny::conditionalPanel(condition = "output.connect_success == true", params_ui, ns = ns),
    shiny::br()
  )
}


#' @rdname redcap_read_shiny_module
#'
#' @return shiny server module
#' @export
#'
m_redcap_readServer <- function(id) {
  module <- function(input, output, session) {
    ns <- session$ns

    data_rv <- shiny::reactiveValues(
      dd_status = NULL,
      data_status = NULL,
      uri = NULL,
      project_name = NULL,
      info = NULL,
      arms = NULL,
      dd_list = NULL,
      data = NULL,
      rep_fields = NULL,
      code = NULL,
      filter_valid = NULL
    )

    shiny::observeEvent(list(input$api, input$uri), {
      shiny::req(input$api)
      shiny::req(input$uri)
      if (!is.null(input$uri)) {
        uri <- paste0(ifelse(
          endsWith(input$uri, "/"),
          input$uri,
          paste0(input$uri, "/")
        ), "api/")
      } else {
        uri <- input$uri
      }

      if (is_valid_redcap_url(uri) & is_valid_token(input$api)) {
        data_rv$uri <- uri
        shiny::updateActionButton(inputId = "data_connect", disabled = FALSE)
      } else {
        shiny::updateActionButton(inputId = "data_connect", disabled = TRUE)
      }
    })


    tryCatch({
      shiny::observeEvent(list(input$data_connect), {
        shiny::req(input$api)
        shiny::req(data_rv$uri)

        parameters <- list(redcap_uri = data_rv$uri, token = input$api)

        shiny::withProgress({
          imported <- try(rlang::exec(REDCapR::redcap_metadata_read, !!!parameters),
                          silent = TRUE)
        }, message = paste("Connecting to", data_rv$uri))

        ## TODO: Simplify error messages
        if (inherits(imported, "try-error") ||
            NROW(imported) < 1 ||
            ifelse(is.list(imported), !isTRUE(imported$success), FALSE)) {
          if (ifelse(is.list(imported),
                     !isTRUE(imported$success),
                     FALSE)) {
            mssg <- imported$raw_text
          } else {
            mssg <- attr(imported, "condition")$message
          }

          datamods:::insert_error(mssg = mssg, selector = "connect")
          data_rv$dd_status <- "error"
          data_rv$dd_list <- NULL
        } else if (isTRUE(imported$success)) {
          data_rv$dd_status <- "success"

          data_rv$info <- REDCapR::redcap_project_info_read(redcap_uri = data_rv$uri, token = input$api)$data

          datamods:::insert_alert(
            selector = ns("connect"),
            status = "success",
            include_data_alert(
              see_data_text = i18n$t("Click to see data dictionary"),
              dataIdName = "see_dd",
              extra = tags$p(
                tags$b(
                  phosphoricons::ph("check", weight = "bold"),
                  i18n$t("Connected to server!")
                ),
                glue::glue(
                  i18n$t(
                    "The {data_rv$info$project_title} project is loaded."
                  )
                )
              ),
              btn_show_data = TRUE
            )
          )

          data_rv$dd_list <- imported
        }
      }, ignoreInit = TRUE)
    }, warning = function(warn) {
      showNotification(paste0(warn), type = "warning")
    }, error = function(err) {
      showNotification(paste0(err), type = "error")
    })

    output$connect_success <- shiny::reactive(identical(data_rv$dd_status, "success"))
    shiny::outputOptions(output, "connect_success", suspendWhenHidden = FALSE)


    shiny::observeEvent(input$see_dd, {
      show_data(
        purrr::pluck(data_rv$dd_list, "data"),
        title = i18n$t("Data dictionary"),
        type = "modal",
        show_classes = FALSE,
        tags$b(i18n$t("Preview:"))
      )
    })

    shiny::observeEvent(input$see_data, {
      show_data(
        # purrr::pluck(data_rv$dd_list, "data"),
        data_rv$data,
        title = i18n$t("Imported data set"),
        type = "modal",
        show_classes = FALSE,
        tags$b(i18n$t("Preview:"))
      )
    })

    arms <- shiny::reactive({
      shiny::req(input$api)
      shiny::req(data_rv$uri)

      REDCapR::redcap_event_read(redcap_uri = data_rv$uri, token = input$api)$data
    })

    output$fields <- shiny::renderUI({
      shiny::req(data_rv$dd_list)
      shinyWidgets::virtualSelectInput(
        inputId = ns("fields"),
        label = i18n$t("Select fields/variables to import:"),
        choices = purrr::pluck(data_rv$dd_list, "data") |>
          dplyr::select(field_name, form_name) |>
          (\(.x) {
            split(.x$field_name, REDCapCAST::as_factor(.x$form_name))
          })(),
        updateOn = "change",
        multiple = TRUE,
        search = TRUE,
        showValueAsTags = TRUE,
        width = "100%"
      )
    })

    output$data_type <- shiny::renderUI({
      shiny::req(data_rv$info)
      if (isTRUE(data_rv$info$has_repeating_instruments_or_events)) {
        vectorSelectInput(
          inputId = ns("data_type"),
          label = i18n$t("Specify the data format"),
          choices = c(
            "Wide data (One row for each subject)" = "wide",
            "Long data for project with repeating instruments (default REDCap)" = "long"
          ),
          selected = "wide",
          multiple = FALSE,
          width = "100%"
        )
      }
    })

    output$fill <- shiny::renderUI({
      shiny::req(data_rv$info)
      shiny::req(input$data_type)

      ## Get repeated field
      data_rv$rep_fields <- data_rv$dd_list$data$field_name[data_rv$dd_list$data$form_name %in% repeated_instruments(uri = data_rv$uri, token = input$api)]

      if (input$data_type == "long" &&
          isTRUE(any(input$fields %in% data_rv$rep_fields))) {
        vectorSelectInput(
          inputId = ns("fill"),
          label = i18n$t("Fill missing values?"),
          choices = c(
            "Yes, fill missing, non-repeated values" = "yes",
            "No, leave the data as is" = "no"
          ),
          selected = "no",
          multiple = FALSE,
          width = "100%"
        )
      }
    })

    shiny::observeEvent(input$fields, {
      if (is.null(input$fields) | length(input$fields) == 0) {
        shiny::updateActionButton(inputId = "data_import", disabled = TRUE)
      } else {
        shiny::updateActionButton(inputId = "data_import", disabled = FALSE)
      }
    })

    output$arms <- shiny::renderUI({
      if (NROW(arms()) > 0) {
        vectorSelectInput(
          inputId = ns("arms"),
          selected = NULL,
          label = "Filter by events/arms",
          choices = stats::setNames(arms()[[3]], arms()[[1]]),
          multiple = TRUE,
          width = "100%"
        )
      }
    })


    filter_validation <- reactive({
      val <- trimws(input$filter)
      if (nchar(val) == 0)
        return(NULL)
      validate_redcap_filter(val, purrr::pluck(data_rv$dd_list, "data"))
    })

    output$filter_feedback <- renderUI({
      result <- filter_validation()
      if (is.null(result)) {
        data_rv$filter_valid <- NULL
        return(NULL)
      }

      if (result$valid) {
        data_rv$filter_valid <- TRUE
        tags$span(style = "color: green;", "\u2713 Filter is valid")
      } else {
        data_rv$filter_valid <- FALSE

        tags$span(style = "color: red;",
                  "\u2717 ",
                  line_break(result$message, lineLength = 30))
      }
    })

    shiny::observeEvent(input$data_import, {
      shiny::req(input$fields)

      record_id <- purrr::pluck(data_rv$dd_list, "data")[[1]][1]

      if (!is.null(data_rv$filter_valid)) {
        if (isTRUE(data_rv$filter_valid)) {
          filter <- trimws(input$filter)
        } else {
          filter <- ""
        }
      } else {
        filter <- ""
      }

      parameters <- list(
        uri = data_rv$uri,
        token = input$api,
        fields = unique(c(record_id, input$fields)),
        events = input$arms,
        raw_or_label = "both",
        filter_logic = filter,
        # filter_logic = "",
        split_forms = ifelse(
          input$data_type == "long" && !is.null(input$data_type),
          "none",
          "all"
        )
      )

      shiny::withProgress(message = "Downloading REDCap data. Hold on for a moment..", {
        imported <- try({
          rlang::exec(REDCapCAST::read_redcap_tables, !!!parameters)
          # if (nrow(out)==0){
          #   stop("No data was exported")
          # } else {
          #   out
          # }
        }, # error = function(err) {
        #   showNotification(i18n$t("An error was encountered exporting data. Please review data filter."), type = "error")
        # },
        silent = TRUE)
      })

      # d <- REDCapCAST::apply_factor_labels(data = imported$survey, meta = data_rv$dd_list$data)

      parameters_code <- parameters[c("uri",
                                      "fields",
                                      "events",
                                      "raw_or_label",
                                      "filter_logic")]

      code <- rlang::call2("easy_redcap",
                           !!!utils::modifyList(
                             parameters_code,
                             list(
                               data_format = ifelse(
                                 input$data_type == "long" && !is.null(input$data_type),
                                 "long",
                                 "wide"
                               ),
                               project.name = simple_snake(data_rv$info$project_title)
                             )
                           ),
                           .ns = "REDCapCAST")

      if (inherits(imported, "try-error") |
          NROW(imported) == 0 |
          (length(imported) == 1 & !is.list(imported))) {
        data_rv$data_status <- "error"
        data_rv$data_list <- NULL
        data_rv$data_message <- i18n$t("An empty data set was imported. Please review data filter.")
        data_rv$data <- NULL
      } else {
        data_rv$data_status <- "success"
        data_rv$data_message <- i18n$t("Requested data was retrieved!")

        ## The data management below should be separated to allow for changing
        ## "wide"/"long" without re-importing data

        if (parameters$split_form == "all") {
          out <- imported |>
            # redcap_wider()
            REDCapCAST::redcap_wider()
        } else {
          if (identical(input$fill, "yes")) {
            ## Repeated fields


            ## Non-repeated fields in current dataset
            inc_non_rep <- names(imported)[!names(imported) %in% data_rv$rep_fields]

            out <- imported |>
              drop_empty_event() |>
              dplyr::group_by(!!dplyr::sym(names(imported)[1])) |>
              tidyr::fill(inc_non_rep) |>
              dplyr::ungroup()
          } else {
            out <- imported |>
              drop_empty_event()
          }
        }

        ## Ensure correct factor labels
        ## It is a little hacky and should be included in the read_redcap_tables, but is lost along the way
        out <- REDCapCAST::apply_factor_labels(data = out, meta = data_rv$dd_list$data)


        in_data_check <- parameters$fields %in% names(out) |
          sapply(names(out), \(.x) any(sapply(
            parameters$fields, \(.y) startsWith(.x, .y)
          )))

        if (!any(in_data_check[-1])) {
          data_rv$data_status <- "warning"
          data_rv$data_message <- i18n$t(
            "Data retrieved, but it looks like only the ID was retrieved from the server. Please check with your REDCap administrator that you have required permissions for data access."
          )
        }

        if (!all(in_data_check)) {
          data_rv$data_status <- "warning"
          data_rv$data_message <- i18n$t(
            "Data retrieved, but it looks like not all requested fields were retrieved from the server. Please check with your REDCap administrator that you have required permissions for data access."
          )
        }

        data_rv$code <- code

        ## Level labels nare lost at this point...
        data_rv$data <- out |>
          dplyr::select(-dplyr::ends_with("_complete")) |>
          # dplyr::select(-dplyr::any_of(record_id)) |>
          REDCapCAST::suffix2label()

      }
    })

    shiny::observeEvent(data_rv$data_status, {
      if (identical(data_rv$data_status, "error")) {
        ## The insert error wouldn't work. Inserted through regular.
        # datamods:::insert_error(mssg = data_rv$data_message,
        #                         selector = ns("retrieved"))
        datamods:::insert_alert(
          selector = ns("retrieved"),
          status = "danger",
          tags$p(
            tags$b(
              phosphoricons::ph("warning", weight = "bold"),
              "Warning!"
            ),
            data_rv$data_message
          )
        )
      } else if (identical(data_rv$data_status, "success")) {
        datamods:::insert_alert(
          selector = ns("retrieved"),
          status = data_rv$data_status,
          # tags$p(
          #   tags$b(phosphoricons::ph("check", weight = "bold"), "Success!"),
          #   data_rv$data_message
          # ),
          include_data_alert(
            see_data_text = i18n$t("Click to see the imported data"),
            dataIdName = "see_data",
            extra = tags$p(tags$b(
              phosphoricons::ph("check", weight = "bold"),
              data_rv$data_message
            )),
            btn_show_data = TRUE
          )
        )
      } else {
        datamods:::insert_alert(
          selector = ns("retrieved"),
          status = data_rv$data_status,
          tags$p(
            tags$b(
              phosphoricons::ph("warning", weight = "bold"),
              "Warning!"
            ),
            data_rv$data_message
          )
        )
      }
    })

    return(
      list(
        status = shiny::reactive(data_rv$data_status),
        name = shiny::reactive(data_rv$info$project_title),
        info = shiny::reactive(data_rv$info),
        code = shiny::reactive(data_rv$code),
        data = shiny::reactive(data_rv$data)
      )
    )
  }

  shiny::moduleServer(id = id, module = module)
}

#' @importFrom htmltools tagList tags
#' @importFrom shiny icon getDefaultReactiveDomain
include_data_alert <- function(dataIdName = "see_data",
                               btn_show_data,
                               see_data_text = "Click to see data",
                               extra = NULL,
                               session = shiny::getDefaultReactiveDomain()) {
  if (isTRUE(btn_show_data)) {
    success_message <- tagList(extra,
                               tags$br(),
                               shiny::actionLink(
                                 inputId = session$ns(dataIdName),
                                 label = tagList(phosphoricons::ph("book-open-text"), see_data_text)
                               ))
  }
  return(success_message)
}

# #' REDCap import teal data module
# #'
# #' @rdname redcap_read_shiny_module
# tdm_redcap_read <- teal::teal_data_module(
#   ui <- function(id) {
#     shiny::fluidPage(
#       m_redcap_readUI(id)
#     )
#   },
#   server = function(id) {
#     m_redcap_readServer(id, output.format = "teal")
#   }
# )


#' Test if url is valid format for REDCap API
#'
#' @param url url
#'
#' @returns logical
#' @export
#'
#' @examples
#' url <- c(
#'   "www.example.com",
#'   "redcap.your.inst/api/",
#'   "https://redcap.your.inst/api/",
#'   "https://your.inst/redcap/api/",
#'   "https://www.your.inst/redcap/api/"
#' )
#' is_valid_redcap_url(url)
is_valid_redcap_url <- function(url) {
  pattern <- "https://[^ /$.?#].[^\\s]*/api/$"
  stringr::str_detect(url, pattern)
}

#' Validate REDCap token
#'
#' @param token token
#' @param pattern_env pattern
#'
#' @returns logical
#' @export
#'
#' @examples
#' token <- paste(sample(c(1:9, LETTERS[1:6]), 32, TRUE), collapse = "")
#' is_valid_token(token)
is_valid_token <- function(token,
                           pattern_env = NULL,
                           nchar = 32) {
  checkmate::assert_character(token, any.missing = TRUE, len = 1)

  if (!is.null(pattern_env)) {
    checkmate::assert_character(pattern_env, any.missing = FALSE, len = 1)
    pattern <- pattern_env
  } else {
    pattern <- glue::glue("^([0-9A-Fa-f]{<nchar>})(?:\\n)?$",
                          .open = "<",
                          .close = ">")
  }

  if (is.na(token)) {
    out <- FALSE
  } else if (is.null(token)) {
    out <- FALSE
  } else if (nchar(token) == 0L) {
    out <- FALSE
  } else if (!grepl(pattern, token, perl = TRUE)) {
    out <- FALSE
  } else {
    out <- TRUE
  }
  out
}

#' Get names of repeated instruments
#'
#' @param uri REDCap database uri
#' @param token database token
#'
#' @returns vector
#' @export
#'
repeated_instruments <- function(uri, token) {
  instruments <- REDCapR::redcap_event_instruments(redcap_uri = uri, token = token)
  unique(instruments$data$form[duplicated(instruments$data$form)])
}

#' Drop empty events from REDCap export
#'
#' @param data data
#' @param event "redcap_event_name", "redcap_repeat_instrument" or
#' "redcap_repeat_instance"
#'
#' @returns data.frame
#' @export
#'
drop_empty_event <- function(data, event = "redcap_event_name") {
  generics <- c(
    names(data)[1],
    "redcap_event_name",
    "redcap_repeat_instrument",
    "redcap_repeat_instance"
  )

  filt <- split(data, data[[event]]) |>
    lapply(\(.x) {
      dplyr::select(.x, -tidyselect::all_of(generics)) |>
        REDCapCAST::all_na()
    }) |>
    unlist()

  data[data[[event]] %in% names(filt)[!filt], ]
}


#' Validate a REDCap server-side filter string against a data dictionary
#'
#' Checks that a REDCap filter expression is syntactically correct and
#' consistent with the field types defined in the project data dictionary.
#' Plain text without field references is always rejected. Multi-clause
#' filters joined by \code{AND} or \code{OR} are supported.
#'
#' @param filter A single character string containing the filter expression,
#'   e.g. \code{"[age] > 18"} or \code{"[cohabitation] = '1' AND [age] > 18"}.
#' @param dictionary A data frame representing the REDCap data dictionary in
#'   API export format, as returned by e.g. \code{REDCapCAST::get_redcap_metadata()}.
#'   Must contain at least the columns \code{field_name} and \code{field_type}.
#'   The columns \code{text_validation_type_or_show_slider_number} and
#'   \code{select_choices_or_calculations} are used when present for stricter
#'   type and choice validation.
#'
#' @return A named list with two elements:
#'   \describe{
#'     \item{\code{valid}}{Logical. \code{TRUE} if the filter passes all checks.}
#'     \item{\code{message}}{Character. \code{"Filter is valid."} on success, or
#'       a newline-separated string of error messages describing every problem
#'       found.}
#'   }
#'
#' @details
#' Validation rules by field type:
#' \describe{
#'   \item{\code{calc}}{Numeric fields. Value must be an unquoted number.
#'     All comparison operators (\code{=}, \code{!=}, \code{<}, \code{>},
#'     \code{<=}, \code{>=}) are accepted.}
#'   \item{\code{text} with date validation}{Fields with validation type
#'     \code{date_ymd}, \code{date_dmy}, \code{datetime_*}, etc. Value must be
#'     a quoted date/datetime string in \code{'YYYY-MM-DD'} format. All
#'     comparison operators are accepted.}
#'   \item{\code{text} with time validation}{Fields with validation type
#'     \code{time_hh_mm_ss} or \code{time_mm_ss}. Value must be a quoted time
#'     string, e.g. \code{'14:30:00'}. All comparison operators are accepted.}
#'   \item{\code{radio} / \code{dropdown}}{Categorical fields. Value must be a
#'     quoted choice code (e.g. \code{'1'}) that exists in the field's choice
#'     list. Only \code{=} and \code{!=} are accepted.}
#'   \item{\code{text} (plain)}{Free-text fields. Value must be a quoted string.
#'     Only \code{=} and \code{!=} are accepted.}
#' }
#'
#' @examples
#' \dontrun{
#' dict <- REDCapCAST::get_redcap_metadata(
#'   uri    = "https://redcap.example.com/api/",
#'   token  = Sys.getenv("REDCAP_TOKEN")
#' )
#'
#' validate_redcap_filter("[age] > 18", dict)
#' #> list(valid = TRUE, message = "Filter is valid.")
#'
#' validate_redcap_filter("only plain text", dict)
#' #> list(valid = FALSE, message = "Filter must contain at least one field ...")
#'
#' validate_redcap_filter("[cohabitation] = '1' AND [age] > 18", dict)
#' #> list(valid = TRUE, message = "Filter is valid.")
#' }
#'
#' @export
# REDCap filter validation based on data dictionary
#
# REDCap filter format: [field_name] operator value
# Example: [age] > 18
#          [cohabitation] = '1'
#          [inclusion] > '2020-01-01'
#
# Supported field types and their allowed operators/value formats:
#   text (no validation) -> string values, = != operators only
#   text (date_ymd/date_dmy) -> quoted date strings, all comparison operators
#   text (time_hh_mm_ss) -> quoted time strings, all comparison operators
#   text (datetime_*) -> quoted datetime strings, all comparison operators
#   text (autocomplete) -> string values, = != operators only
#   calc -> numeric values, all comparison operators
#   radio/dropdown -> quoted numeric codes, = != operators only

validate_redcap_filter <- function(filter, dictionary) {
  # --- Input checks ---
  if (!is.character(filter) ||
      length(filter) != 1 || nchar(trimws(filter)) == 0) {
    return(list(valid = FALSE, message = "Filter must be a non-empty string."))
  }

  if (!grepl("\\[.+\\]", filter)) {
    return(
      list(valid = FALSE, message = "Filter must contain at least one field reference in [brackets]. Plain text is not accepted.")
    )
  }

  # --- Column names (API export format) ---
  col_field    <- "field_name"
  col_type     <- "field_type"
  col_val_type <- "text_validation_type_or_show_slider_number"
  col_choices  <- "select_choices_or_calculations"

  missing_cols <- setdiff(c(col_field, col_type), names(dictionary))
  if (length(missing_cols) > 0) {
    stop("Dictionary is missing required columns: ",
         paste(missing_cols, collapse = ", "))
  }

  # --- Build lookup index once for O(1) field access ---
  field_idx    <- setNames(seq_len(nrow(dictionary)), dictionary[[col_field]])
  has_val_type <- col_val_type %in% names(dictionary)
  has_choices  <- col_choices  %in% names(dictionary)

  # --- Classify field types ---
  numeric_types    <- c("calc")
  date_validations <- c(
    "date_ymd",
    "date_dmy",
    "datetime_ymd",
    "datetime_dmy",
    "datetime_seconds_ymd",
    "datetime_seconds_dmy"
  )
  time_validations <- c("time_hh_mm_ss", "time_mm_ss")
  categorical_types <- c("radio", "dropdown", "checkbox")
  text_types        <- c("text", "autocomplete")

  num_ops  <- c("=", "!=", "<", ">", "<=", ">=")
  cat_ops  <- c("=", "!=")
  text_ops <- c("=", "!=")

  # --- Parse filter into clauses ---
  # Split on AND/OR (REDCap uses 'and'/'or' or 'AND'/'OR')
  clauses <- trimws(strsplit(filter, "(?i)\\s+(and|or)\\s+", perl = TRUE)[[1]])

  clause_pattern <- "^\\[([^\\]]+)\\]\\s*(=|!=|<=|>=|<|>)\\s*(.+)$"

  errors <- character(0)

  for (clause in clauses) {
    if (!grepl(clause_pattern, clause, perl = TRUE)) {
      errors <- c(
        errors,
        sprintf(
          "Clause '%s' does not match expected format: [field] operator value",
          clause
        )
      )
      next
    }

    parts    <- regmatches(clause, regexec(clause_pattern, clause, perl = TRUE))[[1]]
    field    <- parts[2]
    operator <- parts[3]
    value    <- trimws(parts[4])

    # --- Check field exists using pre-built index ---
    row_i <- field_idx[field]
    if (is.na(row_i)) {
      errors <- c(errors, sprintf("Unknown field: [%s]", field))
      next
    }

    field_type <- dictionary[[col_type]][row_i]
    val_type   <- if (has_val_type)
      dictionary[[col_val_type]][row_i]
    else
      ""
    if (is.na(val_type))
      val_type <- ""

    # --- Determine expected value format and allowed operators ---
    if (field_type %in% numeric_types ||
        grepl("^integer$|^number", val_type)) {
      if (!operator %in% num_ops) {
        errors <- c(
          errors,
          sprintf(
            "[%s] is numeric — operator '%s' is not valid. Use one of: %s",
            field,
            operator,
            paste(num_ops, collapse = ", ")
          )
        )
      }
      if (!grepl("^-?[0-9]+(\\.[0-9]+)?$", value)) {
        errors <- c(
          errors,
          sprintf(
            "[%s] is numeric — value '%s' should be an unquoted number (e.g. 18 or 3.5)",
            field,
            value
          )
        )
      }

    } else if (val_type %in% date_validations) {
      if (!operator %in% num_ops) {
        errors <- c(
          errors,
          sprintf(
            "[%s] is a date — operator '%s' is not valid. Use one of: %s",
            field,
            operator,
            paste(num_ops, collapse = ", ")
          )
        )
      }
      if (!grepl(
        "^'[0-9]{4}-[0-9]{2}-[0-9]{2}(\\s[0-9]{2}:[0-9]{2}(:[0-9]{2})?)?'$",
        value
      )) {
        errors <- c(
          errors,
          sprintf(
            "[%s] is a date — value '%s' should be a quoted date string, e.g. '2020-01-31'",
            field,
            value
          )
        )
      }

    } else if (val_type %in% time_validations) {
      if (!operator %in% num_ops) {
        errors <- c(
          errors,
          sprintf(
            "[%s] is a time — operator '%s' is not valid. Use one of: %s",
            field,
            operator,
            paste(num_ops, collapse = ", ")
          )
        )
      }
      if (!grepl("^'[0-9]{2}:[0-9]{2}(:[0-9]{2})?'$", value)) {
        errors <- c(
          errors,
          sprintf(
            "[%s] is a time — value '%s' should be a quoted time string, e.g. '14:30:00'",
            field,
            value
          )
        )
      }

    } else if (field_type %in% categorical_types) {
      if (!operator %in% cat_ops) {
        errors <- c(
          errors,
          sprintf(
            "[%s] is categorical — operator '%s' is not valid. Use one of: %s",
            field,
            operator,
            paste(cat_ops, collapse = ", ")
          )
        )
      }

      # Validate value is a known choice code
      choices_raw <- if (has_choices)
        dictionary[[col_choices]][row_i]
      else
        NA
      if (!is.na(choices_raw) && nchar(trimws(choices_raw)) > 0) {
        choice_codes <- trimws(gsub(",.+?(\\||$)", "", gsub(
          "^\\s*", "", strsplit(choices_raw, "\\|")[[1]]
        )))
        value_unquoted <- gsub("^'|'$", "", value)
        if (!value_unquoted %in% choice_codes) {
          errors <- c(
            errors,
            sprintf(
              "[%s] is categorical — '%s' is not a valid choice code. Valid codes: %s",
              field,
              value_unquoted,
              paste(choice_codes, collapse = ", ")
            )
          )
        }
      }

      if (!grepl("^'.*'$", value)) {
        errors <- c(errors,
                    sprintf(
                      "[%s] is categorical — value should be quoted, e.g. '1'",
                      field
                    ))
      }

    } else {
      # Plain text field
      if (!operator %in% text_ops) {
        errors <- c(
          errors,
          sprintf(
            "[%s] is a text field — operator '%s' is not valid. Use one of: %s",
            field,
            operator,
            paste(text_ops, collapse = ", ")
          )
        )
      }
      if (!grepl("^'.*'$", value)) {
        errors <- c(
          errors,
          sprintf(
            "[%s] is a text field — value should be quoted, e.g. 'some text'",
            field
          )
        )
      }
    }
  }

  if (length(errors) > 0) {
    return(list(
      valid = FALSE,
      message = paste(errors, collapse = "\n")
    ))
  }

  list(valid = TRUE, message = "Filter is valid.")
}



#' Test app for the redcap_read_shiny_module
#'
#' @rdname redcap_read_shiny_module
#'
#' @examples
#' \dontrun{
#' redcap_demo_app()
#' }
redcap_demo_app <- function() {
  ui <- shiny::fluidPage(
    m_redcap_readUI("data", url = NULL),
    DT::DTOutput("data"),
    shiny::tags$b("Code:"),
    shiny::verbatimTextOutput(outputId = "code")
  )
  server <- function(input, output, session) {
    data_val <- m_redcap_readServer(id = "data")

    output$data <- DT::renderDataTable({
      shiny::req(data_val$data)
      data_val$data()
    }, options = list(scrollX = TRUE, pageLength = 5), )
    output$code <- shiny::renderPrint({
      shiny::req(data_val$code)
      data_val$code()
    })
  }
  shiny::shinyApp(ui, server)
}


########
#### Current file: /Users/au301842/FreesearchR/R//regression_model.R 
########

#' Create a regression model programatically
#'
#' @param data data set
#' @param fun Name of function as character vector or function to use for model creation.
#' @param vars character vector of variables to include
#' @param outcome.str Name of outcome variable. Character vector.
#' @param auto.mode Make assumptions on function dependent on outcome data format. Overwrites other arguments.
#' @param formula.str Formula as string. Passed through 'glue::glue'. If given, 'outcome.str' and 'vars' are ignored. Optional.
#' @param args.list List of arguments passed to 'fun' with 'do.call'.
#' @param ... ignored for now
#'
#' @importFrom stats as.formula
#'
#' @return object of standard class for fun
#' @export
#' @rdname regression_model
#'
#' @examples
#' gtsummary::trial |>
#'   regression_model(outcome.str = "age")
#' gtsummary::trial |>
#'   regression_model(
#'     outcome.str = "age",
#'     auto.mode = FALSE,
#'     fun = "stats::lm",
#'     formula.str = "{outcome.str}~.",
#'     args.list = NULL
#'   )
#' gtsummary::trial |>
#'   default_parsing() |>
#'   regression_model(
#'     outcome.str = "trt",
#'     auto.mode = FALSE,
#'     fun = "stats::glm",
#'     args.list = list(family = binomial(link = "logit"))
#'   )
#' m <- mtcars |>
#'   default_parsing() |>
#'   regression_model(
#'     outcome.str = "mpg",
#'     auto.mode = FALSE,
#'     fun = "stats::lm",
#'     formula.str = "{outcome.str}~{paste(vars,collapse='+')}",
#'     args.list = NULL,
#'     vars = c("mpg", "cyl")
#'   )
#' broom::tidy(m)
regression_model <- function(data,
                             outcome.str = NULL,
                             auto.mode = FALSE,
                             formula.str = NULL,
                             args.list = NULL,
                             fun = NULL,
                             vars = NULL,
                             ...) {
  if (!is.null(formula.str)) {
    if (formula.str == "") {
      formula.str <- NULL
    }
  }

  ## This will handle if outcome is not in data for nicer shiny behavior
  if (isTRUE(!outcome.str %in% names(data))) {
    outcome.str <- names(data)[1]
    print("Outcome variable is not in data, first column is used")
  }

  if (!is.null(formula.str)) {
    formula.glue <- glue::glue(formula.str)
    outcome.str <- NULL
  } else {
    assertthat::assert_that(outcome.str %in% names(data),
      msg = "Outcome variable is not present in the provided dataset"
    )
    formula.glue <- glue::glue("{outcome.str}~{paste(vars,collapse='+')}")
  }

  if (is.null(vars)) {
    vars <- names(data)[!names(data) %in% outcome.str]
  } else if (!is.null(outcome.str)) {
    if (outcome.str %in% vars) {
      vars <- vars[!vars %in% outcome.str]
    }
    data <- data |> dplyr::select(dplyr::all_of(c(vars, outcome.str)))
  }

  # Formatting character variables as factor
  # Improvement should add a missing vector to format as NA
  data <- data |>
    purrr::map(\(.x){
      if (is.character(.x)) {
        suppressWarnings(REDCapCAST::as_factor(.x))
      } else {
        .x
      }
    }) |>
    dplyr::bind_cols(.name_repair = "unique_quiet")

  if (is.null(fun)) auto.mode <- TRUE

  if (isTRUE(auto.mode)) {
    if (is.numeric(data[[outcome.str]])) {
      fun <- "stats::lm"
    } else if (is.factor(data[[outcome.str]])) {
      if (length(levels(data[[outcome.str]])) == 2) {
        fun <- "stats::glm"
        args.list <- list(family = stats::binomial(link = "logit"))
      } else if (length(levels(data[[outcome.str]])) > 2) {
        fun <- "MASS::polr"
        args.list <- list(
          Hess = TRUE,
          method = "logistic"
        )
      } else {
        stop("The provided output variable only has one level")
      }
    } else {
      stop("Output variable should be either numeric or factor for auto.mode")
    }
  }

  assertthat::assert_that("character" %in% class(fun),
    msg = "Please provide the function as a character vector."
  )

  out <- do.call(
    getfun(fun),
    c(
      list(
        data = data,
        formula = as.formula(formula.glue)
      ),
      args.list
    )
  )

  # out <- REDCapCAST::set_attr(out,label = fun,attr = "fun.call")

  # Recreating the call
  # out$call <-  match.call(definition=eval(parse(text=fun)), call(fun, data = 'data',formula = as.formula(formula.str),args.list))

  return(out)
}

#' Create a regression model programatically
#'
#' @param data data set
#' @param fun Name of function as character vector or function to use for model creation.
#' @param vars character vector of variables to include
#' @param outcome.str Name of outcome variable. Character vector.
#' @param args.list List of arguments passed to 'fun' with 'do.call'.
#' @param ... ignored for now
#'
#' @importFrom stats as.formula
#' @rdname regression_model
#'
#' @return object of standard class for fun
#' @export
#'
#' @examples
#' \dontrun{
#' gtsummary::trial |>
#'   regression_model_uv(outcome.str = "age")
#' gtsummary::trial |>
#'   regression_model_uv(
#'     outcome.str = "age",
#'     fun = "stats::lm",
#'     args.list = NULL
#'   )
#' m <- gtsummary::trial |> regression_model_uv(
#'   outcome.str = "trt",
#'   fun = "stats::glm",
#'   args.list = list(family = stats::binomial(link = "logit"))
#' )
#' lapply(m, broom::tidy) |> dplyr::bind_rows()
#' }
regression_model_uv <- function(data,
                                outcome.str,
                                args.list = NULL,
                                fun = NULL,
                                vars = NULL,
                                ...) {
  ## This will handle if outcome is not in data for nicer shiny behavior
  if (!outcome.str %in% names(data)) {
    outcome.str <- names(data)[1]
    print("outcome is not in data, first column is used")
  }

  if (!is.null(vars)) {
    data <- data |>
      dplyr::select(dplyr::all_of(
        unique(c(outcome.str, vars))
      ))
  }

  if (is.null(args.list)) {
    args.list <- list()
  }

  if (is.null(fun)) {
    if (is.numeric(data[[outcome.str]])) {
      fun <- "stats::lm"
    } else if (is.factor(data[[outcome.str]])) {
      if (length(levels(data[[outcome.str]])) == 2) {
        fun <- "stats::glm"
        args.list <- list(family = stats::binomial(link = "logit"))
      } else if (length(levels(data[[outcome.str]])) > 2) {
        fun <- "MASS::polr"
        args.list <- list(
          Hess = TRUE,
          method = "logistic"
        )
      } else {
        stop("The provided output variable only has one level")
      }
    } else {
      stop("Output variable should be either numeric or factor for auto.mode")
    }
  }

  assertthat::assert_that("character" %in% class(fun),
    msg = "Please provide the function as a character vector."
  )

  out <- names(data)[!names(data) %in% outcome.str] |>
    purrr::map(\(.var){
      do.call(
        regression_model,
        c(
          list(
            data = data[match(c(outcome.str, .var), names(data))],
            outcome.str = outcome.str
          ),
          args.list
        )
      )
    })

  return(out)
}


### HELPERS


#' Implemented functions
#'
#' @description
#' Library of supported functions. The list name and "descr" element should be
#' unique for each element on list.
#'
#'
#' @returns list
#' @export
#'
#' @examples
#' supported_functions()
supported_functions <- function() {
  list(
    lm = list(
      descr = "Linear regression model",
      design = "cross-sectional",
      out.type = "continuous",
      fun = "stats::lm",
      args.list = NULL,
      formula.str = "{outcome.str}~{paste(vars,collapse='+')}",
      table.fun = "gtsummary::tbl_regression",
      table.args.list = list(exponentiate = FALSE)
    ),
    glm = list(
      descr = "Logistic regression model",
      design = "cross-sectional",
      out.type = "dichotomous",
      fun = "stats::glm",
      args.list = list(family = "binomial"),
      formula.str = "{outcome.str}~{paste(vars,collapse='+')}",
      table.fun = "gtsummary::tbl_regression",
      table.args.list = list()
    ),
    polr = list(
      descr = "Ordinal logistic regression model",
      design = "cross-sectional",
      out.type = c("categorical"),
      fun = "MASS::polr",
      args.list = list(
        Hess = TRUE,
        method = "logistic"
      ),
      formula.str = "{outcome.str}~{paste(vars,collapse='+')}",
      table.fun = "gtsummary::tbl_regression",
      table.args.list = list()
    )
  )
}


#' Get possible regression models
#'
#' @param data data
#'
#' @returns character vector
#' @export
#'
#' @examples
#' mtcars |>
#'   default_parsing() |>
#'   dplyr::pull("cyl") |>
#'   possible_functions(design = "cross-sectional")
#'
#' mtcars |>
#'   default_parsing() |>
#'   dplyr::select("cyl") |>
#'   possible_functions(design = "cross-sectional")
possible_functions <- function(data, design = c("cross-sectional")) {
  #
  # data <- if (is.reactive(data)) data() else data
  if (is.data.frame(data)) {
    data <- data[[1]]
  }

  design <- match.arg(design)
  type <- data_type(data)

  design_ls <- supported_functions() |>
    lapply(\(.x){
      if (design %in% .x$design) {
        .x
      }
    })

  if (type == "unknown") {
    out <- type
  } else {
    out <- design_ls |>
      lapply(\(.x){
        if (type %in% .x$out.type) {
          .x$descr
        }
      }) |>
      unlist()
  }
  unname(out)
}


#' Get the function options based on the selected function description
#'
#' @param data vector
#'
#' @returns list
#' @export
#'
#' @examples
#' mtcars |>
#'   default_parsing() |>
#'   dplyr::pull(mpg) |>
#'   possible_functions(design = "cross-sectional") |>
#'   (\(.x){
#'     .x[[1]]
#'   })() |>
#'   get_fun_options()
get_fun_options <- function(data) {
  descrs <- supported_functions() |>
    lapply(\(.x){
      .x$descr
    }) |>
    unlist()
  supported_functions() |>
    (\(.x){
      .x[match(data, descrs)]
    })()
}


#' Wrapper to create regression model based on supported models
#'
#' @description
#' Output is a concatenated list of model information and model
#'
#'
#' @param data data
#' @param outcome.str name of outcome variable
#' @param fun.descr Description of chosen function matching description in
#' "supported_functions()"
#' @param fun name of custom function. Default is NULL.
#' @param formula.str custom formula glue string. Default is NULL.
#' @param args.list custom character string to be converted using
#' argsstring2list() or list of arguments. Default is NULL.
#' @param ... ignored
#'
#' @returns list
#' @export
#' @rdname regression_model
#'
#' @examples
#' \dontrun{
#' gtsummary::trial |>
#'   regression_model(
#'     outcome.str = "age",
#'     fun = "stats::lm",
#'     formula.str = "{outcome.str}~.",
#'     args.list = NULL
#'   )
#' ls <- regression_model_list(data = default_parsing(mtcars), outcome.str = "cyl", fun.descr = "Ordinal logistic regression model")
#' summary(ls$model)
#' ls <- regression_model_list(data = default_parsing(mtcars), outcome.str = "mpg", fun.descr = "Linear regression model")
#'
#' ls <- regression_model_list(data = default_parsing(gtsummary::trial), outcome.str = "trt", fun.descr = "Logistic regression model")
#' tbl <- gtsummary::tbl_regression(ls$model, exponentiate = TRUE)
#' m <- gtsummary::trial |>
#'   default_parsing() |>
#'   regression_model(
#'     outcome.str = "trt",
#'     fun = "stats::glm",
#'     formula.str = "{outcome.str}~.",
#'     args.list = list(family = "binomial")
#'   )
#' tbl2 <- gtsummary::tbl_regression(m, exponentiate = TRUE)
#' broom::tidy(ls$model)
#' broom::tidy(m)
#' }
regression_model_list <- function(data,
                                  outcome.str,
                                  fun.descr,
                                  fun = NULL,
                                  formula.str = NULL,
                                  args.list = NULL,
                                  vars = NULL,
                                  ...) {
  options <- get_fun_options(fun.descr) |>
    (\(.x){
      .x[[1]]
    })()

  ## Custom, specific fun, args and formula options

  if (is.null(formula.str)) {
    formula.str.c <- options$formula.str
  } else {
    formula.str.c <- formula.str
  }

  if (is.null(fun)) {
    fun.c <- options$fun
  } else {
    fun.c <- fun
  }

  if (is.null(args.list)) {
    args.list.c <- options$args.list
  } else {
    args.list.c <- args.list
  }

  if (is.character(args.list.c)) args.list.c <- argsstring2list(args.list.c)

  ## Handling vars to print code

  if (is.null(vars)) {
    vars <- names(data)[!names(data) %in% outcome.str]
  } else {
    if (outcome.str %in% vars) {
      vars <- vars[!vars %in% outcome.str]
    }
  }

  parameters <- list(
    data = data,
    fun = fun.c,
    formula.str = glue::glue(formula.str.c),
    args.list = args.list.c
  )

  model <- do.call(
    regression_model,
    parameters
  )

  parameters_code <- Filter(
    length,
    modifyList(parameters, list(
      data = as.symbol("df"),
      formula.str = as.character(glue::glue(formula.str.c)),
      outcome.str = NULL
      # args.list = NULL,
    ))
  )

  ## The easiest solution was to simple paste as a string
  ## The rlang::call2 or rlang::expr functions would probably work as well
  # code <- glue::glue("FreesearchR::regression_model({parameters_print}, args.list=list({list2str(args.list.c)}))", .null = "NULL")
  code <- rlang::call2("regression_model", !!!parameters_code, .ns = "FreesearchR")

  list(
    options = options,
    model = model,
    code = expression_string(code)
  )
}

list2str <- function(data) {
  out <- purrr::imap(data, \(.x, .i){
    if (is.logical(.x)) {
      arg <- .x
    } else {
      arg <- glue::glue("'{.x}'")
    }
    glue::glue("{.i} = {arg}")
  }) |>
    unlist() |>
    paste(collapse = (", "))

  if (out == "") {
    return(NULL)
  } else {
    out
  }
}


#' @returns list
#' @export
#' @rdname regression_model
#'
#' @examples
#' \dontrun{
#' gtsummary::trial |>
#'   regression_model_uv(
#'     outcome.str = "trt",
#'     fun = "stats::glm",
#'     args.list = list(family = stats::binomial(link = "logit"))
#'   ) |>
#'   lapply(broom::tidy) |>
#'   dplyr::bind_rows()
#' ms <- regression_model_uv_list(data = default_parsing(mtcars), outcome.str = "mpg", fun.descr = "Linear regression model")
#' ms$code
#' ls <- regression_model_uv_list(data = default_parsing(mtcars), outcome.str = "am", fun.descr = "Logistic regression model")
#' ls$code
#' lapply(ms$model, broom::tidy) |> dplyr::bind_rows()
#' }
regression_model_uv_list <- function(data,
                                     outcome.str,
                                     fun.descr,
                                     fun = NULL,
                                     formula.str = NULL,
                                     args.list = NULL,
                                     vars = NULL,
                                     ...) {
  options <- get_fun_options(fun.descr) |>
    (\(.x){
      .x[[1]]
    })()

  ## Custom, specific fun, args and formula options

  if (is.null(formula.str)) {
    formula.str.c <- options$formula.str
  } else {
    formula.str.c <- formula.str
  }

  if (is.null(fun)) {
    fun.c <- options$fun
  } else {
    fun.c <- fun
  }

  if (is.null(args.list)) {
    args.list.c <- options$args.list
  } else {
    args.list.c <- args.list
  }

  if (is.character(args.list.c)) args.list.c <- argsstring2list(args.list.c)

  ## Handling vars to print code

  if (is.null(vars)) {
    vars <- names(data)[!names(data) %in% outcome.str]
  } else {
    if (outcome.str %in% vars) {
      vars <- vars[!vars %in% outcome.str]
    }
  }

  # assertthat::assert_that("character" %in% class(fun),
  #   msg = "Please provide the function as a character vector."
  # )

  # model <- do.call(
  #   regression_model,
  #   c(
  #     list(data = data),
  #     list(outcome.str = outcome.str),
  #     list(fun = fun.c),
  #     list(formula.str = formula.str.c),
  #     args.list.c
  #   )
  # )

  model <- vars |>
    lapply(\(.var){
      parameters <-
        list(
          fun = fun.c,
          data = data[c(outcome.str, .var)],
          formula.str = as.character(glue::glue(gsub("vars", ".var", formula.str.c))),
          args.list = args.list.c
        )

      out <- do.call(
        regression_model,
        parameters
      )

      ## This is the very long version
      ## Handles deeply nested glue string
      # code <- glue::glue("FreesearchR::regression_model(data=df,{list2str(modifyList(parameters,list(data=NULL,args.list=list2str(args.list.c))))})")
      code <- rlang::call2("regression_model", !!!modifyList(parameters, list(data = as.symbol("df"), args.list = args.list.c)), .ns = "FreesearchR")
      REDCapCAST::set_attr(out, code, "code")
    })

  code <- model |>
    lapply(\(.x)REDCapCAST::get_attr(.x, "code")) |>
    lapply(expression_string) |>
    pipe_string(collapse = ",\n") |>
    (\(.x){
      paste0("list(\n", .x, ")")
    })()


  list(
    options = options,
    model = model,
    code = code
  )
}


# regression_model(mtcars, fun = "stats::lm", formula.str = "mpg~cyl")


########
#### Current file: /Users/au301842/FreesearchR/R//regression_plot.R 
########

#' Regression coef plot from gtsummary. Slightly modified to pass on arguments
#'
#' @param x (`tbl_regression`, `tbl_uvregression`)\cr
#'   A 'tbl_regression' or 'tbl_uvregression' object
#' @param plot_ref (scalar `logical`)\cr
#'   plot reference values
#' @param remove_header_rows (scalar `logical`)\cr
#'   logical indicating whether to remove header rows
#'   for categorical variables. Default is `TRUE`
#' @param remove_reference_rows (scalar `logical`)\cr
#'   logical indicating whether to remove reference rows
#'   for categorical variables. Default is `FALSE`.
#' @param ... arguments passed to `ggstats::ggcoef_plot(...)`
#'
#' @returns ggplot object
#' @export
#'
#' @examples
#' \dontrun{
#' mod <- lm(mpg ~ ., default_parsing(mtcars))
#' p <- mod |>
#'   gtsummary::tbl_regression() |>
#'   plot(colour = "variable")
#' }
#'
plot.tbl_regression <- function(x,
                                plot_ref = TRUE,
                                remove_header_rows = TRUE,
                                remove_reference_rows = FALSE,
                                ...) {
  # check_dots_empty()
  gtsummary:::check_pkg_installed("ggstats")
  gtsummary:::check_not_missing(x)
  # gtsummary:::check_scalar_logical(remove_header_rows)
  # gtsummary:::check_scalar_logical(remove_reference_rows)

  df_coefs <- x$table_body

  if (isTRUE(remove_header_rows)) {
    df_coefs <- df_coefs |> dplyr::filter(!header_row %in% TRUE)
  }
  if (isTRUE(remove_reference_rows)) {
    df_coefs <- df_coefs |> dplyr::filter(!reference_row %in% TRUE)
  }

  # Removes redundant label
  df_coefs$label[df_coefs$row_type == "label"] <- ""
  # Add estimate value to reference level
  if (plot_ref == TRUE) {
    df_coefs[df_coefs$var_type %in% c("categorical", "dichotomous") & df_coefs$reference_row & !is.na(df_coefs$reference_row), "estimate"] <- if (x$inputs$exponentiate) 1 else 0
  }

  p <- df_coefs |>
    ggstats::ggcoef_plot(exponentiate = x$inputs$exponentiate, ...)

  if (x$inputs$exponentiate) {
    p <- symmetrical_scale_x_log10(p)
  }
  p
}


#' Wrapper to pivot gtsummary table data to long for plotting
#'
#' @param list a custom regression models list
#' @param model.names names of models to include
#'
#' @returns list
#' @export
#'
merge_long <- function(list, model.names) {
  l_subset <- list$tables[model.names]

  l_merged <- l_subset |> tbl_merge()

  df_body <- l_merged$table_body

  sel_list <- lapply(seq_along(l_subset), \(.i){
    endsWith(names(df_body), paste0("_", .i))
  }) |>
    setNames(names(l_subset))

  common <- !Reduce(`|`, sel_list)

  df_body_long <- sel_list |>
    purrr::imap(\(.l, .i){
      d <- dplyr::bind_cols(
        df_body[common],
        df_body[.l],
        model = .i
      )
      setNames(d, gsub("_[0-9]{,}$", "", names(d)))
    }) |>
    dplyr::bind_rows() |>
    dplyr::mutate(model = REDCapCAST::as_factor(model))

  l_merged$table_body <- df_body_long

  l_merged$inputs$exponentiate <- !identical(class(list$models$Multivariable$model), "lm")

  l_merged
}


#' Easily round log scale limits for nice plots
#'
#' @param data data
#' @param fun rounding function (floor/ceiling)
#' @param ... ignored
#'
#' @returns numeric vector
#' @export
#'
#' @examples
#' limit_log(-.1, floor)
#' limit_log(.1, ceiling)
#' limit_log(-2.1, ceiling)
#' limit_log(2.1, ceiling)
limit_log <- function(data, fun, ...) {
  fun(10^-floor(data) * 10^data) / 10^-floor(data)
}

#' Create summetric log ticks
#'
#' @param data numeric vector
#'
#' @returns numeric vector
#' @export
#'
#' @examples
#' c(sample(seq(.1, 1, .1), 3), sample(1:10, 3)) |> create_log_tics()
create_log_tics <- function(data) {
  sort(round(unique(c(1 / data, data, 1)), 2))
}

#' Ensure symmetrical plot around 1 on a logarithmic x scale for ratio plots
#'
#' @param plot ggplot2 plot
#' @param breaks breaks used and mirrored
#' @param ... ignored
#'
#' @returns ggplot2 object
#' @export
#'
symmetrical_scale_x_log10 <- function(plot, breaks = c(1, 2, 3, 5, 10), ...) {
  rx <- ggplot2::layer_scales(plot)$x$get_limits()

  x_min <- floor(10 * rx[1]) / 10
  x_max <- ceiling(10 * rx[2]) / 10

  rx_min <- limit_log(rx[1], floor)
  rx_max <- limit_log(rx[2], ceiling)

  max_abs_x <- max(abs(c(x_min, x_max)))

  ticks <- log10(breaks) + (ceiling(max_abs_x) - 1)

  plot + ggplot2::scale_x_log10(limits = c(rx_min, rx_max), breaks = create_log_tics(10^ticks[ticks <= max_abs_x]))
}


########
#### Current file: /Users/au301842/FreesearchR/R//regression_table.R 
########

#' Create table of regression model
#'
#' @param x regression model
#' @param args.list list of arguments passed to 'fun'.
#' @param fun function to use for table creation. Default is "gtsummary::tbl_regression".
#' @param ... passed to methods
#'
#' @return object of standard class for fun
#' @export
#' @name regression_table
#'
#' @examples
#' \dontrun{
#' tbl <- gtsummary::trial |>
#'   regression_model(
#'     outcome.str = "stage",
#'     fun = "MASS::polr"
#'   ) |>
#'   regression_table(args.list = list("exponentiate" = TRUE))
#' gtsummary::trial |>
#'   regression_model(
#'     outcome.str = "age",
#'     fun = "stats::lm",
#'     formula.str = "{outcome.str}~.",
#'     args.list = NULL
#'   ) |>
#'   regression_table() |>
#'   plot()
#' gtsummary::trial |>
#'   regression_model(
#'     outcome.str = "trt",
#'     fun = "stats::glm",
#'     args.list = list(family = binomial(link = "logit"))
#'   ) |>
#'   regression_table()
#' gtsummary::trial |>
#'   regression_model_uv(
#'     outcome.str = "trt",
#'     fun = "stats::glm",
#'     args.list = list(family = stats::binomial(link = "logit"))
#'   ) |>
#'   regression_table()
#' gtsummary::trial |>
#'   regression_model_uv(
#'     outcome.str = "stage",
#'     args.list = list(family = stats::binomial(link = "logit"))
#'   ) |>
#'   regression_table()
#' mtcars|>
#'  regression_model(
#'     outcome.str = "mpg",
#'     args.list = NULL)
#'   ) |>
#'   regression_table()
#'
#'
#' list(
#'   "Univariable" = regression_model_uv,
#'   "Multivariable" = regression_model
#' ) |>
#'   lapply(\(.fun){
#'     do.call(
#'       .fun,
#'       c(
#'         list(data = gtsummary::trial),
#'         list(outcome.str = "stage")
#'       )
#'     )
#'   }) |>
#'   purrr::map(regression_table) |>
#'   tbl_merge()
#' }
regression_table <- function(x, ...) {
  args <- list(...)

  if ("list" %in% class(x)) {
    x |>
      purrr::map(\(.m){
        regression_table_create(x = .m, args.list = args) |>
          gtsummary::add_n()
      }) |>
      gtsummary::tbl_stack()
  } else {
    regression_table_create(x, args.list = args)
  }
}

#' Create regression summary table
#'
#' @param x (list of) regression model
#' @param ... ignored for now
#' @param args.list args.list for the summary function
#' @param fun table summary function. Default is "gtsummary::tbl_regression"
#' @param theme summary table theme
#'
#' @returns gtsummary list object
#' @export
#'
regression_table_create <- function(x, ..., args.list = NULL, fun = "gtsummary::tbl_regression", theme = c("jama", "lancet", "nejm", "qjecon")) {
  # Stripping custom class
  class(x) <- class(x)[class(x) != "freesearchr_model"]

  theme <- match.arg(theme)

  if (any(c(length(class(x)) != 1, class(x) != "lm"))) {
    if (!"exponentiate" %in% names(args.list)) {
      args.list <- c(args.list, list(exponentiate = TRUE, p.values = TRUE))
    }
  }

  gtsummary::theme_gtsummary_journal(journal = theme)
  if (inherits(x, "polr")) {
    out <- do.call(getfun(fun), c(list(x = x), args.list))
    # out <- do.call(getfun(fun), c(list(x = x, tidy_fun = list(residual_type = "normal")), args.list))
    # out <- do.call(what = getfun(fun),
    #                args = c(
    #                  list(
    #                    x = x,
    #                    tidy_fun = list(
    #                      conf.int = TRUE,
    #                      conf.level = 0.95,
    #                      residual_type = "normal")),
    #                  args.list)
    # )
  } else {
    out <- do.call(getfun(fun), c(list(x = x), args.list))
  }

  out
}


#' A substitue to gtsummary::tbl_merge, that will use list names for the tab
#' spanner names.
#'
#' @param data gtsummary list object
#'
#' @return gt summary list object
#' @export
#'
tbl_merge <- function(data) {
  if (is.null(names(data))) {
    data |> gtsummary::tbl_merge()
  } else {
    data |> gtsummary::tbl_merge(tab_spanner = names(data))
  }
}



########
#### Current file: /Users/au301842/FreesearchR/R//regression-module.R 
########

### On rewriting this module
###
### This module (and the plotting module) should be rewritten to allow for
### dynamically defining variable-selection for model evaluation.
### The principle of having a library of supported functions is fine, but should
### be expanded.
###
###

# list(
#   lm = list(
#     descr = "Linear regression model",
#     design = "cross-sectional",
#     parameters=list(
#       fun = "stats::lm",
#       args.list = NULL
#     ),
#     variables = list(
#       outcome.str = list(
#         fun = "columnSelectInput",
#         multiple = FALSE,
#         label = "Select the dependent/outcome variable."
#       )
#     ),
#     out.type = "continuous",
#     formula.str = "{outcome.str}~{paste(vars,collapse='+')}",
#     table.fun = "gtsummary::tbl_regression",
#     table.args.list = list(exponentiate = FALSE)
#   ))
#
#   Regarding the regression model, it really should be the design selection,
#   that holds the input selection information, as this is what is deciding
#   the number and type of primary inputs.
#
#   Cross-sectional: outcome
#   MMRM: outcome, random effect (id, time)
#   Survival: time, status, strata(?)
#
#



regression_ui <- function(id, ...) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # title = "",
    bslib::nav_panel(
      title = i18n$t("Regression table"),
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          shiny::uiOutput(outputId = ns("data_info"), inline = TRUE),
          bslib::accordion(
            id = "acc_reg",
            open = "acc_reg",
            multiple = FALSE,
            bslib::accordion_panel(
              value = "acc_pan_reg",
              title = i18n$t("Regression"),
              icon = phosphoricons::ph("calculator"),
              # icon = bsicons::bs_icon("calculator"),
              shiny::uiOutput(outputId = ns("outcome_var")),
              # shiny::selectInput(
              #   inputId = "design",
              #   label = "Study design",
              #   selected = "no",
              #   inline = TRUE,
              #   choices = list(
              #     "Cross-sectional" = "cross-sectional"
              #   )
              # ),
              shiny::uiOutput(outputId = ns("regression_type")),
              # shiny::radioButtons(
              #   inputId = ns("all"),
              #   label = i18n$t("Specify covariables"),
              #   inline = TRUE,
              #   selected = 2,
              #   choiceNames = c(
              #     "Yes",
              #     "No"
              #   ),
              #   choiceValues = c(1, 2)
              # ),
              shiny::uiOutput(outputId = ns("all_vars")),
              shiny::conditionalPanel(
                condition = "input.all==1",
                shiny::uiOutput(outputId = ns("regression_vars")),
                shiny::helpText(i18n$t("If none are selected, all are included.")),
                shiny::tags$br(),
                ns = ns
              ),
              bslib::input_task_button(
                id = ns("load"),
                label = i18n$t("Analyse"),
                icon = phosphoricons::ph("math-operations"),
                # icon = bsicons::bs_icon("pencil"),
                label_busy = i18n$t("Working..."),
                icon_busy = fontawesome::fa_i("arrows-rotate",
                  class = "fa-spin",
                  "aria-hidden" = "true"
                ),
                type = "secondary",
                auto_reset = TRUE
              ),
              shiny::helpText(i18n$t("Press 'Analyse' to create the regression model and after changing parameters.")),
              shiny::tags$br(),
              shiny::uiOutput(outputId = ns("add_regression_p")),
              # shiny::tags$br(),
              # shiny::radioButtons(
              #   inputId = ns("tbl_theme"),
              #   label = "Show p-value",
              #   inline = TRUE,
              #   selected = "jama",
              #   choices = list(
              #     "JAMA" = "jama",
              #     "Lancet" = "lancet",
              #     "NEJM" = "nejm"
              #   )
              # ),
              shiny::tags$br()
            )
          )
        ),
        gt::gt_output(outputId = ns("table2"))
      )
    ),
    bslib::nav_panel(
      title = i18n$t("Coefficient plot"),
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          bslib::accordion(
            id = "acc_coef_plot",
            open = "acc_pan_coef_plot",
            multiple = FALSE,
            do.call(
              bslib::accordion_panel,
              c(
                list(
                  value = "acc_pan_coef_plot",
                  title = "Coefficients plot",
                  icon = phosphoricons::ph("chart-bar-horizontal"),
                  # icon = bsicons::bs_icon("bar-chart-steps"),
                  shiny::tags$br(),
                  shiny::uiOutput(outputId = ns("plot_model"))
                ),
                # plot_download_ui(ns("reg_plot_download"))
                shiny::tagList(
                  shinyWidgets::noUiSliderInput(
                    inputId = ns("plot_height"),
                    label = i18n$t("Plot height (mm)"),
                    min = 50,
                    max = 300,
                    value = 100,
                    step = 1,
                    format = shinyWidgets::wNumbFormat(decimals = 0),
                    color = datamods:::get_primary_color()
                  ),
                  shinyWidgets::noUiSliderInput(
                    inputId = ns("plot_width"),
                    label = i18n$t("Plot width (mm)"),
                    min = 50,
                    max = 300,
                    value = 100,
                    step = 1,
                    format = shinyWidgets::wNumbFormat(decimals = 0),
                    color = datamods:::get_primary_color()
                  ),
                  shiny::selectInput(
                    inputId = ns("plot_type"),
                    label = i18n$t("File format"),
                    choices = list(
                      "png",
                      "tiff",
                      "eps",
                      "pdf",
                      "jpeg",
                      "svg"
                    )
                  ),
                  shiny::br(),
                  # Button
                  shiny::downloadButton(
                    outputId = ns("download_plot"),
                    label = i18n$t("Download plot"),
                    icon = phosphoricons::ph("arrow-fat-down")
                    # icon = shiny::icon("download")
                  )
                )
              )
            )
          )
        ),
        shiny::plotOutput(outputId = ns("regression_plot"), height = "80vh")
      )
    ),
    bslib::nav_panel(
      title = i18n$t("Model checks"),
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          bslib::accordion(
            id = "acc_checks",
            open = "acc_pan_checks",
            multiple = FALSE,
            bslib::accordion_panel(
              value = "acc_pan_checks",
              title = "Checks",
              icon = phosphoricons::ph("checks"),
              # icon = bsicons::bs_icon("clipboard-check"),
              shiny::uiOutput(outputId = ns("plot_checks"))
            )
          )
        ),
        shiny::plotOutput(outputId = ns("check"), height = "90vh")
      )
    )
  )
}


regression_server <- function(id,
                              data,
                              ...) {
  shiny::moduleServer(
    id = id,
    module = function(input, output, session) {
      ns <- session$ns

      rv <- shiny::reactiveValues(
        data = NULL,
        plot = NULL,
        check = NULL,
        list = list()
      )

      data_r <- shiny::reactive({
        if (shiny::is.reactive(data)) {
          data()
        } else {
          data
        }
      })


      output$data_info <- shiny::renderUI({
        shiny::req(regression_vars())
        shiny::req(data_r())
        data_description(data_r()[regression_vars()])
      })

      ## Update on laguage change

      shiny::observe({
        bslib::accordion_panel_update(id = "acc_reg", target = "acc_pan_reg", title = i18n$t("Regression"))
        bslib::accordion_panel_update(id = "acc_coef_plot", target = "acc_pan_coef_plot", title = i18n$t("Coefficients plot"))
        bslib::accordion_panel_update(id = "acc_checks", target = "acc_pan_checks", title = i18n$t("Checks"))
      })

      output$all_vars <- shiny::renderUI(
        shiny::radioButtons(
          inputId = ns("all"),
          label = i18n$t("Specify covariables"),
          inline = TRUE,
          selected = 2,
          choiceNames = c(
            i18n$t("Yes"),
            i18n$t("No")
          ),
          choiceValues = c(1, 2)
        ),
      )

      output$add_regression_p <- shiny::renderUI(
        shiny::radioButtons(
        inputId = ns("add_regression_p"),
        label = i18n$t("Show p-value"),
        inline = TRUE,
        selected = "yes",
        choiceNames = c(
          i18n$t("Yes"),
          i18n$t("No")
        ),
        choiceValues = c("yes", "no")
      ))



      ##############################################################################
      #########
      #########  Input fields
      #########
      ##############################################################################

      ## Keep these "old" selection options as a simple alternative to the modification pane


      output$regression_vars <- shiny::renderUI({
        columnSelectInput(
          inputId = ns("regression_vars"),
          selected = NULL,
          label = "Covariables to include",
          data = data_r(),
          multiple = TRUE
        )
      })

      output$outcome_var <- shiny::renderUI({
        columnSelectInput(
          inputId = ns("outcome_var"),
          selected = NULL,
          label = i18n$t("Select outcome variable"),
          data = data_r(),
          multiple = FALSE
        )
      })

      output$regression_type <- shiny::renderUI({
        shiny::req(input$outcome_var)
        shiny::selectizeInput(
          inputId = ns("regression_type"),
          label = i18n$t("Choose regression analysis"),
          ## The below ifelse statement handles the case of loading a new dataset
          choices = possible_functions(
            data = dplyr::select(
              data_r(),
              ifelse(input$outcome_var %in% names(data_r()),
                input$outcome_var,
                names(data_r())[1]
              )
            ), design = "cross-sectional"
          ),
          multiple = FALSE
        )
      })

      output$factor_vars <- shiny::renderUI({
        shiny::selectizeInput(
          inputId = ns("factor_vars"),
          selected = colnames(data_r())[sapply(data_r(), is.factor)],
          label = i18n$t("Covariables to format as categorical"),
          choices = colnames(data_r()),
          multiple = TRUE
        )
      })

      ## Collected regression variables
      regression_vars <- shiny::reactive({
        if (is.null(input$regression_vars)) {
          out <- colnames(data_r())
        } else {
          out <- unique(c(input$regression_vars, input$outcome_var))
        }
        return(out)
      })

      output$strat_var <- shiny::renderUI({
        columnSelectInput(
          inputId = ns("strat_var"),
          selected = "none",
          label = i18n$t("Select variable to stratify baseline"),
          data = data_r(),
          col_subset = c(
            "none",
            names(data_r())[unlist(lapply(data_r(), data_type)) %in% c("dichotomous", "categorical", "ordinal")]
          )
        )
      })


      output$plot_model <- shiny::renderUI({
        shiny::req(rv$list$regression$tables)
        shiny::selectInput(
          inputId = ns("plot_model"),
          selected = 1,
          label = i18n$t("Select models to plot"),
          choices = names(rv$list$regression$tables),
          multiple = TRUE
        )
      })

      ##############################################################################
      #########
      #########  Regression models
      #########
      ##############################################################################

      shiny::observeEvent(
        input$load,
        {
          shiny::req(input$outcome_var)

          rv$list$regression$models <- NULL

          tryCatch(
            {
              ## Which models to create should be decided by input
              ## Could also include
              ##   imputed or
              ##   minimally adjusted
              model_lists <- list(
                "Univariable" = "regression_model_uv_list",
                "Multivariable" = "regression_model_list"
              ) |>
                lapply(\(.fun){
                  parameters <- list(
                    data = data_r()[regression_vars()],
                    outcome.str = input$outcome_var,
                    fun.descr = input$regression_type
                  )

                  do.call(
                    .fun,
                    parameters
                  )
                })

              rv$list$regression$params <- get_fun_options(input$regression_type) |>
                (\(.x){
                  .x[[1]]
                })()

              rv$list$regression$models <- model_lists
            },
            error = function(err) {
              showNotification(paste(i18n$t("Creating regression models failed with the following error:"), err), type = "error")
            }
          )
        }
      )



      shiny::observeEvent(
        list(
          data_r(),
          regression_vars()
        ),
        {
          rv$list$regression$tables <- NULL
        }
      )

      ##############################################################################
      #########
      #########  Regression table
      #########
      ##############################################################################

      ### Creating the regression table
      shiny::observeEvent(
        input$load,
        {
          shiny::req(rv$list$regression$models)
          ## To avoid plotting old models on fail/error
          rv$list$regression$tables <- NULL

          tryCatch(
            {
              parameters <- list(
                p.values = input$add_regression_p == "no"
              )

              out <- lapply(rv$list$regression$models, \(.x){
                .x$model
              }) |>
                purrr::map(\(.x){
                  do.call(
                    regression_table,
                    append_list(.x, parameters, "x")
                  )
                })

              rv$list$regression$models |>
                purrr::imap(\(.x, .i){
                  rv$list$regression$models[[.i]][["code_table"]] <- paste(
                    .x$code,
                    expression_string(rlang::call2(.fn = "regression_table", !!!parameters, .ns = "FreesearchR"), assign.str = NULL),
                    sep = "|>\n"
                  )
                })

              rv$list$regression$tables <- out
              rv$list$input <- input
            },
            warning = function(warn) {
              showNotification(paste0(warn), type = "warning")
            },
            error = function(err) {
              showNotification(paste(i18n$t("Creating a regression table failed with the following error:"), err), type = "error")
            }
          )
        }
      )

      ## Consider creating merged table with theming and then passing object
      ## to render.

      output$table2 <- gt::render_gt({
        ## Print checks if a regression table is present
        if (!is.null(rv$list$regression$tables)) {
          # gtsummary::theme_gtsummary_journal(journal = "jama")
          merged <- rv$list$regression$tables |>
            tbl_merge()

          if (input$add_regression_p == "no") {
            merged <- merged |>
              gtsummary::modify_column_hide(column = dplyr::starts_with("p.value"))
          }

          out <- merged |>
            gtsummary::as_gt() |>
            gt::tab_header(gt::md(glue::glue("**Table 2: {rv$list$regression$params$descr}**")))

          # rv$list$regression$table_merged <- out

          out
        } else {
          return(NULL)
        }
      })

      ##############################################################################
      #########
      #########  Coefficients plot
      #########
      ##############################################################################

      shiny::observeEvent(list(
        input$plot_model,
        rv$list$regression
      ), {
        shiny::req(input$plot_model)

        tryCatch(
          {
            p <- merge_long(
              rv$list$regression,
              sort_by(
                input$plot_model,
                c("Univariable", "Minimal", "Multivariable"),
                na.rm = TRUE
              )
            ) |>
              (\(.x){
                if (length(input$plot_model) > 1) {
                  plot.tbl_regression(
                    x = .x,
                    colour = "model",
                    dodged = TRUE
                  ) +
                    ggplot2::theme(legend.position = "bottom") +
                    ggplot2::guides(color = ggplot2::guide_legend(reverse = TRUE))
                } else {
                  plot.tbl_regression(
                    x = .x,
                    colour = "variable"
                  ) +
                    ggplot2::theme(legend.position = "none")
                }
              })()

            rv$plot <- p +
              ggplot2::scale_y_discrete(labels = scales::label_wrap(15)) +
              gg_theme_shiny()
          },
          error = function(err) {
            showNotification(paste0(err), type = "error")
          }
        )
      })


      output$regression_plot <- shiny::renderPlot(
        {
          shiny::req(input$plot_model)

          rv$plot
        },
        alt = "Regression coefficient plot"
      )

      # plot_download_server(
      #   id = ns("reg_plot_download"),
      #   data = shiny::reactive(rv$plot)
      # )

      output$download_plot <- shiny::downloadHandler(
        filename = paste0("regression_plot.", input$plot_type),
        content = function(file) {
          shiny::withProgress(message = i18n$t("Saving the plot. Hold on for a moment.."), {
            ggplot2::ggsave(
              filename = file,
              plot = rv$plot,
              width = input$plot_width,
              height = input$plot_height,
              dpi = 300,
              units = "mm", scale = 2
            )
          })
        }
      )

      ##############################################################################
      #########
      #########  Model checks
      #########
      ##############################################################################

      shiny::observeEvent(
        list(
          rv$list$regression$models
        ),
        {
          shiny::req(rv$list$regression$models)
          tryCatch(
            {
              rv$check <- lapply(rv$list$regression$models, \(.x){
                .x$model
              }) |>
                purrr::pluck("Multivariable") |>
                performance::check_model()
            },
            # warning = function(warn) {
            #   showNotification(paste0(warn), type = "warning")
            # },
            error = function(err) {
              showNotification(paste(i18n$t("Running model assumptions checks failed with the following error:"), err), type = "error")
            }
          )
        }
      )

      rv$check_plot <- shiny::reactive(plot(rv$check))

      output$plot_checks <- shiny::renderUI({
        shiny::req(rv$list$regression$models)
        shiny::req(rv$check_plot)

        ## Implement correct plotting
        names <- sapply(rv$check_plot(), \(.i){
          # .i$labels$title
          get_ggplot_label(.i, "title")
        })

        vectorSelectInput(
          inputId = ns("plot_checks"),
          selected = 1,
          label = i18n$t("Select checks to plot"),
          choices = names,
          multiple = TRUE
        )
      })

      output$check <- shiny::renderPlot(
        {
          shiny::req(rv$check_plot)
          shiny::req(input$plot_checks)

          ## Print checks if a regression table is present
          if (!is.null(rv$list$regression$tables)) {
            p <- rv$check_plot() +
              # patchwork::wrap_plots() +
              patchwork::plot_annotation(title = i18n$t("Multivariable regression model checks"))


            layout <- sapply(seq_len(length(p)), \(.x){
              patchwork::area(.x, 1)
            })

            p_list <- p + patchwork::plot_layout(design = Reduce(c, layout))

            index <- match(
              input$plot_checks,
              sapply(rv$check_plot(), \(.i){
                get_ggplot_label(.i, "title")
              })
            )

            ls <- list()

            for (i in index) {
              p <- p_list[[i]] +
                ggplot2::theme(
                  axis.text = ggplot2::element_text(size = 10),
                  axis.title = ggplot2::element_text(size = 12),
                  legend.text = ggplot2::element_text(size = 12),
                  plot.subtitle = ggplot2::element_text(size = 12),
                  plot.title = ggplot2::element_text(size = 18)
                )
              ls <- c(ls, list(p))
            }

            tryCatch(
              {
                out <- patchwork::wrap_plots(ls, ncol = if (length(ls) == 1) 1 else 2)
              },
              error = function(err) {
                showNotification(err, type = "error")
              }
            )

            out
          } else {
            return(NULL)
          }
        },
        alt = "Assumptions testing of the multivariable regression model"
      )

      ##############################################################################
      #########
      #########  Output
      #########
      ##############################################################################

      return(shiny::reactive({
        rv$list
      }))
    }
  )
}


########
#### Current file: /Users/au301842/FreesearchR/R//report.R 
########

#' Split vector by an index and embed addition
#'
#' @param data vector
#' @param index split index
#' @param add addition
#'
#' @return vector
#' @export
#'
index_embed <- function(data, index, add = NULL) {
  start <- seq_len(index)
  end <- seq_along(data)[-start]
  c(
    data[start],
    add,
    data[end]
  )
}

#' Specify format arguments to include in qmd header/frontmatter
#'
#' @param data vector
#' @param fileformat format to include
#'
#' @return vector
#' @export
#'
specify_qmd_format <- function(data, fileformat = c("docx", "odt", "pdf", "all")) {
  fileformat <- match.arg(fileformat)
  args_list <- default_format_arguments() |> purrr::imap(format_writer)

  if (fileformat == "all") {
    out <- data |> index_embed(index = 4, add = Reduce(c, args_list))
  } else {
    out <- data |> index_embed(index = 4, add = args_list[[fileformat]])
  }
  out
}

#' Merges list of named arguments for qmd header generation
#'
#' @param data vector
#' @param name name
#'
#' @return vector
#' @export
#'
format_writer <- function(data, name) {
  if (data == "default") {
    glue::glue("  {name}: {data}")
  } else {
    warning("Not implemented")
  }
}

#' Defaults qmd formats
#'
#' @return list
#' @export
#'
default_format_arguments <- function() {
  list(
    docx = list("default"),
    odt = list("default"),
    pdf = list("default")
  )
}

#' Wrapper to modify quarto file to render specific formats
#'
#' @param file filename
#' @param format desired output
#'
#' @return none
#' @export
#'
modify_qmd <- function(file, format) {
  readLines(file) |>
    specify_qmd_format(fileformat = "all") |>
    writeLines(paste0(tools::file_path_sans_ext(file), "_format.", tools::file_ext(file)))
}



########
#### Current file: /Users/au301842/FreesearchR/R//separate_string.R 
########

#' String split module based on tidyr::separate_
#'
#' @param id id
#'
#' @returns A shiny ui module
#' @export
#'
#' @name split-string
#'
string_split_ui <- function(id) {
  ns <- NS(id)
  tagList(
    shiny::fluidRow(
      # shiny::textOutput(outputId = ns("no_splits")),
      column(
        width = 4,
        shiny::uiOutput(outputId = ns("variable"))
      ),
      column(
        width = 4,
        shiny::uiOutput(outputId = ns("delim"))
      ),
      column(
        width = 4,
        shiny::uiOutput(outputId = ns("direction"))
      ) # ,
      # column(
      #   width = 3,
      #   actionButton(
      #     inputId = ns("split"),
      #     label = tagList(phosphoricons::ph("scissors"), i18n$t("Split the variable")),
      #     class = "btn-outline-primary float-end"
      #   )
      # )
    ),
    shiny::fluidRow(
      column(
        width = 4,
        shiny::h4(i18n$t("Original data")),
        toastui::datagridOutput2(outputId = ns("orig_data"))
        # DT::DTOutput(outputId = ns("orig_data_3"))
        # This doesn't render...
        # toastui::datagridOutput2(outputId = ns("orig_data_2"))
      ),
      column(
        width = 8,
        shiny::h4(i18n$t("Preview of result")),
        toastui::datagridOutput2(outputId = ns("new_data"))
      )
    ),
    actionButton(
      inputId = ns("create"),
      label = tagList(
        phosphoricons::ph("pencil", weight = "bold"),
        i18n$t("Apply split")
      ),
      class = "btn-outline-primary float-end"
    ),
    tags$div(class = "clearfix")
  )
}


#' @param data_r reactive data
#'
#' @returns shiny module server
#' @export
#'
#' @name split-string
#'
string_split_server <- function(id, data_r = reactive(NULL)) {
  moduleServer(
    id,
    function(input, output, session) {
      rv <- reactiveValues(data = NULL, target = NULL, temp = NULL, out = NULL)

      ns <- session$ns

      # output$no_splits <- shiny::renderText({
      #   req({
      #     data_r()
      #   })
      #
      #   if (any(is_splittable(data_r()))) {
      #     i18n$t("No character variables with accepted delimiters detected.")
      #   }
      # })

      shiny::observe({
        req(data_r())

        # if (any(is_splittable(data_r()))) {
        data <- data_r()
        rv$data <- data

        vars_num <- vapply(
          data,
          \(.x) {
            is_splittable(.x)
          },
          logical(1)
        )
        vars_num <- names(vars_num)[vars_num]

        req(length(vars_num) > 0)

        output$variable <- shiny::renderUI(
          columnSelectInput(
            inputId = ns("variable"),
            data = data,
            label = i18n$t("Variable to split:"),
            width = "100%",
            col_subset = vars_num,
            selected = if (isTruthy(input$variable)) {
              input$variable
            } else {
              vars_num[1]
            }
          )
        )
        # }
        # shinyWidgets::updateVirtualSelect(
        #   inputId = "variable",
        #   choices = vars_num,
        #   selected = if (isTruthy(input$variable)) input$variable else vars_num[1]
        # )
      })

      output$delim <- shiny::renderUI({
        req(rv$data)
        req(input$variable)
        req(input$variable %in% names(rv$data))
        # req({
        #   any(apply(data_r(),2,is_splittable))
        # })
        # if (any(is_splittable(data_r()))) {
        data <- rv$data |>
          dplyr::select(tidyselect::all_of(input$variable))

        delimiters <- Reduce(c, unique(sapply(data[[1]], detect_delimiter)))

        # shiny::textInput(inputId = ns("delim"), label = i18n$t("Text or character to split string by"))
        shiny::selectInput(
          inputId = ns("delim"),
          label = i18n$t("Select delimiter"),
          choices = setNames(
            delimiters,
            glue::glue("'{delimiters}'")
          ),
          selected = 1
        )
        # }
      })

      output$direction <- shiny::renderUI({
        # req({
        #   rv$data
        # })

        # if (any(is_splittable(data_r()))) {
        vectorSelectInput(
          inputId = ns("direction"),
          label = i18n$t("Direction:"),
          choices = setNames(
            c(
              "wide",
              "long"
            ),
            c(
              i18n$t("Split string to multiple columns. Keep number of rows."),
              i18n$t(
                "Split string to multiple observations (rows) in the same column. Also ads id and instance columns"
              )
            )
          ),
          selected = "wide",
          width = "100%"
        )
        # }
      })

      observeEvent(
        list(
          input$variable,
          input$delim,
          input$direction
        ),
        {
          req(rv$data)
          req(input$variable)
          req(input$delim)
          req(input$direction)

          data <- rv$data |>
            dplyr::select(tidyselect::all_of(input$variable))

          rv$temp <- separate_string(
            data = data,
            col = input$variable,
            delim = input$delim,
            direction = input$direction
          )
        }
      )

      # shiny::observeEvent(input$split, {
      #   show_data(rv$temp, title = i18n$t("Browse data preview"), type = "modal")
      # })

      ## Toastui would not render the original data, so the solution was to go
      ## with native table rendering, which works, but doesn't please the eye

      # output$orig_data <- shiny::renderTable({
      #   req(data_r())
      #   req(input$variable)
      #   data <- data_r() |>
      #     dplyr::select(tidyselect::all_of(input$variable))
      #   head(data, 10)
      # })

      output$orig_data <- toastui::renderDatagrid2({
        req(data_r())
        req(input$variable)

        req(hasName(rv$data, input$variable))

        data <- data_r() |>
          dplyr::select(tidyselect::all_of(input$variable)) |>
          head(30) |>
          dplyr::mutate(row = dplyr::row_number()) |>
          dplyr::select(row, tidyselect::everything())

        toastui::datagrid(
          data = data,
          rowHeight = 40,
          colwidths = "guess",
          theme = "default",
          bodyHeight = "auto",
          pagination = 10
        )
      })

      output$new_data <- toastui::renderDatagrid2({
        shiny::req(rv$temp)
        data <- rv$temp
        toastui::datagrid(
          data = head(data, 30),
          rowHeight = 40,
          colwidths = "guess",
          theme = "default",
          bodyHeight = "auto",
          pagination = 10
        )
      })

      data_split_r <- reactive({
        req(rv$temp)

        data <- rv$data

        parameters <- list(
          col = input$variable,
          delim = input$delim,
          direction = input$direction
        )

        out <- tryCatch({
          rlang::exec(
            separate_string,
            !!!modifyList(
              parameters,
              list(
                data = data
              )
            )
          )
        })

        # separate_string(
        #   data = data,
        #
        # )

        code <- rlang::call2(
          "separate_string",
          !!!parameters,
          .ns = "FreesearchR"
        )
        attr(out, "code") <- code
        out
      })

      data_returned_r <- observeEvent(input$create, {
        rv$out <- data_split_r()
      })

      return(reactive(rv$out))
    }
  )
}


#' @param title Modal title
#' @param easyClose easyClose
#' @param size size
#' @param footer footer
#'
#' @returns shiny modal
#' @export
#'
#' @name split-string
modal_string_split <- function(
  id,
  title = i18n$t("Split character string"),
  easyClose = TRUE,
  size = "xl",
  footer = NULL
) {
  ns <- NS(id)
  showModal(modalDialog(
    title = tagList(title, datamods:::button_close_modal()),
    string_split_ui(id),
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


### Helpers

#' Separate string wide or long
#'
#' @param data data
#' @param col column
#' @param delim delimiter
#' @param direction target direction
#'
#' @returns data.frame
#' @export
#'
separate_string <- function(data, col, delim, direction = c("wide", "long")) {
  direction <- match.arg(direction)

  if (direction == "long") {
    out <- data |>
      dplyr::mutate(id_str_split = dplyr::row_number()) |>
      dplyr::group_by_at("id_str_split") |>
      tidyr::separate_longer_delim(
        cols = tidyselect::all_of(col),
        delim = delim
      ) |>
      dplyr::mutate(instance_str_split = dplyr::row_number()) |>
      # add_instance(by="id")
      dplyr::ungroup() |>
      dplyr::mutate(dplyr::across(tidyselect::matches(col), trimws))
  } else if (direction == "wide") {
    ## Experiment of wide to long

    out <- data |>
      tidyr::separate_wider_delim(
        cols = tidyselect::all_of(col),
        delim = delim,
        names_sep = "_",
        too_few = "align_start"
      ) |>
      dplyr::mutate(dplyr::across(tidyselect::starts_with(col), trimws))
  }

  out
}


#' Detect delimiters in string based on allowed delimiters
#'
#' @description
#' Accepts any repeat of delimiters and includes surrounding whitespace
#'
#'
#' @param text character vector
#' @param delimiters allowed delimiters
#'
#' @returns character vector
#' @export
#'
#' @examples
#' sapply(c("Walk - run", "Sel__Re", "what;now"), detect_delimiter)
detect_delimiter <- function(data, delimiters = c("_", "-", ";", "\n", ",")) {
  # Create patterns for each delimiter with potential surrounding whitespace
  patterns <- paste0("\\s*\\", delimiters, "+\\s*")

  # Check each pattern
  out <- sapply(patterns, \(.x) {
    if (grepl(.x, data)) {
      # Extract the actual matched delimiter with whitespace
      regmatches(data, regexpr(.x, data))
    }
  })

  Reduce(c, out)
}


#' Determine if any variable in data frame character and contains recognized delimiters
#'
#' @param data vector or data.frame
#'
#' @returns logical
#' @export
#'
#' @examples
#' any(apply(mtcars, 2, is_splittable))
#' is_splittable(mtcars)
#' data.frame(id=1:6,dt=readr::parse_datetime(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20"))) |> is_splittable()
is_splittable <- function(data) {
  if (is.data.frame(data)) {
    return(sapply(data, is_splittable))
  }
  if (is.character(data)) {
    if (length(Reduce(c, unique(sapply(data, detect_delimiter)))) > 0) {
      TRUE
    } else {
      FALSE
    }
  } else {
    FALSE
  }
}

# mtcars |> simple_dt()
simple_dt <- function(data, ...) {
  headerCallbackRemoveHeaderFooter <- c(
    "function(thead, data, start, end, display){",
    "  $('th', thead).css('display', 'none');",
    "}"
  )

  DT::datatable(
    data,
    options = list(
      dom = "t",
      ordering = FALSE,
      paging = FALSE,
      searching = FALSE,
      # headerCallback = DT::JS(headerCallbackRemoveHeaderFooter),
      columnDefs = list(
        list(
          targets = 1,
          render = DT::JS(
            "function(data, type, row, meta) {",
            "return type === 'display' && data.length > 10 ?",
            "'<span title=\"' + data + '\">' + data.substr(0, 10) + '...</span>' : data;",
            "}"
          )
        )
      )
    ),
    selection = 'none',
    callback = DT::JS(
      "$('table.dataTable.no-footer').css('border-bottom', 'none');"
    ),
    class = 'row-border',
    escape = FALSE,
    rownames = FALSE,
    # width = 500,
    filter = "none"
  )
}


########
#### Current file: /Users/au301842/FreesearchR/R//syntax_highlight.R 
########

## Inpiration:
##
## https://stackoverflow.com/questions/47445260/how-to-enable-syntax-highlighting-in-r-shiny-app-with-htmloutput

prismCodeBlock <- function(code) {
  tagList(
    HTML(html_code_wrap(code)),
    tags$script("Prism.highlightAll()")
  )
}

prismDependencies <- tags$head(
  tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/prism/1.8.4/prism.min.js"),
  tags$link(
    rel = "stylesheet", type = "text/css",
    href = "https://cdnjs.cloudflare.com/ajax/libs/prism/1.8.4/themes/prism.min.css"
  ),
  tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/prism/1.8.4/components/prism-r.min.js"),
  tags$link(
    rel = "stylesheet",
    href = "https://cdnjs.cloudflare.com/ajax/libs/prism/1.29.0/plugins/toolbar/prism-toolbar.min.css"
  ),
  tags$script(
    src = "https://cdnjs.cloudflare.com/ajax/libs/prism/1.29.0/plugins/toolbar/prism-toolbar.min.js"
  ),
  tags$script(
    src = "https://cdnjs.cloudflare.com/ajax/libs/prism/1.29.0/plugins/copy-to-clipboard/prism-copy-to-clipboard.min.js"
  )
)


html_code_wrap <- function(string, lang = "r") {
  glue::glue("<pre><code class='language-{lang}'>{string}
  </code></pre>")
}


########
#### Current file: /Users/au301842/FreesearchR/R//table-download-module.R 
########

table_download_ui <- function(id, title = "Table", ...) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h4(title),
    shiny::helpText(i18n$t("Choose your favourite output file format for further work, and download, when the analyses are done.")),
    shiny::br(),
    shiny::br(),
    shiny::selectInput(
      inputId = ns("output_format"),
      label = "Output format",
      selected = NULL,
      choices = list(
        "MS Word" = "docx",
        "Compatible (rtf)" = "rtf"
      )
    ),
    shiny::br(),
    shiny::uiOutput(ns("download_button_container")),
    # shiny::downloadButton(
    #   outputId = ns("act_table"),
    #   label = "Download table",
    #   icon = shiny::icon("download")
    # ),
    shiny::br()
  )
}

table_download_server <- function(id, data, file_name = "table", ...) {
  shiny::moduleServer(
    id = id,
    module = function(input, output, session) {
      ns <- session$ns

      output$download_button_container <- shiny::renderUI({
        # Check if data exists and is valid
        if (!is.null(data()) && (inherits(data(), "gt_tbl") || inherits(data(), "gtsummary"))) {
          shiny::downloadButton(
            outputId = ns("act_table"),
            label = i18n$t("Download table"),
            icon = phosphoricons::ph("arrow-fat-down")
            # icon = shiny::icon("download")
          )
        } else {
          # Return NULL to show nothing
          NULL
        }
      })


      output$act_table <- shiny::downloadHandler(
        filename = function() {
          paste0("report.", input$output_format)
        },
        content = function(file) {
          shiny::req(data())
          type <- input$output_format
          table <- data()

          shiny::withProgress(message = i18n$t("Generating the report. Hold on for a moment.."), {
            tryCatch(
              {

                if (inherits(table, "gtsummary")) {
                  table <- gtsummary::as_gt(table)
                }
                out <- gt::gtsave(
                  data = table,
                  filename = file # Save to the file path provided by downloadHandler
                )
                # This only works locally and was disabled
                # if (type == "docx") {
                #   out |> doconv::docx_update()
                # } else {
                #   out
                # }

                out
              },
              error = function(err) {
                shiny::showNotification(paste0(i18n$t("Error: "), err), type = "error")
              }
            )
          })
        }
      )
    }
  )
}


# In your UI
table_download_demo <- function() {
  ui <- fluidPage(
    table_download_ui(id = "my_table", title = "Download Results")
  )

  # In your server
  server <- function(input, output, session) {
    # Your data as a reactive
    my_table_data <- reactive({
      # This should return a gt or gtsummary table
      mtcars |>
        gt::gt() |>
        gt::tab_header("My Table")
    })

    # Call the module server - THIS IS CRITICAL
    table_download_server(
      id = "my_table", # Must match the UI id
      data = my_table_data # Pass the reactive (without parentheses)
    )
  }
  shiny::shinyApp(ui, server)
}

# table_download_demo()


########
#### Current file: /Users/au301842/FreesearchR/R//theme.R 
########

#' Custom theme based on unity
#'
#' @param ... everything passed on to bslib::bs_theme()
#'
#' @returns theme list
#' @export
#'
#' @examples
#' if (interactive()) {
#' bs_theme_preview(FreesearchR_theme)
#' }
#'
FreesearchR_theme <- function(...,
                         version = 5,
                         primary = FreesearchR_colors("primary"),
                         secondary = FreesearchR_colors("secondary"),
                         bootswatch = "united",
                         base_font = bslib::font_google("Montserrat"),
                         # base_font = bslib::font_face(
                         #   family = "Montserrat",
                         #   src = "url('/fonts/Montserrat-VariableFont_wght.ttf') format('truetype')"
                         # ),
                         # base_font = bslib::font_face(
                         #   family = "Montserrat",
                         #   src = list(
                         #     file = c(
                         #       "fonts/montserrat/regular.ttf",
                         #       # "fonts/montserrat/italic.ttf",
                         #       "fonts/montserrat/bold.ttf"
                         #       # "fonts/montserrat/bolditalic.ttf"
                         #     )
                         #   ),
                         #   weight = c(400, 700)
                         # ),
                         heading_font = bslib::font_google("Public Sans", wght = "700"),
                         # heading_font = bslib::font_face(
                         #   family = "PublicSans",
                         #   src = "url('/fonts/PublicSans-VariableFont_wght.ttf') format('truetype')"
                         # ),
                         # heading_font = bslib::font_face(
                         #   family = "PublicSans",
                         #   src = list(
                         #     file = c(
                         #       "fonts/publicsans/regular.ttf",
                         #       # "fonts/montserrat/italic.ttf",
                         #       "fonts/publicsans/bold.ttf"
                         #       # "fonts/montserrat/bolditalic.ttf"
                         #     )
                         #   ),
                         #   weight = c(400, 700)
                         # ),
                         code_font = bslib::font_google("Open Sans"),
                         # code_font = bslib::font_face(
                         #   family = "OpenSans",
                         #   src = "url('/fonts/OpenSans-VariableFont_wght.ttf') format('truetype')"
                         # ),
                         # code_font = bslib::font_face(
                         #   family = "OpenSans",
                         #   src = list(
                         #     file = c(
                         #       "fonts/opensans/regular.ttf",
                         #       # "fonts/montserrat/italic.ttf",
                         #       "fonts/opensans/bold.ttf"
                         #       # "fonts/montserrat/bolditalic.ttf"
                         #     )
                         #   ),
                         #   weight = c(400, 700)
                         # ),
                         success = FreesearchR_colors("success"),
                         info = FreesearchR_colors("info"),
                         warning = FreesearchR_colors("warning"),
                         danger = FreesearchR_colors("danger")
                         # fg = "#000",
                         # bg="#fff",
                         # base_font = bslib::font_google("Alice"),
                         # heading_font = bslib::font_google("Jost", wght = "800"),
                         # heading_font = bslib::font_google("Noto Serif"),
                         # heading_font = bslib::font_google("Alice"),
) {
  bslib::bs_theme(
    ...,
    "navbar-bg" = primary,
    version = version,
    primary = primary,
    secondary = secondary,
    bootswatch = bootswatch,
    base_font = base_font,
    heading_font = heading_font,
    code_font = code_font,
    success=success,
    info=info,
    warning=warning,
    danger=danger
  )
}




FreesearchR_colors <- function(choose = NULL) {
  out <- c(
    primary = "#1E4A8F",
    secondary = "#FF6F61",
    success = "#00C896",
    warning = "#FFB100",
    danger = "#CC2E25",
    extra = "#8A4FFF",
    info = "#11A0EC",
    bg = "#FFFFFF",
    dark = "#2D2D42",
    fg = "#000000"
  )
  if (!is.null(choose)) {
    unname(out[choose])
  } else {
    out
  }
}

#' Use the FreesearchR colors
#'
#' @param n number of colors
#'
#' @returns character vector
#' @export
#'
#' @examples
#' FreesearchR_palette(n=7)
FreesearchR_palette <- function(n){
  rep_len(FreesearchR_colors(),n)
}



#' GGplot default theme for plotting in Shiny
#'
#' @param data ggplot object
#'
#' @returns ggplot object
#' @export
#'
gg_theme_shiny <- function() {
  ggplot2::theme(
    axis.title = ggplot2::element_text(size = 18),
    axis.text = ggplot2::element_text(size = 14),
    strip.text = ggplot2::element_text(size = 14),
    legend.title = ggplot2::element_text(size = 18),
    legend.text = ggplot2::element_text(size = 14),
    plot.title = ggplot2::element_text(size = 24),
    plot.subtitle = ggplot2::element_text(size = 18)
  )
}


#' GGplot default theme for plotting export objects
#'
#' @param data ggplot object
#'
#' @returns ggplot object
#' @export
#'
gg_theme_export <- function() {
  ggplot2::theme(
    axis.title = ggplot2::element_text(size = 18),
    axis.text.x = ggplot2::element_text(size = 14),
    legend.title = ggplot2::element_text(size = 18),
    legend.text = ggplot2::element_text(size = 14),
    plot.title = ggplot2::element_text(size = 24)
  )
}



########
#### Current file: /Users/au301842/FreesearchR/R//translate.R 
########

language_choices <- function() {
  c(
    "🇩🇰 Dansk" = "da",
    # "🇩🇪 Deutsch" = "de",
    "🇬🇧 English" = "en",
    "🇹🇿 Kiswahili" = "sw"#,
    # "🇸🇪 Svenska" = "sv"
  )
}


########
#### Current file: /Users/au301842/FreesearchR/R//ui_elements.R 
########

#' FreesearchR UI elements list
#'
#' @param selection specify element to output
#'
#' @returns Shinu UI elements
#' @export
#'
ui_elements <- function(selection) {
  out <- list(
    ##############################################################################
    #########
    #########  Home panel
    #########
    ##############################################################################
    "home" = bslib::nav_panel(
      title = "FreesearchR",
      # title = shiny::div(htmltools::img(src="FreesearchR-logo-white-nobg-h80.png")),
      icon = phosphoricons::ph("house", weight = "bold"),
      # icon = shiny::icon("house"),
      shiny::fluidRow(
        # "The browser language is",
        # textOutput("your_lang"),
        # p(i18n$t("Hello")),
        # shiny::uiOutput(outputId = "language_select"),
        ## On building the dev-version for shinyapps.io, the dev_banner() is redefined
        ## Default just output "NULL"
        ## This could probably be achieved more legantly, but this works.
        dev_banner(),
        version_banner,
        landing_page_ui(i18n = i18n),
        # shiny::column(width = 2),
        # shiny::column(
        #   width = 8,
        #   # shiny::uiOutput(outputId = "language_select"),
        #   htmlOutput("intro_text")
        #   # shiny::includeHTML(i18n$t("www/intro.html"))
        #   # shiny::markdown(readLines(i18n$t("www/intro.md")))
        # ),
        shiny::column(width = 2)
      )
    ),
    ##############################################################################
    #########
    #########  Import panel
    #########
    ##############################################################################
    "import" = bslib::nav_panel(
      title = i18n$t("Get started"),
      icon = phosphoricons::ph("play", weight = "bold"),
      # icon = shiny::icon("play"),
      value = "nav_import",
      shiny::fluidRow(
        shiny::column(width = 2),
        shiny::column(
          width = 8,
          shiny::h4(i18n$t("Choose your data")),
          # shiny::br(),
          # shiny::uiOutput(outputId = "source"),
          # radioGroupButtons(
          #   inputId = "source",
          #   selected = "file",
          #   choices = c("File" = "file"),
          #   size = "lg"
          # ),
          shiny::selectInput(
            inputId = "source",
            label = "",
            selected = "file",
            choices = "file",
            width = "100%"
          ),
          # shiny::tags$script('document.querySelector("#source div").style.width = "100%"'),
          ## Update this to change depending on run locally or hosted
          shiny::uiOutput(outputId = "data_sample_text"),
          # shiny::helpText(
          #   i18n$t(
          #     "Upload a file, get data directly from REDCap or use local or sample data."
          #   )
          # ),
          shiny::br(),
          shiny::br(),
          shiny::conditionalPanel(
            condition = "input.source=='file'",
            import_file_ui(
              id = "file_import",
              layout_params = "dropdown",
              # title = "Choose a datafile to upload",
              file_extensions = c(
                ".csv",
                ".tsv",
                ".txt",
                ".xls",
                ".xlsx",
                ".rds",
                ".ods",
                ".dta"
              ),
              limit_default = DATA_LIMIT_DEFAULT,
              limit_lower = DATA_LIMIT_LOWER,
              limit_upper = DATA_LIMIT_UPPER
            )
          ),
          shiny::conditionalPanel(
            condition = "input.source=='redcap'",
            shiny::uiOutput(outputId = "redcap_warning"),
            # shinyWidgets::alert(
            #   id = "redcap-warning",
            #   status = "warning",
            #   shiny::tags$h2(i18n$t("Please be mindfull handling sensitive data")),
            #   shiny::HTML(i18n$t("<p>The <em><strong>FreesearchR</strong></em> app only stores data for analyses, but please only use with sensitive data when running locally. <a href='https://agdamsbo.github.io/FreesearchR/#run-locally-on-your-own-machine'>Read more here</a></p>")),
            #   dismissible = TRUE
            # ),
            m_redcap_readUI(id = "redcap_import", title = "")
          ),
          shiny::conditionalPanel(
            condition = "input.source=='env'",
            import_globalenv_ui(
              id = "env",
              title = NULL,
              packages = c("NHANES", "stRoke", "datasets", "MASS"),
              globalenv = isTruthy(INCLUDE_GLOBALENV)
            )
          ),
          # shiny::conditionalPanel(
          #   condition = "input.source=='redcap'",
          #   DT::DTOutput(outputId = "redcap_prev")
          # ),
          shiny::conditionalPanel(
            condition = "output.data_loaded == true",
            shiny::br(),
            shiny::actionButton(
              inputId = "modal_initial_view",
              label = i18n$t("Quick overview"),
              width = "100%",
              icon = phosphoricons::ph("binoculars", weight = "bold"),
              # icon = shiny::icon("binoculars"),
              disabled = FALSE
            ),
            shiny::br(),
            shiny::br(),
            shiny::h5(i18n$t("Select variables for final import")),
            shiny::fluidRow(
              shiny::column(
                width = 6,
                shiny::p(i18n$t("Exclude incomplete variables:")),
                shiny::br(),
                shinyWidgets::noUiSliderInput(
                  inputId = "complete_cutoff",
                  label = NULL,
                  update_on = "end",
                  min = 0,
                  max = 100,
                  step = 5,
                  value = MISSINGNESS_CUTOFF,
                  format = shinyWidgets::wNumbFormat(decimals = 0),
                  color = datamods:::get_primary_color()
                ),
                shiny::helpText(
                  i18n$t(
                    "At 0, only complete variables are included; at 100, all variables are included."
                  )
                ),
                shiny::br()
              ),
              shiny::column(
                width = 6,
                shiny::p(i18n$t("Manual selection:")),
                shiny::br(),
                shiny::uiOutput(outputId = "import_var"),
                shiny::br()
              )
            ),
            shiny::uiOutput(outputId = "data_info_import", inline = TRUE),
            shiny::br(),
            shiny::br(),
            shiny::actionButton(
              inputId = "act_start",
              label = i18n$t("Let's begin!"),
              width = "100%",
              icon = phosphoricons::ph("play", weight = "bold"),
              # icon = shiny::icon("play"),
              disabled = TRUE
            ),
            shiny::br(),
            shiny::br()
          ),
          shiny::column(width = 2)
        ),
        shiny::br(),
        shiny::br()
      )
    ),
    ##############################################################################
    #########
    #########  Data overview panel
    #########
    ##############################################################################
    "prepare" = bslib::nav_menu(
      title = i18n$t("Prepare"),
      icon = phosphoricons::ph("note-pencil", weight = "bold"),
      # icon = shiny::icon("pen-to-square"),
      value = "nav_prepare",
      bslib::nav_panel(
        title = i18n$t("Overview and filter"),
        icon = phosphoricons::ph("eye"),
        # icon = shiny::icon("eye"),
        value = "nav_prepare_overview",
        tags$h3(i18n$t("Overview and filtering")),
        fluidRow(
          shiny::column(
            width = 9,
            shiny::uiOutput(outputId = "data_info", inline = TRUE),
            shiny::tags$p(
              i18n$t(
                "Below you find a summary table for quick insigths, and on the right you can visualise data classes, browse observations and apply different data filters."
              )
            )
          ),
          shiny::column(
            width = 3,
            shiny::actionButton(
              inputId = "modal_visual_overview",
              label = i18n$t("Visual overview"),
              width = "100%",
              disabled = TRUE
            ),
            shiny::br(),
            shiny::br(),
            shiny::actionButton(
              inputId = "modal_browse",
              label = i18n$t("Browse observations"),
              width = "100%",
              disabled = TRUE
            ),
            shiny::br(),
            shiny::br()
          )
        ),
        fluidRow(
          shiny::column(
            width = 9,
            data_summary_ui(id = "data_summary"),
            shiny::br(),
            shiny::br(),
            shiny::br(),
            shiny::br(),
            shiny::br()
          ),
          shiny::column(
            width = 3,
            shiny::tags$h6(i18n$t("Filter data types")),
            shiny::uiOutput(outputId = "column_filter"),
            ## This needs to run in server for translation
            shiny::helpText(
              "Read more on how ",
              tags$a(
                "data types",
                href = "https://freesearchr.github.io/FreesearchR-knowledge/app/data_types.html",
                target = "_blank",
                rel = "noopener noreferrer"
              ),
              " are defined."
            ),
            validation_ui("validation_var"),
            shiny::br(),
            shiny::br(),
            shiny::tags$h6(i18n$t("Filter observations")),
            shiny::tags$p(i18n$t("Apply filter on observation")),
            IDEAFilter::IDEAFilter_ui("data_filter"),
            validation_ui("validation_obs"),
            shiny::br(),
            shiny::br()
          )
        ),
        shiny::br(),
        shiny::br(),
        shiny::br()
      ),
      bslib::nav_panel(
        title = i18n$t("Edit and create data"),
        icon = phosphoricons::ph("pencil-line"),
        # icon = shiny::icon("file-pen"),
        tags$h3(i18n$t("Subset, rename and convert variables")),
        fluidRow(shiny::column(
          width = 9,
          shiny::tags$p(
            i18n$t(
              "Below, are several options for simple data manipulation like update variables by renaming, creating new labels (for nicer tables in the report) and changing variable classes (numeric, factor/categorical etc.)."
            ),
            i18n$t(
              "There are more advanced options to modify factor/categorical variables as well as create new factor from an existing variable or new variables with R code. At the bottom you can restore the original data."
            ),
            i18n$t(
              "Please note that data modifications are applied before any filtering."
            )
          )
        )),
        update_variables_ui("modal_variables"),
        shiny::tags$br(),
        shiny::tags$br(),
        shiny::tags$h4(i18n$t("Advanced data manipulation")),
        shiny::tags$p(
          i18n$t("Below options allow more advanced varaible manipulations.")
        ),
        shiny::tags$br(),
        shiny::tags$br(),
        shiny::fluidRow(
          shiny::column(
            width = 3,
            shiny::actionButton(
              inputId = "modal_update",
              label = i18n$t("Modify factor"),
              width = "100%"
            ),
            shiny::tags$br(),
            shiny::helpText(i18n$t(
              "Modify the levels of factor/categorical variables."
            )),
            shiny::tags$br(),
            shiny::tags$br()
          ),
          shiny::column(
            width = 3,
            shiny::actionButton(
              inputId = "modal_cut",
              label = i18n$t("New factor"),
              width = "100%"
            ),
            shiny::tags$br(),
            shiny::helpText(
              i18n$t("Create factor/categorical variable from other variables.")
            ),
            shiny::tags$br(),
            shiny::tags$br()
          ),
          shiny::column(
            width = 3,
            shiny::actionButton(
              inputId = "modal_string",
              label = i18n$t("Split text"),
              width = "100%"
            ),
            shiny::tags$br(),
            shiny::helpText(i18n$t(
              "Split a text column by a recognised delimiter."
            )),
            shiny::tags$br(),
            shiny::tags$br()
          ),
          shiny::column(
            width = 3,
            shiny::actionButton(
              inputId = "modal_column",
              label = i18n$t("New variable"),
              width = "100%"
            ),
            shiny::tags$br(),
            shiny::helpText(i18n$t(
              "Create a new variable based on an R-expression."
            )),
            shiny::tags$br(),
            shiny::tags$br()
          )
        ),
        tags$h4(i18n$t("Compare modified data to original")),
        shiny::tags$br(),
        shiny::tags$p(i18n$t(
          "Raw print of the original vs the modified data."
        )),
        shiny::tags$br(),
        shiny::fluidRow(
          shiny::column(
            width = 6,
            shiny::tags$b(i18n$t("Original data:")),
            shiny::verbatimTextOutput("original_str")
          ),
          shiny::column(
            width = 6,
            shiny::tags$b(i18n$t("Modified data:")),
            shiny::verbatimTextOutput("modified_str")
          )
        ),
        shiny::tags$br(),
        shiny::actionButton(
          inputId = "data_reset",
          label = i18n$t("Restore original data"),
          width = "100%"
        ),
        shiny::tags$br(),
        shiny::helpText(
          i18n$t(
            "Reset to original imported dataset. Careful! There is no un-doing."
          )
        ),
        shiny::tags$br(),
        shiny::tags$br()
      )
      # )
    ),
    ##############################################################################
    #########
    #########  Descriptive analyses panel
    #########
    ##############################################################################
    "describe" = bslib::nav_menu(
      title = i18n$t("Evaluate"),
      icon = phosphoricons::ph("magnifying-glass", weight = "bold"),
      # icon = shiny::icon("magnifying-glass-chart"),
      value = "nav_describe",
      # id = "navdescribe",
      # bslib::navset_bar(
      #   title = "",
      bslib::nav_panel(
        title = i18n$t("Characteristics"),
        icon = phosphoricons::ph("table"),
        # icon = bsicons::bs_icon("table"),
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            shiny::uiOutput(outputId = "data_info_nochar", inline = TRUE),
            bslib::accordion(
              id = "acc_chars",
              open = "acc_chars",
              multiple = FALSE,
              bslib::accordion_panel(
                open = TRUE,
                value = "acc_pan_chars",
                title = "Settings",
                icon = phosphoricons::ph("table"),
                # icon = bsicons::bs_icon("table"),
                # vectorSelectInput(
                #   inputId = "baseline_theme",
                #   selected = "none",
                #   label = i18n$t("Select table theme"),
                #   choices = c(
                #     "The Journal of the American Medical Association" = "jama",
                #     "The Lancet"="lancet",
                #     "The New England Journal of Medicine" = "nejm",
                #     "The Quarterly Journal of Economics" = "qjecon")
                # ),
                shiny::uiOutput("detail_level"),
                shiny::uiOutput("strat_var"),
                shiny::helpText(
                  i18n$t(
                    "Only factor/categorical variables are available for stratification. Go back to the 'Prepare' tab to reclass a variable if it's not on the list."
                  )
                ),
                shiny::conditionalPanel(
                  condition = "input.strat_var!='none'",
                  shiny::radioButtons(
                    inputId = "add_p",
                    label = i18n$t("Compare strata?"),
                    selected = "no",
                    inline = TRUE,
                    choices = list("No" = "no", "Yes" = "yes")
                  ),
                  # shiny::helpText(i18n$t("Option to perform statistical comparisons between strata in baseline table.")),
                  shiny::br(),
                  shiny::radioButtons(
                    inputId = "add_diff",
                    label = i18n$t("Include group differences"),
                    selected = "no",
                    inline = TRUE,
                    choices = list("No" = "no", "Yes" = "yes")
                  )
                ),
                shiny::br(),
                shiny::actionButton(
                  inputId = "act_eval",
                  label = i18n$t("Evaluate"),
                  width = "100%",
                  icon = phosphoricons::ph("calculator", weight = "bold"),
                  # icon = shiny::icon("calculator"),
                  disabled = TRUE
                ),
                shiny::helpText(i18n$t(
                  "Press 'Evaluate' to create the comparison table."
                ))
              )
            )
          ),
          gt::gt_output(outputId = "table1")
        )
      ),
      bslib::nav_panel(
        title = i18n$t("Correlations"),
        icon = phosphoricons::ph("graph"),
        # icon = bsicons::bs_icon("bounding-box"),
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            # shiny::uiOutput(outputId = "data_info_nochar", inline = TRUE),
            bslib::accordion(
              id = "acc_cor",
              open = "acc_chars",
              multiple = FALSE,
              bslib::accordion_panel(
                value = "acc_pan_cor",
                title = "Settings",
                icon = bsicons::bs_icon("bounding-box"),
                shiny::uiOutput("outcome_var_cor"),
                shiny::helpText(
                  i18n$t(
                    "To avoid evaluating the correlation of the outcome variable, this can be excluded from the plot or select 'none'."
                  )
                ),
                shiny::br(),
                shinyWidgets::noUiSliderInput(
                  inputId = "cor_cutoff",
                  label = i18n$t("Correlation cut-off"),
                  min = 0,
                  max = 1,
                  step = .01,
                  value = .8,
                  format = shinyWidgets::wNumbFormat(decimals = 2),
                  color = datamods:::get_primary_color()
                ),
                shiny::helpText(i18n$t(
                  "Set the cut-off for considered 'highly correlated'."
                ))
              )
            )
          ),
          data_correlations_ui(id = "correlations", height = 600)
        )
      ),
      do.call(
        bslib::nav_panel,
        c(
          list(
            title = i18n$t("Missings"),
            icon = phosphoricons::ph("placeholder")
            # icon = bsicons::bs_icon("x-circle")
          ),
          data_missings_ui(id = "missingness", validation_ui("validation_mcar"))
        )
      )
    ),
    ##############################################################################
    #########
    #########  Visuals panel
    #########
    ##############################################################################
    "visuals" = do.call(
      bslib::nav_panel,
      c(
        list(
          title = i18n$t("Visuals"),
          icon = phosphoricons::ph("chart-line", weight = "bold"),
          # icon = shiny::icon("chart-line"),
          value = "nav_visuals"
        ),
        data_visuals_ui("visuals")
      )
      # do.call(
      #   bslib::navset_bar,
      #     data_visuals_ui("visuals")#,
      # c(

      # )
      # )
    ),
    ##############################################################################
    #########
    #########  Regression analyses panel
    #########
    ##############################################################################
    "analyze" = bslib::nav_panel(
      title = i18n$t("Regression"),
      icon = phosphoricons::ph("calculator", weight = "bold"),
      # icon = shiny::icon("calculator"),
      value = "nav_analyses",
      do.call(bslib::navset_card_tab, regression_ui("regression"))
    ),
    ##############################################################################
    #########
    #########  Download panel
    #########
    ##############################################################################
    "download" = bslib::nav_panel(
      title = i18n$t("Download"),
      icon = phosphoricons::ph("download-simple", weight = "bold"),
      # icon = shiny::icon("download"),
      value = "nav_download",
      shiny::fluidRow(
        shiny::column(width = 2),
        shiny::column(
          width = 8,
          shiny::h4(i18n$t("Analysis validation")),
          validation_ui("validation_all"),
          shiny::fluidRow(
            shiny::column(
              width = 6,
              shiny::h4(i18n$t("Report")),
              shiny::helpText(
                i18n$t(
                  "Choose your favourite output file format for further work, and download, when the analyses are done."
                )
              ),
              shiny::br(),
              shiny::br(),
              shiny::selectInput(
                inputId = "output_type",
                label = "Output format",
                selected = NULL,
                choices = list(
                  "MS Word" = "docx",
                  "LibreOffice" = "odt"
                  # ,
                  # "PDF" = "pdf",
                  # "All the above" = "all"
                )
              ),
              shiny::br(),
              # Button
              shiny::downloadButton(
                outputId = "report",
                label = "Download report",
                icon = phosphoricons::ph("arrow-fat-down")
                # icon = shiny::icon("download")
              ),
              shiny::br()
              # shiny::helpText("If choosing to output to MS Word, please note, that when opening the document, two errors will pop-up. Choose to repair and choose not to update references. The issue is being worked on. You can always choose LibreOffice instead."),
            ),
            shiny::column(
              width = 6,
              shiny::h4("Data"),
              shiny::helpText(
                "Choose your favourite output data format to download the modified data."
              ),
              shiny::br(),
              shiny::br(),
              shiny::selectInput(
                inputId = "data_type",
                label = "Data format",
                selected = NULL,
                choices = list(
                  "R" = "rds",
                  "stata" = "dta",
                  "CSV" = "csv"
                )
              ),
              shiny::helpText("No metadata is saved when exporting to csv."),
              shiny::br(),
              shiny::br(),
              # Button
              shiny::downloadButton(
                outputId = "data_modified",
                label = "Download data",
                icon = phosphoricons::ph("arrow-fat-down")
                # icon = shiny::icon("download")
              )
            )
          ),
          shiny::br(),
          shiny::br(),
          shiny::h4("Code snippets"),
          shiny::tags$p(
            "Below are the code bits used to create the final data set and the main analyses."
          ),
          shiny::tags$p(
            "This can be used as a starting point for learning to code and for reproducibility."
          ),
          shiny::tagList(lapply(
            paste0(
              "code_",
              c(
                "import",
                "format",
                "data",
                "variables",
                "filter",
                "table1",
                "univariable",
                "multivariable"
              )
            ),
            \(.x) shiny::htmlOutput(outputId = .x)
          )),
          shiny::tags$br(),
          shiny::br()
        ),
        shiny::column(width = 2)
      )
    ),
    ##############################################################################
    #########
    #########  Feedback link
    #########
    ##############################################################################
    "feedback" = bslib::nav_item(
      # shiny::img(shiny::icon("book")),
      shiny::tags$a(
        href = "https://redcap.au.dk/surveys/?s=JPCLPTXYDKFA8DA8",
        "Feedback",
        shiny::icon("arrow-up-right-from-square"),
        target = "_blank",
        rel = "noopener noreferrer"
      )
    ),
    ##############################################################################
    #########
    #########  Documentation link
    #########
    ##############################################################################
    "docs" = bslib::nav_item(
      # shiny::img(shiny::icon("book")),
      shiny::tags$a(
        href = "https://freesearchr.github.io/FreesearchR-knowledge/",
        "Docs",
        shiny::icon("arrow-up-right-from-square"),
        target = "_blank",
        rel = "noopener noreferrer"
      )
    )
    #   bslib::nav_panel(
    #   title = "Documentation",
    #   # shiny::tags$iframe("www/docs.html", height=600, width=535),
    #   shiny::htmlOutput("docs_file"),
    #   shiny::br()
    # )
  )
  if (!is.null(selection)) {
    out[[selection]]
  } else {
    out
  }
}

# ls <- list("home"=1:4,
#            "test"=1:4)
#


########
#### Current file: /Users/au301842/FreesearchR/R//update-factor-ext.R 
########

## Works, but not implemented
##
## These edits mainly allows for


#' @title Module to Reorder the Levels of a Factor Variable
#'
#' @description
#' This module contain an interface to reorder the levels of a factor variable.
#'
#'
#' @param id Module ID.
#'
#' @return A [shiny::reactive()] function returning the data.
#' @export
#'
#' @importFrom shiny NS fluidRow tagList column actionButton
#' @importFrom shinyWidgets virtualSelectInput prettyCheckbox
#' @importFrom toastui datagridOutput
#' @importFrom htmltools tags
#'
#' @name update-factor
#'
update_factor_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$style(
      ".tui-grid-row-header-draggable span {width: 3px !important; height: 3px !important;}"
    ),
    fluidRow(
      column(
        width = 3,
        shinyWidgets::virtualSelectInput(
          inputId = ns("variable"),
          label = i18n$t("Choose variable:"),
          choices = NULL,
          width = "100%",
          zIndex = 50
        )
      ),
      column(
        width = 3,
        class = "d-flex align-items-end",
        actionButton(
          disabled = TRUE,
          inputId = ns("drop_levels"),
          label = tagList(phosphoricons::ph("trash",weight = "bold"), i18n$t("Drop empty")),
          class = "btn-outline-primary mb-3",
          width = "100%"
        )
      ),
      column(
        width = 3,
        class = "d-flex align-items-end",
        actionButton(
          inputId = ns("sort_levels"),
          label = tagList(
            phosphoricons::ph("sort-ascending",weight = "bold"),
            i18n$t("Sort by levels")
          ),
          class = "btn-outline-primary mb-3",
          width = "100%"
        )
      ),
      column(
        width = 3,
        class = "d-flex align-items-end",
        actionButton(
          inputId = ns("sort_occurrences"),
          label = tagList(
            phosphoricons::ph("sort-ascending",weight = "bold"),
            i18n$t("Sort by count")
          ),
          class = "btn-outline-primary mb-3",
          width = "100%"
        )
      )
    ),
    toastui::datagridOutput(ns("grid")),
    tags$div(
      class = "float-end",
      shinyWidgets::prettyCheckbox(
        inputId = ns("new_var"),
        label = i18n$t(
          "Create a new variable; otherwise replaces (Updating labels always creates new variable)"
        ),
        value = FALSE,
        status = "primary",
        outline = TRUE,
        inline = TRUE
      ),
      actionButton(
        inputId = ns("create"),
        label = tagList(
          phosphoricons::ph("arrow-clockwise",weight = "bold"),
          i18n$t("Update factor variable")
        ),
        class = "btn-outline-primary"
      )
    ),
    tags$div(class = "clearfix")
  )
}


#' @param data_r A [shiny::reactive()] function returning a `data.frame`.
#'
#' @export
#'
#' @importFrom shiny moduleServer observeEvent reactive reactiveValues req bindEvent isTruthy updateActionButton
#' @importFrom shinyWidgets updateVirtualSelect
#' @importFrom toastui renderDatagrid datagrid grid_columns grid_colorbar
#'
#' @rdname update-factor
update_factor_server <- function(id, data_r = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    rv <- reactiveValues(data = NULL, data_grid = NULL)

    bindEvent(observe({
      data <- data_r()
      rv$data <- data
      vars_factor <- vapply(data, is.factor, logical(1))
      vars_factor <- names(vars_factor)[vars_factor]
      updateVirtualSelect(
        inputId = "variable",
        choices = vars_factor,
        selected = if (isTruthy(input$variable))
          input$variable
        else
          vars_factor[1]
      )
    }), data_r(), input$hidden)

    observeEvent(input$variable, {
      data <- req(data_r())
      variable <- req(input$variable)
      grid <- as.data.frame(table(data[[variable]]))
      rv$data_grid <- grid
    })

    observeEvent(rv$data_grid, {
      variable <- req(input$variable)
      if (isTRUE(has_empty_levels(rv$data[[variable]]))) {

        updateActionButton(inputId = "drop_levels", disabled = FALSE)
      } else {
        updateActionButton(inputId = "drop_levels", disabled = TRUE)
      }
    })

    observeEvent(input$drop_levels, {
      rv$data_grid <- rv$data_grid[!rv$data_grid$Freq==0,]
    })

    observeEvent(input$sort_levels, {
      if (input$sort_levels %% 2 == 1) {
        decreasing <- FALSE
        label <- tagList(phosphoricons::ph("sort-descending"),
                         i18n$t("Sort by Levels"))
      } else {
        decreasing <- TRUE
        label <- tagList(phosphoricons::ph("sort-ascending"),
                         i18n$t("Sort by Levels"))
      }
      updateActionButton(inputId = "sort_levels", label = label)
      rv$data_grid <- rv$data_grid[order(rv$data_grid[[1]], decreasing = decreasing), ]
    })

    observeEvent(input$sort_occurrences, {
      if (input$sort_occurrences %% 2 == 1) {
        decreasing <- FALSE
        label <- tagList(phosphoricons::ph("sort-descending"),
                         i18n$t("Sort by count"))
      } else {
        decreasing <- TRUE
        label <- tagList(phosphoricons::ph("sort-ascending"),
                         i18n$t("Sort by count"))
      }
      updateActionButton(inputId = "sort_occurrences", label = label)
      rv$data_grid <- rv$data_grid[order(rv$data_grid[[2]], decreasing = decreasing), ]
    })


    output$grid <- renderDatagrid({
      req(rv$data_grid)
      gridTheme <- getOption("datagrid.theme")
      if (length(gridTheme) < 1) {
        datamods:::apply_grid_theme()
      }
      on.exit(toastui::reset_grid_theme())
      data <- rv$data_grid
      data <- add_var_toset(data, "Var1", "New label")

      grid <- datagrid(
        data = data,
        draggable = TRUE,
        sortable = FALSE,
        data_as_input = TRUE
      )
      grid <- grid_columns(
        grid,
        columns = c("Var1", "Var1_toset", "Freq"),
        header = c(i18n$t("Levels"), "New label", i18n$t("Count"))
      )
      grid <- grid_colorbar(
        grid,
        column = "Freq",
        label_outside = TRUE,
        label_width = "30px",
        background = "#D8DEE9",
        bar_bg = datamods:::get_primary_color(),
        from = c(0, max(rv$data_grid$Freq) + 1)
      )
      grid <- toastui::grid_style_column(grid = grid,
                                         column = "Var1_toset",
                                         fontStyle = "italic")
      grid <- toastui::grid_editor(grid = grid,
                                   column = "Var1_toset",
                                   type = "text")
      grid
    })

    data_updated_r <- reactive({
      data <- req(data_r())
      variable <- req(input$variable)
      grid <- req(input$grid_data)

      parameters <- list(
        variable = variable,
        new_variable = isTRUE(input$new_var) |
          any(grid[["Var1_toset"]] != "New label"),
        new_levels = as.character(grid[["Var1"]]),
        new_labels = as.character(grid[["Var1_toset"]]),
        ignore = "New label"
      )

      data <- tryCatch({
        with_labels(data, {
          rlang::exec(factor_new_levels_labels,
                      !!!modifyList(parameters, val = list(data = data)))
        })

      }, error = function(err) {
        showNotification(paste(
          "We encountered the following error creating the new factor:",
          err
        ),
        type = "error")
      })

      code <- rlang::call2("factor_new_levels_labels", !!!parameters, .ns = "FreesearchR")
      attr(data, "code") <- code

      data
    })

    data_returned_r <- observeEvent(input$create, {
      rv$data <- data_updated_r()
    })
    return(reactive(rv$data))
  })
}

#' Simple function to apply new levels and/or labels to factor
#'
#' @param variable factor variable
#' @param new_level new levels, same length as original
#' @param new_label new labels, same length as original
#' @param ignore character string to ignore in new labels
#'
#' @returns factor
#' @export
#'
#' @examples
#' data_n <- mtcars
#' data_n$cyl <- factor(data_n$cyl)
#' factor_new_levels_labels(data_n, "cyl", new_labels = c("four", "New label", "New label"))
factor_new_levels_labels <- function(data,
                                     variable,
                                     new_variable = TRUE,
                                     new_levels = NULL,
                                     new_labels = NULL,
                                     ignore = "New label") {
  if (!is.factor(data[[variable]])) {
    return(data)
  }

  if (is.null(new_levels)) {
    new_levels <- levels(data[[variable]])
  }

  if (is.null(new_labels)) {
    new_labels <- labels(data[[variable]])
  }

  with_level <- factor(as.character(data[[variable]]), levels = new_levels)
  with_label <- factor(with_level,
                       labels = ifelse(new_labels == "New label", new_levels, new_labels))


  if (isTRUE(new_variable)) {
    append_column(
      data = data,
      column = with_label,
      name = unique_names(
        new = paste0(variable, "_updated"),
        existing = names(data)
      )
    )
  } else {
    data[[variable]] <- with_label
    data
  }
}


#' @inheritParams shiny::modalDialog
#' @export
#'
#' @importFrom shiny showModal modalDialog textInput
#' @importFrom htmltools tagList
#'
#' @rdname update-factor
modal_update_factor <- function(id,
                                title = i18n$t("Update levels of a factor"),
                                easyClose = TRUE,
                                size = "l",
                                footer = NULL) {
  ns <- NS(id)
  showModal(
    modalDialog(
      title = tagList(title, datamods:::button_close_modal()),
      update_factor_ui(id),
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
    )
  )
}


#' @inheritParams shinyWidgets::WinBox
#' @export
#'
#' @importFrom shinyWidgets WinBox wbOptions wbControls
#' @importFrom htmltools tagList
#' @rdname update-factor
winbox_update_factor <- function(id,
                                 title = i18n$t("Update levels of a factor"),
                                 options = shinyWidgets::wbOptions(),
                                 controls = shinyWidgets::wbControls()) {
  ns <- NS(id)
  WinBox(
    title = title,
    ui = tagList(
      update_factor_ui(id),
      tags$div(style = "display: none;", textInput(
        inputId = ns("hidden"),
        label = NULL,
        value = genId()
      ))
    ),
    options = modifyList(
      shinyWidgets::wbOptions(height = "615px", modal = TRUE),
      options
    ),
    controls = controls,
    auto_height = FALSE
  )
}


#' Make unique variable names
#'
#' Helper function to create new variable names that are unique
#' given a set of existing names (in a data set, for example).
#' If a variable name already exists, a number will be appended.
#'
#' @param new a vector of proposed new variable names
#' @param existing a vector of existing variable names
#' @return a vector of unique new variable names
#' @examples
#' unique_names(c("var_x", "var_y", "var_x"), c("var_x", "var_z"))
#'
#' @export
unique_names <- function(new, existing = character()) {
  new_names <- make.unique(c(existing, new), sep = "_")

  new_names[-seq_along(existing)]
}


has_empty_levels <- function(x) {
  if (is.factor(x)) {
    any(!levels(x) %in% x)
  } else {
    return(FALSE)
  }
}


########
#### Current file: /Users/au301842/FreesearchR/R//update-variables-ext.R 
########

#' Select, rename and convert variables
#'
#' @param id Module id. See [shiny::moduleServer()].
#' @param title Module's title, if `TRUE` use the default title,
#'  use \code{NULL} for no title or a `shiny.tag` for a custom one.
#'
#' @return A [shiny::reactive()] function returning the updated data.
#' @export
#'
#' @name update-variables
#'
update_variables_ui <- function(id, title = "") {
  ns <- NS(id)
  if (isTRUE(title)) {
    title <- htmltools::tags$h4(
      i18n$t("Update & select variables"),
      class = "datamods-title"
    )
  }
  htmltools::tags$div(
    class = "datamods-update",
    shinyWidgets::html_dependency_pretty(),
    title,
    htmltools::tags$div(
      style = "min-height: 25px;",
      htmltools::tags$div(
        shiny::uiOutput(outputId = ns("data_info"), inline = TRUE),
        shiny::tagAppendAttributes(
          shinyWidgets::dropMenu(
            placement = "bottom-end",
            shiny::actionButton(
              inputId = ns("settings"),
              label = phosphoricons::ph("gear", weight = "bold"),
              class = "pull-right float-right"
            ),
            shinyWidgets::textInputIcon(
              inputId = ns("format"),
              label = i18n$t("Date format:"),
              value = "%Y-%m-%d",
              icon = list(phosphoricons::ph("clock"))
            ),
            shinyWidgets::textInputIcon(
              inputId = ns("origin"),
              label = i18n$t("Date to use as origin to convert date/datetime:"),
              value = "1970-01-01",
              icon = list(phosphoricons::ph("calendar"))
            ),
            shinyWidgets::textInputIcon(
              inputId = ns("dec"),
              label = i18n$t("Decimal separator:"),
              value = ".",
              icon = list("0.00")
            )
          ),
          style = "display: inline;"
        )
      ),
      htmltools::tags$br(),
      toastui::datagridOutput(outputId = ns("table"))
    ),
    htmltools::tags$br(),
    htmltools::tags$div(
      id = ns("update-placeholder"),
      shinyWidgets::alert(
        id = ns("update-result"),
        status = "info",
        phosphoricons::ph("info"),
        paste(
          "Select variables to keep (if none selected, all are kept), rename",
          "variables and labels, and convert variable type/class in the table",
          "above. Apply changes by clicking the button below."
        )
      )
    ),
    shiny::actionButton(
      inputId = ns("validate"),
      label = htmltools::tagList(
        phosphoricons::ph(
          "arrow-circle-right",
          title = i18n$t("Apply changes"),
          weight = "bold"
        ),
        i18n$t("Apply changes")
      ),
      width = "100%"
    )
  )
}

#' @export
#'
#' @param id Module's ID
#' @param data a \code{data.frame} or a \code{reactive} function returning a \code{data.frame}.
#' @param height Height for the table.
#' @param return_data_on_init Return initial data when module is called.
#' @param try_silent logical: should the report of error messages be suppressed?
#'
#' @rdname update-variables
#'
update_variables_server <- function(
  id,
  data,
  height = NULL,
  return_data_on_init = FALSE,
  try_silent = FALSE
) {
  shiny::moduleServer(
    id = id,
    module = function(input, output, session) {
      ns <- session$ns
      updated_data <- shiny::reactiveValues(x = NULL)

      data_r <- shiny::reactive({
        if (shiny::is.reactive(data)) {
          data()
        } else {
          data
        }
      })

      output$data_info <- shiny::renderUI({
        shiny::req(data_r())
        data_description(data_r())
      })

      variables_r <- shiny::reactive({
        shiny::validate(
          shiny::need(data(), i18n$t("No data to display."))
        )
        data <- data_r()
        if (isTRUE(return_data_on_init)) {
          updated_data$x <- data
        } else {
          updated_data$x <- NULL
        }
        summary_vars(data)
      })

      output$table <- toastui::renderDatagrid({
        shiny::req(variables_r())

        variables <- variables_r()

        update_variables_datagrid(
          variables,
          height = height,
          selectionId = ns("row_selected"),
          buttonId = "validate"
        )
      })

      shiny::observeEvent(
        input$validate,
        {
          updated_data$list_rename <- NULL
          updated_data$list_select <- NULL
          updated_data$list_mutate <- NULL
          updated_data$list_relabel <- NULL
          # shiny::req(updated_data$x)
          data <- data_r()
          new_selections <- input$row_selected
          if (length(new_selections) < 1) {
            new_selections <- seq_along(data)
          }

          data_inputs <- data.table::as.data.table(input$table_data)
          data.table::setorderv(data_inputs, "rowKey")

          old_names <- data_inputs$name
          new_names <- data_inputs$name_toset
          new_names[new_names == "New name"] <- NA
          new_names[is.na(new_names)] <- old_names[is.na(new_names)]
          new_names[new_names == ""] <- old_names[new_names == ""]

          old_label <- data_inputs$label
          new_label <- data_inputs$label_toset

          new_label[new_label == "New label"] <- old_label[
            new_label == "New label"
          ]

          ## Later, "" will be interpreted as NA/empty and removed
          new_label[is.na(new_label) | new_label %in% c('""', "''", " ")] <- ""

          # new_label[is.na(new_label)] <- old_label[is.na(new_label)]
          new_label <- setNames(new_label, new_names)

          new_classes <- data_inputs$class_toset
          new_classes[new_classes == "Select"] <- NA

          data_sv <- variables_r()
          vars_to_change <- get_vars_to_convert(
            data_sv,
            setNames(as.list(new_classes), old_names)
          )

          res_update <- try(
            {
              # convert
              if (nrow(vars_to_change) > 0) {
                data <- convert_to(
                  data = data,
                  variable = vars_to_change$name,
                  new_class = vars_to_change$class_to_set,
                  origin = input$origin,
                  format = input$format,
                  dec = input$dec
                )
              }
              list_mutate <- attr(data, "code_03_convert")

              # rename
              list_rename <- setNames(
                as.list(old_names),
                unlist(new_names, use.names = FALSE)
              )
              list_rename <- list_rename[
                names(list_rename) != unlist(list_rename, use.names = FALSE)
              ]
              names(data) <- unlist(new_names, use.names = FALSE)

              # relabel
              list_relabel <- as.list(new_label)
              data <- set_column_label(data, list_relabel)

              # select
              list_select <- setdiff(names(data), names(data)[new_selections])
              data <- data[, new_selections, drop = FALSE]
            },
            silent = try_silent
          )

          if (inherits(res_update, "try-error")) {
            datamods:::insert_error(selector = "update")
          } else {
            datamods:::insert_alert(
              selector = ns("update"),
              status = "success",
              tags$b(
                phosphoricons::ph("check"),
                i18n$t("Data successfully updated!")
              )
            )
            updated_data$x <- data
            updated_data$list_rename <- list_rename
            updated_data$list_select <- list_select
            updated_data$list_mutate <- list_mutate
            updated_data$list_relabel <- list_relabel
          }
        },
        ignoreNULL = TRUE,
        ignoreInit = TRUE
      )

      # shiny::observeEvent(input$close,
      #                                         {
      return(shiny::reactive({
        shiny::req(updated_data$x)

        data <- updated_data$x
        code <- list()
        if (
          !is.null(data) &&
            shiny::isTruthy(updated_data$list_mutate) &&
            length(updated_data$list_mutate) > 0
        ) {
          code <- c(
            code,
            list(rlang::call2(
              "mutate",
              !!!updated_data$list_mutate,
              .ns = "dplyr"
            ))
          )
        }
        if (
          !is.null(data) &&
            shiny::isTruthy(updated_data$list_rename) &&
            length(updated_data$list_rename) > 0
        ) {
          code <- c(
            code,
            list(rlang::call2(
              "rename",
              !!!updated_data$list_rename,
              .ns = "dplyr"
            ))
          )
        }
        if (
          !is.null(data) &&
            shiny::isTruthy(updated_data$list_select) &&
            length(updated_data$list_select) > 0
        ) {
          code <- c(
            code,
            list(rlang::expr(dplyr::select(
              -dplyr::any_of(c(!!!updated_data$list_select))
            )))
          )
        }
        if (
          !is.null(data) &&
            shiny::isTruthy(updated_data$list_relabel) &&
            length(updated_data$list_relabel) > 0
        ) {
          code <- c(
            code,
            list(rlang::call2(
              "set_column_label",
              label = updated_data$list_relabel,
              .ns = "FreesearchR"
            ))
          )
        }
        if (length(code) > 0) {
          attr(data, "code") <- Reduce(
            f = function(x, y) rlang::expr(!!x %>% !!y),
            x = code
          )
        }
        return(data)
      }))
      # })

      # shiny::reactive({
      #   data <- updated_data$x
      #   code <- list()
      #   if (!is.null(data) && shiny::isTruthy(updated_data$list_mutate) && length(updated_data$list_mutate) > 0) {
      #     code <- c(code, list(rlang::call2("mutate", !!!updated_data$list_mutate)))
      #   }
      #   if (!is.null(data) && shiny::isTruthy(updated_data$list_rename) && length(updated_data$list_rename) > 0) {
      #     code <- c(code, list(rlang::call2("rename", !!!updated_data$list_rename)))
      #   }
      #   if (!is.null(data) && shiny::isTruthy(updated_data$list_select) && length(updated_data$list_select) > 0) {
      #     code <- c(code, list(rlang::expr(select(-any_of(c(!!!updated_data$list_select))))))
      #   }
      #   if (!is.null(data) && shiny::isTruthy(updated_data$list_relabel) && length(updated_data$list_relabel) > 0) {
      #     code <- c(code, list(rlang::call2("purrr::map2(list_relabel,
      #                                                  function(.data,.label){
      #                                                    REDCapCAST::set_attr(.data,.label,attr = 'label')
      #                                                  }) |> dplyr::bind_cols(.name_repair = 'unique_quiet')")))
      #   }
      #   if (length(code) > 0) {
      #     attr(data, "code") <- Reduce(
      #       f = function(x, y) rlang::expr(!!x %>% !!y),
      #       x = code
      #     )
      #   }
      #   updated_data$return_data <- data
      # })

      # shiny::observeEvent(input$close,
      #                     {
      #                       shiny::req(input$close)
      #                       return(shiny::reactive({
      #                         data <- updated_data$return_data
      #                         return(data)
      #                         }))
      #                     })
    }
  )
}


modal_update_variables <- function(
  id,
  title = "Select, rename and reclass variables",
  easyClose = TRUE,
  size = "xl",
  footer = NULL
) {
  ns <- NS(id)
  showModal(modalDialog(
    title = tagList(title, datamods:::button_close_modal()),
    update_variables_ui(id),
    # tags$div(
    #   style = "display: none;",
    #   textInput(inputId = ns("hidden"), label = NULL, value = datamods:::genId())
    # ),
    easyClose = easyClose,
    size = size,
    footer = footer
  ))
}


# utils -------------------------------------------------------------------

#' Get variables classes from a \code{data.frame}
#'
#' @param data a \code{data.frame}
#'
#' @return a \code{character} vector as same length as number of variables
#' @noRd
#'
#' @examples
#'
#' get_classes(mtcars)
get_classes <- function(data) {
  classes <- lapply(
    X = data,
    FUN = function(x) {
      paste(class(x), collapse = ", ")
    }
  )
  unlist(classes, use.names = FALSE)
}


#' Get count of unique values in variables of \code{data.frame}
#'
#' @param data a \code{data.frame}
#'
#' @return a \code{numeric} vector as same length as number of variables
#' @noRd
#'
#'
#' @examples
#' get_n_unique(mtcars)
get_n_unique <- function(data) {
  u <- lapply(data, FUN = function(x) {
    if (is.atomic(x)) {
      data.table::uniqueN(x)
    } else {
      NA_integer_
    }
  })
  unlist(u, use.names = FALSE)
}


#' Add padding 0 to a vector
#'
#' @param x a \code{vector}
#'
#' @return a \code{character} vector
#' @noRd
#'
#' @examples
#'
#' pad0(1:10)
#' pad0(c(1, 15, 150, NA))
pad0 <- function(x) {
  NAs <- which(is.na(x))
  x <- formatC(x, width = max(nchar(as.character(x)), na.rm = TRUE), flag = "0")
  x[NAs] <- NA
  x
}

#' Variables summary
#'
#' @param data a \code{data.frame}
#'
#' @return a \code{data.frame}
#' @noRd
#'
#' @examples
#'
#' summary_vars(iris)
#' summary_vars(mtcars)
summary_vars <- function(data) {
  data <- as.data.frame(data)
  datsum <- dplyr::tibble(
    name = names(data),
    label = lapply(data, \(.x) REDCapCAST::get_attr(.x, "label")) |> unlist(),
    class = get_classes(data),
    n_missing = unname(colSums(is.na(data))),
    p_complete = 1 - n_missing / nrow(data),
    n_unique = get_n_unique(data)
  )

  datsum
}

add_var_toset <- function(data, var_name, default = "") {
  datanames <- names(data)
  datanames <- append(
    x = datanames,
    values = paste0(var_name, "_toset"),
    after = which(datanames == var_name)
  )
  data[[paste0(var_name, "_toset")]] <- default
  data[, datanames]
}

#' Modified from the datamods pacakge
#'
#' @param data data
#'
#' @param height height
#' @param selectionId selectionId
#' @param buttonId buttonId
#'
#' @examples
#' mtcars |>
#'   summary_vars() |>
#'   update_variables_datagrid()
#'
update_variables_datagrid <- function(
  data,
  height = NULL,
  selectionId = NULL,
  buttonId = NULL
) {
  data <- add_var_toset(data, "name", "New name")
  data <- add_var_toset(data, "class", "Select")
  data <- add_var_toset(data, "label", "New label")

  gridTheme <- getOption("datagrid.theme")
  if (length(gridTheme) < 1) {
    datamods:::apply_grid_theme()
  }
  on.exit(toastui::reset_grid_theme())

  col.names <- names(data)

  std_names <- c(
    "name",
    "name_toset",
    "label",
    "label_toset",
    "class",
    "class_toset",
    "n_missing",
    "p_complete",
    "n_unique"
  ) |>
    setNames(c(
      "Name",
      "New name",
      "Label",
      "New label",
      "Class",
      "New class",
      "Missing",
      "Complete",
      "Unique"
    ))

  headers <- lapply(col.names, \(.x) {
    if (.x %in% std_names) {
      names(std_names)[match(.x, std_names)]
    } else {
      .x
    }
  }) |>
    unlist()

  grid <- toastui::datagrid(
    data = data,
    theme = "default",
    colwidths = NULL
  )
  grid <- toastui::grid_columns(
    grid = grid,
    columns = col.names,
    header = headers,
    minWidth = 100
  )

  grid <- toastui::grid_format(
    grid = grid,
    "p_complete",
    formatter = toastui::JS(
      "function(obj) {return (obj.value*100).toFixed(0) + '%';}"
    )
  )
  grid <- toastui::grid_style_column(
    grid = grid,
    column = "name_toset",
    fontStyle = "italic"
  )
  grid <- toastui::grid_style_column(
    grid = grid,
    column = "label_toset",
    fontStyle = "italic"
  )
  grid <- toastui::grid_style_column(
    grid = grid,
    column = "class_toset",
    fontStyle = "italic"
  )

  grid <- toastui::grid_filters(
    grid = grid,
    column = "name",
    # columns = unname(std_names[std_names!="vals"]),
    showApplyBtn = FALSE,
    showClearBtn = TRUE,
    type = "text"
  )

  # grid <- toastui::grid_columns(
  #   grid = grid,
  #   columns = "name_toset",
  #   editor = list(type = "text"),
  #   validation = toastui::validateOpts()
  # )
  #
  # grid <- toastui::grid_columns(
  #   grid = grid,
  #   columns = "label_toset",
  #   editor = list(type = "text"),
  #   validation = toastui::validateOpts()
  # )
  #
  # grid <- toastui::grid_columns(
  #   grid = grid,
  #   columns = "class_toset",
  #   editor = list(
  #     type = "radio",
  #     options = list(
  #       instantApply = TRUE,
  #       listItems = lapply(
  #         X = c("Select", "character", "factor", "numeric", "integer", "date", "datetime", "hms"),
  #         FUN = function(x) {
  #           list(text = x, value = x)
  #         }
  #       )
  #     )
  #   ),
  #   validation = toastui::validateOpts()
  # )

  grid <- toastui::grid_editor(
    grid = grid,
    column = "name_toset",
    type = "text"
  )
  grid <- toastui::grid_editor(
    grid = grid,
    column = "label_toset",
    type = "text"
  )
  grid <- toastui::grid_editor(
    grid = grid,
    column = "class_toset",
    type = "select",
    choices = c(
      "Select",
      "character",
      "factor",
      "numeric",
      "integer",
      "date",
      "datetime",
      "hms"
    )
  )
  grid <- toastui::grid_editor_opts(
    grid = grid,
    editingEvent = "click",
    actionButtonId = NULL,
    session = NULL
  )
  grid <- toastui::grid_selection_row(
    grid = grid,
    inputId = selectionId,
    type = "checkbox",
    return = "index"
  )

  return(grid)
}


#' Convert a variable to specific new class
#'
#' @param data A \code{data.frame}
#' @param variable Name of the variable to convert
#' @param new_class Class to set
#' @param ... Other arguments passed on to methods.
#'
#' @return A \code{data.frame}
#' @noRd
#'
#' @importFrom utils type.convert
#' @importFrom rlang sym expr
#'
#' @examples
#' dat <- data.frame(
#'   v1 = month.name,
#'   v2 = month.abb,
#'   v3 = 1:12,
#'   v4 = as.numeric(Sys.Date() + 0:11),
#'   v5 = as.character(Sys.Date() + 0:11),
#'   v6 = as.factor(c("a", "a", "b", "a", "b", "a", "a", "b", "a", "b", "b", "a")),
#'   v7 = as.character(11:22),
#'   stringsAsFactors = FALSE
#' )
#'
#' str(dat)
#'
#' str(convert_to(dat, "v3", "character"))
#' str(convert_to(dat, "v6", "character"))
#' str(convert_to(dat, "v7", "numeric"))
#' str(convert_to(dat, "v4", "date", origin = "1970-01-01"))
#' str(convert_to(dat, "v5", "date"))
#'
#' str(convert_to(dat, c("v1", "v3"), c("factor", "character")))
#'
#' str(convert_to(dat, c("v1", "v3", "v4"), c("factor", "character", "date"), origin = "1970-01-01"))
#'
convert_to <- function(
  data,
  variable,
  new_class = c(
    "character",
    "factor",
    "numeric",
    "integer",
    "date",
    "datetime",
    "hms"
  ),
  ...
) {
  new_class <- match.arg(new_class, several.ok = TRUE)
  stopifnot(length(new_class) == length(variable))
  args <- list(...)
  args$format <- clean_sep(args$format)
  if (length(variable) > 1) {
    for (i in seq_along(variable)) {
      data <- convert_to(data, variable[i], new_class[i], ...)
    }
    return(data)
  }
  if (identical(new_class, "character")) {
    data[[variable]] <- as.character(x = data[[variable]], ...)
    attr(data, "code_03_convert") <- c(
      attr(data, "code_03_convert"),
      setNames(list(expr(as.character(!!sym(variable)))), variable)
    )
  } else if (identical(new_class, "factor")) {
    data[[variable]] <- REDCapCAST::as_factor(x = data[[variable]])
    attr(data, "code_03_convert") <- c(
      attr(data, "code_03_convert"),
      setNames(list(expr(REDCapCAST::as_factor(!!sym(variable)))), variable)
    )
  } else if (identical(new_class, "numeric")) {
    data[[variable]] <- as.numeric(data[[variable]], ...)
    # This is the original, that would convert to character and then to numeric
    # resulting in all NAs, setting as.is = FALSE would result in a numeric
    # vector in order of appearance. Now it is acting like integer conversion
    # data[[variable]] <- as.numeric(type.convert(data[[variable]], as.is = TRUE, ...))
    attr(data, "code_03_convert") <- c(
      attr(data, "code_03_convert"),
      setNames(list(expr(as.numeric(!!sym(variable)))), variable)
    )
  } else if (identical(new_class, "integer")) {
    data[[variable]] <- as.integer(x = data[[variable]], ...)
    attr(data, "code_03_convert") <- c(
      attr(data, "code_03_convert"),
      setNames(list(expr(as.integer(!!sym(variable)))), variable)
    )
  } else if (identical(new_class, "date")) {
    data[[variable]] <- as.Date(
      x = clean_date(data[[variable]]),
      tryFormats = formats_date(),
      ...
    )
    attr(data, "code_03_convert") <- c(
      attr(data, "code_03_convert"),
      setNames(
        list(expr(as.Date(
          clean_date(!!sym(variable)),
          origin = !!args$origin,
          format = clean_sep(!!args$format)
        ))),
        variable
      )
    )
  } else if (identical(new_class, "datetime")) {
    data[[variable]] <- as.POSIXct(
      x = data[[variable]],
      tryFormats = formats_datetime(),
      ...
    )
    attr(data, "code_03_convert") <- c(
      attr(data, "code_03_convert"),
      setNames(list(expr(as.POSIXct(!!sym(variable)))), variable)
    )
  } else if (identical(new_class, "hms")) {
    data[[variable]] <- hms::as_hms(x = data[[variable]])
    attr(data, "code_03_convert") <- c(
      attr(data, "code_03_convert"),
      setNames(list(expr(hms::as_hms(!!sym(variable)))), variable)
    )
  }
  return(data)
}

#' Recognised date formats to try for conversion
#'
#' @returns vector of recognised formats
#' @export
#'
#' @examples
#' as.Date(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20"),tryFormats=formats_date())
#' as.Date(c("02-01-1992 01:00:20", "02-06-1992 03:00:20", "05-01-1992 01:20:20", "09-01-1992 08:20:20", "02-01-1999 21:20:20", "12-01-1992 03:02:20"),tryFormats=formats_date())
#' as.Date(c("02-01-1992", "02-06-1992", "05-01-1992", "09-01-1992", "02-01-1999", "12-01-1992"),tryFormats=formats_date())
#' as.Date(c("02-01-1992", "02-06-1992", "05-01-1992", "09-01-1992", "02-01-1999", "12-01-1992"),tryFormats=formats_date())
#' as.Date(c("02.01.1992", "02.06.1992", "05.01.1992", "09.01.1992", "02.01.1999", "12.01.1992"),tryFormats=formats_date())
#' as.Date(c("02/01/1992", "02/06/1992", "05/01/1992", "09/01/1992", "02/01/1999", "12/01/1992"),tryFormats=formats_date())
#' as.Date(c("1992-02-01", "1992-02-06", "1992-05-01", "1992-09-01", "1999-02-01", "1992-12-01"),tryFormats=formats_date())
#' as.Date(c("1992/02/01", "1992/02/06", "1992/05/01", "1992/09/01", "1999/02/01", "1992/12/01"),tryFormats=formats_date())
formats_date <- function() {
  c("%d-%m-%Y", "%Y-%m-%d", "%d/%m/%Y", "%Y/%m/%d", "%d.%m.%Y")
}

#' Recognised datetime formats to try for conversion
#'
#' @returns vector of recognised datetime formats to try for conversion
#' @export
#'
#' @examples
#' as.POSIXct(c("02-01-1992 01:00:20", "02-06-1992 03:00:20", "05-01-1992 01:20:20", "09-01-1992 08:20:20", "02-01-1999 21:20:20", "12-01-1992 03:02:20"),tryFormats=formats_datetime())
#' as.POSIXct(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20"),tryFormats=formats_datetime())
formats_datetime <- function() {
  c(
    "%d-%m-%Y %H:%M:%OS",
    "%Y-%m-%d %H:%M:%OS",
    "%d/%m/%Y %H:%M:%OS",
    "%Y/%m/%d %H:%M:%OS",
    "%d.%m.%Y %H:%M:%OS",
    "%d-%m-%Y %H:%M",
    "%Y-%m-%d %H:%M",
    "%d/%m/%Y %H:%M",
    "%Y/%m/%d %H:%M",
    "%d.%m.%Y %H:%M",
    "%d-%m-%Y",
    "%Y-%m-%d",
    "%d/%m/%Y",
    "%Y/%m/%d",
    "%d.%m.%Y"
  )
}


#' Get variable(s) to convert
#'
#' @param vars variables, output from summary_vars() function
#' @param classes_input List of inputs containing new classes
#'
#' @return a `data.table`.
#' @noRd
#'
#' @importFrom data.table data.table as.data.table
#'
#' @examples
#' # 2 variables to convert
#' new_classes <- list(
#'   "Sepal.Length" = "numeric",
#'   "Sepal.Width" = "numeric",
#'   "Petal.Length" = "character",
#'   "Petal.Width" = "numeric",
#'   "Species" = "character"
#' )
#' get_vars_to_convert(summary_vars(iris), new_classes)
#'
#'
#' # No changes
#' new_classes <- list(
#'   "Sepal.Length" = "numeric",
#'   "Sepal.Width" = "numeric",
#'   "Petal.Length" = "numeric",
#'   "Petal.Width" = "numeric",
#'   "Species" = "factor"
#' )
#' get_vars_to_convert(summary_vars(iris), new_classes)
#'
#' # Not set = NA or ""
#' new_classes <- list(
#'   "Sepal.Length" = NA,
#'   "Sepal.Width" = NA,
#'   "Petal.Length" = NA,
#'   "Petal.Width" = NA,
#'   "Species" = NA
#' )
#' get_vars_to_convert(summary_vars(iris), new_classes)
#'
#' # Set for one var
#' new_classes <- list(
#'   "Sepal.Length" = "",
#'   "Sepal.Width" = "",
#'   "Petal.Length" = "",
#'   "Petal.Width" = "",
#'   "Species" = "character"
#' )
#' get_vars_to_convert(summary_vars(iris), new_classes)
#'
#' new_classes <- list(
#'   "mpg" = "character",
#'   "cyl" = "numeric",
#'   "disp" = "character",
#'   "hp" = "numeric",
#'   "drat" = "character",
#'   "wt" = "character",
#'   "qsec" = "numeric",
#'   "vs" = "character",
#'   "am" = "numeric",
#'   "gear" = "character",
#'   "carb" = "integer"
#' )
#' get_vars_to_convert(summary_vars(mtcars), new_classes)
get_vars_to_convert <- function(vars, classes_input) {
  vars <- data.table::as.data.table(vars)
  classes_input <- data.table::data.table(
    name = names(classes_input),
    class_to_set = unlist(classes_input, use.names = FALSE),
    stringsAsFactors = FALSE
  )
  classes_input <- classes_input[!is.na(class_to_set) & class_to_set != ""]
  classes_df <- merge(x = vars, y = classes_input, by = "name")
  classes_df <- classes_df[!is.na(class_to_set)]
  classes_df[class != class_to_set]
}


#' gsub wrapper for piping with default values for separator substituting
#'
#' @param data character vector
#' @param old.sep old separator
#' @param new.sep new separator
#'
#' @returns character vector
#' @export
#'
clean_sep <- function(data, old.sep = "[-.,/]", new.sep = "-") {
  gsub(old.sep, new.sep, data)
}

#' Attempts at applying uniform date format
#'
#' @param data character string vector of possible dates
#'
#' @returns character string
#' @export
#'
clean_date <- function(data) {
  data |>
    clean_sep() |>
    sapply(\(.x) {
      if (is.na(.x)) {
        .x
      } else {
        strsplit(.x, "-") |>
          unlist() |>
          lapply(\(.y) {
            if (nchar(.y) == 1) paste0("0", .y) else .y
          }) |>
          paste(collapse = "-")
      }
    }) |>
    unname()
}
#


########
#### Current file: /Users/au301842/FreesearchR/R//utils-labels.R 
########

# =============================================================================
# Column Label Utilities
#
# Coded with help from Claude to save time.
# Could be seperated for its own package.
# =============================================================================

#' Extract column labels from a data frame
#'
#' @param df A data frame.
#' @return A named character vector of label strings (only labelled columns included).
#' @export
extract_labels <- function(df) {
  if (!is.data.frame(df)) stop("`df` must be a data frame.", call. = FALSE)

  labels <- vapply(df, function(col) {
    lbl <- attr(col, "label")
    if (is.null(lbl)) NA_character_ else as.character(lbl)
  }, FUN.VALUE = character(1))

  labels[!is.na(labels)]
}


#' Apply a named label vector to a data frame
#'
#' @param df A data frame.
#' @param labels A named character vector (names = column names, values = labels).
#'   Typically the output of [extract_labels()]. Labels for absent columns are
#'   silently ignored.
#' @return `df` with `"label"` attributes set on matching columns.
#' @export
apply_labels <- function(df, labels) {
  if (!is.data.frame(df)) stop("`df` must be a data frame.", call. = FALSE)
  if (!is.character(labels) || is.null(names(labels))) {
    stop("`labels` must be a named character vector.", call. = FALSE)
  }

  for (col in intersect(names(labels), names(df))) {
    attr(df[[col]], "label") <- labels[[col]]
  }

  df
}


#' Restore column labels using a reference data frame
#'
#' Convenience wrapper around [extract_labels()] + [apply_labels()]. Labels are
#' matched by column name; new columns in `df_modified` are left unchanged.
#'
#' @param df_modified A data frame whose columns should receive labels.
#' @param df_reference A data frame carrying the authoritative `"label"` attributes.
#' @return `df_modified` with labels restored on all columns present in `df_reference`.
#' @export
restore_labels <- function(df_modified, df_reference) {
  if (!is.data.frame(df_modified))  stop("`df_modified` must be a data frame.",  call. = FALSE)
  if (!is.data.frame(df_reference)) stop("`df_reference` must be a data frame.", call. = FALSE)

  apply_labels(df_modified, extract_labels(df_reference))
}


#' Evaluate an expression while preserving column labels
#'
#' Snapshots labels from `df` before evaluating `expr`, then reapplies them to
#' matching columns in the result. New columns created inside `expr` receive no
#' label automatically.
#'
#' @param df A data frame carrying `"label"` attributes.
#' @param expr An unquoted expression that transforms `df` and returns a data frame.
#' @return The data frame produced by `expr`, with original labels restored.
#' @export
with_labels <- function(df, expr) {
  if (!is.data.frame(df)) stop("`df` must be a data frame.", call. = FALSE)

  labels <- extract_labels(df)
  result <- eval(substitute(expr), parent.frame())

  if (!is.data.frame(result)) {
    stop("The expression passed to `with_labels()` must return a data frame.", call. = FALSE)
  }

  apply_labels(result, labels)
}


#' Print a tidy summary of column labels
#'
#' @param df A data frame.
#' @param missing_marker String used when a column has no label. Default: `"(no label)"`.
#' @return A `column / class / label` data frame, printed and returned invisibly.
#' @export
label_report <- function(df, missing_marker = "(no label)") {
  if (!is.data.frame(df)) stop("`df` must be a data frame.", call. = FALSE)
  if (!is.character(missing_marker) || length(missing_marker) != 1L) {
    stop("`missing_marker` must be a single character string.", call. = FALSE)
  }

  labels <- vapply(df, function(col) {
    lbl <- attr(col, "label")
    if (is.null(lbl)) missing_marker else as.character(lbl)
  }, FUN.VALUE = character(1))

  report <- data.frame(
    column = names(df),
    class  = vapply(df, function(x) paste(class(x), collapse = "/"), character(1)),
    label  = unname(labels),
    stringsAsFactors = FALSE
  )

  print(report, row.names = FALSE)
  invisible(report)
}


########
#### Current file: /Users/au301842/FreesearchR/R//validation.R 
########

# Description of warning with text description incl metric
# Color coded (green (OK) or yellow (WARNING))
# option to ignore/accept warnings ### to simplify things, this is gone for now ###
# Only show warnings based on performed analyses

## 250825
## Works in demo
## Not alert is printed in app interface
## I believe it comes down to the reactivity


########################################################################
############# Server and UI
########################################################################

#' @title Validation module
#'
#' @description Check that a dataset respect some validation expectations.
#'
#' @param id Module's ID.
#' @param max_height Maximum height for validation results element, useful if you have many rules.
#' @param ... Arguments passed to \code{actionButton} or \code{uiOutput} depending on display mode,
#'  you cannot use \code{inputId}/\code{outputId}, \code{label} or \code{icon} (button only).
#'
#' @return
#'  * UI: HTML tags that can be included in shiny's UI
#'  * Server: a \code{list} with two slots:
#'    + **status**: a \code{reactive} function returning the best status available between \code{"OK"}, \code{"Failed"} or \code{"Error"}.
#'    + **details**: a \code{reactive} function returning a \code{list} with validation details.
#' @export
#'
#' @rdname validation
#'
#' @example examples/validation_module_demo.R
validation_ui <- function(id, max_height = NULL, ...) {
  ns <- shiny::NS(id)

  max_height <- if (!is.null(max_height)) {
    paste0("overflow-y: auto; max-height:", htmltools::validateCssUnit(max_height), ";")
  }

  ui <- shiny::uiOutput(
    outputId = ns("results"),
    ...,
    style = max_height
  )

  htmltools::tagList(
    ui, datamods:::html_dependency_datamods()
  )
}

#' @export
#'
#' @param data a \code{reactive} function returning a \code{data.frame}.
#'
#' @rdname validation
#'
validation_server <- function(id,
                              data) {
  moduleServer(
    id = id,
    module = function(input, output, session) {
      valid_ui <- reactiveValues(x = NULL)

      data_r <- if (shiny::is.reactive(data)) data else shiny::reactive(data)

      shiny::observeEvent(
        data_r(),
        {
          to_validate <- data_r()
          if (is.reactivevalues(to_validate)) {
            to_validate <- reactiveValuesToList(to_validate)
          }
          if (!is.data.frame(to_validate)) {
            out <- lapply(
              to_validate,
              make_validation_alerts
            ) |>
              purrr::list_flatten()
          } else if (length(to_validate) > 0) {
            out <- make_validation_alerts(to_validate)
          } else {
            ## Defaulting to an emptu output vector
            out <- character()
          }
          valid_ui$x <- tagList(out)
        }
      )

      output$results <- renderUI({
        valid_ui$x
      })
    }
  )
}


########################################################################
############# Validation functions
########################################################################

#' Dimensions validation
#'
#' @param before data before
#' @param after data after
#' @param fun dimension function. ncol or nrow
#'
#' @returns data.frame
#'
dim_change_call <- function(before, after, fun) {
  if (!0 %in% c(dim(before), dim(after))) {
    n_before <- fun(before)
    n_after <- fun(after)
    n_out <- n_before - n_after
    p_after <- n_after / fun(before) * 100
    p_out <- 100 - p_after

    data.frame(
      n_before = n_before,
      n_after = n_after,
      n_out = n_out,
      p_after = p_after,
      p_out = p_out
    ) |>
      dplyr::mutate(
        dplyr::across(
          dplyr::where(
            is.numeric
          ),
          \(.y) round(.y, 0)
        )
      )
  } else {
    data.frame(NULL)
  }
}

#' Variable filter test wrapper
#'
#' @param before data before
#' @param after data after
#'
#' @returns vector
#'
#' @examples
#' vars_filter_validate(mtcars, mtcars[1:6])
#' vars_filter_validate(mtcars, mtcars[0])
vars_filter_validate <- function(before, after) {
  dim_change_call(before, after, ncol)
}

#' Observations filter test wrapper
#'
#' @param before data before
#' @param after data after
#'
#' @returns vector
#'
obs_filter_validate <- function(before, after) {
  dim_change_call(before, after, nrow)
}

#' Validate function of missingness in data
#'
#' @param data data set
#'
#' @returns data.frame
#' @export
#'
#' @examples
#' df <- mtcars
#' df[1, 2:4] <- NA
#' missings_validate(df)
missings_validate <- function(data) {
  if (!0 %in% dim(data)) {

    p_miss <- sum(is.na(data)) / prod(dim(data)) * 100
    data.frame(
      p_miss = p_miss
    ) |>
      dplyr::mutate(
        dplyr::across(
          dplyr::where(
            is.numeric
          ),
          \(.y) signif(.y, 2)
        )
      )
  } else {
    data.frame(NULL)
  }
}

#' Correlation pairs validation
#'
#' @param data data.frame
#'
#' @returns data.frame
#' @export
#'
#' @examples
#' # correlation_pairs(mtcars) |> corr_pairs_validate()
corr_pairs_validate <- function(data) {
  data_s <- if (shiny::is.reactive(data)) data() else data
  if (!0 %in% dim(data_s)) {

    n_pairs <- nrow(data_s)
    data.frame(
      n_pairs = n_pairs
    )
  } else {
    data.frame(NULL)
  }
}

#' MCAR validation based on a gtsummary table bady
#'
#' @param data data
#' @param outcome outcome variable
#'
#' @returns data.frame
#' @export
#'
mcar_validate <- function(data, outcome=NULL) {
  data_s <- if (shiny::is.reactive(data)) data() else data

  if (is.data.frame(data_s) && "p.value" %in% names(data_s) && !is.null(outcome)) {

    n_nonmcar <- sum(data_s["p.value"][!is.na(data_s["p.value"])] < 0.05)

    data.frame(
      n_nonmcar = n_nonmcar,
      outcome = outcome
    )
  } else {
    data.frame(NULL)
  }
}


########################################################################
############# Collected validation functions in a library-like function
########################################################################


#' Validation library
#'
#' @param name Index name
#'
#' @returns list
#'
#' @examples
#' validation_lib()
#' validation_lib("missings")
validation_lib <- function(name = NULL) {
  ls <- list(
    "obs_filter" = function(x, y) {
      ## Validation function for observations filter
      list(
        string = i18n$t("You removed {p_out} % of observations."),
        summary.fun = obs_filter_validate,
        summary.fun.args = list(
          before = x,
          after = y
        ),
        test.fun = function(x, var, cut) {
          test.var <- x[var]
          ifelse(test.var > cut, "warning", "succes")
        },
        test.fun.args = list(var = "p_out", cut = 50)
      )
    },
    "var_filter" = function(x, y) {
      ## Validation function for variables filter
      list(
        string = i18n$t("You removed {p_out} % of variables."),
        summary.fun = vars_filter_validate,
        summary.fun.args = list(
          before = x,
          after = y
        ),
        test.fun = function(x, var, cut) {
          test.var <- x[var]
          ifelse(test.var > cut, "warning", "succes")
        },
        test.fun.args = list(var = "p_out", cut = 50)
      )
    },
    "missings" = function(x) {
      ### Placeholder for missingness validation
      list(
        string = i18n$t("There is a total of {p_miss} % missing observations."),
        summary.fun = missings_validate,
        summary.fun.args = list(
          data = x
        ),
        test.fun = function(x, var, cut) {
          test.var <- x[var]
          ifelse(test.var > cut, "warning", "succes")
        },
        test.fun.args = list(var = "p_miss", cut = 30)
      )
    },
    "mcar" = function(x, y) {
      ### Placeholder for missingness validation
      list(
        string = i18n$t("There is a significant difference in data missingness in {n_nonmcar} {ifelse(n_nonmcar==1,'variable','variables')} grouped by the selected outcome/grouping variable {outcome}."),
        summary.fun = mcar_validate,
        summary.fun.args = list(
          data = x,
          outcome = y
        ),
        test.fun = function(x, var, cut) {
          test.var <- x[var]
          ifelse(test.var > cut, "warning", "succes")
        },
        test.fun.args = list(var = "n_nonmcar", cut = 0)
      )
    },
    "corr_pairs" = function(x) {
      ### Placeholder for missingness validation
      list(
        string = i18n$t("Data includes {n_pairs} pairs of highly correlated variables."),
        summary.fun = corr_pairs_validate,
        summary.fun.args = list(
          data = x
        ),
        test.fun = function(x, var, cut) {
          test.var <- x[var]
          ifelse(test.var > cut, "warning", "succes")
        },
        test.fun.args = list(var = "n_pairs", cut = 0)
      )
    }
  )

  if (!is.null(name)) {
    name <- match.arg(name, choices = names(ls))
    ls[[name]]
  } else {
    ls
  }
}


########################################################################
############# Validation creation
########################################################################

#' Create validation data.frame
#'
#' @param ls validation list
#' @param ... magic dots
#'
#' @returns data.frame
#' @export
#'
#' @examples
#' i18n <- shiny.i18n::Translator$new(translation_csvs_path = here::here("inst/translations"))
#' i18n$set_translation_language("en")
#' df_original <- mtcars
#' df_original[1, 2:4] <- NA
#' df_obs <- df_original |> dplyr::filter(carb == 4)
#' df_vars <- df_original[1:7]
#' val <- purrr::map2(
#'   .x = validation_lib(),
#'   .y = list(
#'     list(x = df_original, y = df_obs),
#'     list(x = df_original, y = df_vars),
#'     list(x = df_original)
#'   ),
#'   make_validation
#' )
#' val |> make_validation_alerts()
#'
#' val2 <- purrr::map2(
#'   .x = validation_lib()[2],
#'   .y = list(list(x = mtcars, y = mtcars[0])),
#'   make_validation
#' )
#' val2 |> make_validation_alerts()
#'
#' val3 <- make_validation(
#'   ls = validation_lib()[[2]],
#'   list(x = mtcars, y = mtcars[0])
#' )
make_validation <- function(ls, ...) {
  ls <- do.call(ls, ...)

  df <- do.call(ls$summary.fun, ls$summary.fun.args)

  if (!any(dim(df) == c(0))) {
    label <- with(df, {
      glue::glue(ls$string)
    })


    status <- do.call(ls$test.fun, modifyList(ls$test.fun.args, list(x = df)))

    data.frame(
      label = label,
      status = status[1]
    )
  } else {
    data.frame(NULL)
  }
}


#' Create alert from validation data.frame
#'
#' @param data input data
#'
#' @export
make_validation_alerts <- function(data) {

  if (is.data.frame(data)) {
    ls <- list(data)
  } else {
    ls <- data
  }

  lapply(
    X = ls,
    FUN = function(x) {

      if (!is.null(dim(x)) && !any(dim(x) == c(0))) {
        icon <- switch(x$status,
          "succes" = phosphoricons::ph("check", title = "OK"),
          "warning" = phosphoricons::ph("warning", title = "Warning")
        )

        shinyWidgets::alert(
          icon,
          htmltools::HTML(x$label),
          status = x$status,
          style = "margin-bottom: 10px; padding: 10px;"
        )
      } else {
        return(NULL)
      }
    }
  )
}


########
#### Current file: /Users/au301842/FreesearchR/R//version_check.R 
########

# version_check.R
#
# Runs a one-time version check at app startup and returns a ready-made
# shinyWidgets::alert() UI element that can be placed directly in the UI
# definition -- no server(), no renderUI(), no uiOutput() required.
#
# Because the check runs outside server(), it executes once when the app
# process starts, so the banner is present immediately on first render with
# no loading delay.
#
# Version detection uses two strategies, tried in order:
#   1. utils::packageVersion() -- works when the package is installed locally.
#   2. app_version argument    -- explicit fallback for environments where the
#      package is not installed (e.g. shinyapps.io). Pass the result of your
#      app_version() function here.
#
# Quick start:
#
#   # global.R (or top of app.R, before ui / server)
#   source("version_check.R")
#   version_banner <- check_app_version(
#     github_user = "your-github-username",
#     github_repo = "your-repo-name",
#     app_version = app_version()   # fallback for shinyapps.io
#   )
#
#   # ui.R -- drop the result anywhere in the UI tree
#   fluidPage(
#     version_banner,
#     ...
#   )
#
#   # Verbose / debug mode -- always show the banner:
#   version_banner <- check_app_version(
#     github_user = "your-github-username",
#     github_repo = "your-repo-name",
#     app_version = app_version(),
#     verbose     = TRUE
#   )

# -- Internal helpers ----------------------------------------------------------

#' Check internet connectivity
#'
#' @return Logical; TRUE if an internet connection is available.
.has_internet <- function() {
  tryCatch(
    {
      con <- url("https://api.github.com", open = "r")
      close(con)
      TRUE
    },
    error = function(e) FALSE
  )
}


#' Fetch the latest release version from a GitHub repository
#'
#' @param github_user GitHub username or organisation.
#' @param github_repo Repository name.
#'
#' @return A character string with the version tag (e.g. "1.2.0"), or NULL on
#'   failure.
.get_latest_github_version <- function(github_user, github_repo) {
  api_url <- sprintf(
    "https://api.github.com/repos/%s/%s/releases/latest",
    github_user,
    github_repo
  )

  tryCatch(
    {
      response <- readLines(url(api_url), warn = FALSE)
      json_text <- paste(response, collapse = "")

      tag <- regmatches(
        json_text,
        regexpr('"tag_name"\\s*:\\s*"([^"]+)"', json_text)
      )

      if (length(tag) == 0 || nchar(tag) == 0) {
        return(NULL)
      }

      # Strip a leading "v" if present (e.g. "v1.2.0" -> "1.2.0")
      sub('^"tag_name"\\s*:\\s*"v?([^"]+)"$', "\\1", tag)
    },
    error = function(e) NULL
  )
}


#' Resolve the current app version
#'
#' Tries two strategies in order:
#' \enumerate{
#'   \item \code{utils::packageVersion(package_name)} -- works when the package
#'     is installed locally (development, local \code{runApp()}).
#'   \item \code{app_version} argument -- an explicit version string supplied by
#'     the caller, e.g. from an \code{app_version()} function bundled with the
#'     app. Used on shinyapps.io where the package is not installed.
#' }
#'
#' @param package_name Name of the package / repository.
#' @param app_version  Optional fallback version string.
#'
#' @return A character string with the version (e.g. "1.1.0"), or NULL if
#'   neither strategy succeeds.
.resolve_app_version <- function(package_name, app_version = NULL) {
  # Strategy 1: installed package
  v <- tryCatch(
    as.character(utils::packageVersion(package_name)),
    error = function(e) NULL
  )
  if (!is.null(v)) {
    message("[version_check] Version source: installed package")
    return(v)
  }

  # Strategy 2: explicit fallback supplied by the caller
  if (!is.null(app_version)) {
    message("[version_check] Version source: app_version() fallback")
    return(as.character(app_version))
  }

  NULL
}


#' Build a shinyWidgets::alert() UI element for the version banner
#'
#' @param current          Current installed version string.
#' @param latest           Latest GitHub release version string, or NULL when
#'   the check could not complete (e.g. no internet).
#' @param update_available Logical; whether latest > current.
#' @param github_user      GitHub username / organisation.
#' @param github_repo      Repository name.
#'
#' @return A \code{shinyWidgets::alert()} UI element.
.build_version_alert <- function(
  current,
  latest,
  update_available,
  github_user,
  github_repo
) {
  repo_url <- sprintf(
    "https://github.com/%s/%s/releases/latest",
    github_user,
    github_repo
  )

  if (is.null(latest)) {
    # Version check could not complete (no internet or API failure)
    return(
      shinyWidgets::alert(
        tags$b("Version check failed. "),
        sprintf(
          "Running version %s. Could not reach GitHub to check for updates.",
          current
        ),
        status = "warning",
        dismissible = TRUE
      )
    )
  }

  changelog_link <- a(
    href = paste0(
      "https://github.com/",
      github_user,
      "/",
      github_repo,
      "/releases"
    ),
    target = "_blank",
    "View recent changes."
  )

  if (update_available) {
    shinyWidgets::alert(
      tags$b("Update available! "),
      sprintf(
        "You are running version %s. Version %s is available on GitHub.",
        current,
        latest
      ),
      " ",
      tags$a(href = repo_url, target = "_blank", "View release."),
      " ",
      changelog_link,
      status = "warning",
      dismissible = TRUE
    )
  } else {
    # Up to date -- only shown in verbose mode
    shinyWidgets::alert(
      tags$b("Up to date. "),
      sprintf(
        "You are running version %s, which matches the latest release (%s).",
        current,
        latest
      ),
      " ",
      changelog_link,
      status = "success",
      dismissible = TRUE
    )
  }
}


# -- Public API ----------------------------------------------------------------

#' Run a startup version check and return a banner UI element
#'
#' Call this \strong{outside} \code{server()} -- typically in
#' \code{global.R} or at the top of \code{app.R} -- and embed the returned
#' value directly in your UI definition. Because the check runs at startup
#' the banner is present on first render with no loading delay, and no
#' \code{uiOutput()} / \code{renderUI()} wiring is needed.
#'
#' \strong{Normal mode} (\code{verbose = FALSE}): returns a banner only when
#' a newer version is available or when the check fails. Returns \code{NULL}
#' when the app is up to date (Shiny silently ignores \code{NULL} in the UI).
#'
#' \strong{Verbose / debug mode} (\code{verbose = TRUE}): always returns a
#' banner -- including a success banner when up to date -- so you can confirm
#' the check ran and inspect both version strings during development.
#'
#' @param github_user  GitHub username or organisation that owns the repository.
#' @param github_repo  Repository name. Also used as the package name for
#'   \code{utils::packageVersion()}.
#' @param app_version  Optional fallback version string for environments where
#'   the package is not installed (e.g. shinyapps.io). Pass the result of your
#'   \code{app_version()} function here. Ignored when \code{packageVersion()}
#'   succeeds.
#' @param verbose      Logical; if \code{TRUE} a banner is always returned.
#'   Defaults to \code{FALSE}.
#'
#' @return A \code{shinyWidgets::alert()} UI element, or \code{NULL} when there
#'   is nothing to show (up to date in non-verbose mode).
#'
#' @examples
#' \dontrun{
#' # global.R or top of app.R
#' source("version_check.R")
#' version_banner <- check_app_version(
#'   github_user = "my-org",
#'   github_repo = "my-shiny-app",
#'   app_version = app_version()   # fallback for shinyapps.io
#' )
#'
#' # ui.R
#' fluidPage(
#'   version_banner,
#'   # ... rest of UI
#' )
#'
#' # Verbose mode for development
#' version_banner <- check_app_version(
#'   github_user = "agdamsbo",
#'   github_repo = "FreesearchR",
#'   app_version = app_version(),
#'   verbose     = TRUE
#' )
#' }
check_app_version <- function(
  github_user,
  github_repo,
  app_version = NULL,
  verbose = FALSE
) {
  # -- 1. Resolve current version ----------------------------------------------
  local_version <- .resolve_app_version(github_repo, app_version)
  if (is.null(local_version)) {
    message(sprintf(
      "[version_check] Could not determine version for '%s' (package not installed and no app_version() fallback supplied).",
      github_repo
    ))
    return(NULL)
  }

  message(sprintf("[version_check] Current version: %s", local_version))

  # -- 2. Internet check -------------------------------------------------------
  if (!.has_internet()) {
    message("[version_check] No internet connection detected -- skipping.")

    if (verbose) {
      return(.build_version_alert(
        current = local_version,
        latest = NULL,
        update_available = FALSE,
        github_user = github_user,
        github_repo = github_repo
      ))
    }

    return(NULL)
  }

  # -- 3. Fetch latest GitHub release ------------------------------------------
  latest_version <- .get_latest_github_version(github_user, github_repo)
  if (is.null(latest_version)) {
    message("[version_check] Could not retrieve latest version from GitHub.")

    if (verbose) {
      return(.build_version_alert(
        current = local_version,
        latest = NULL,
        update_available = FALSE,
        github_user = github_user,
        github_repo = github_repo
      ))
    }

    return(NULL)
  }

  message(sprintf("[version_check] Latest GitHub release: %s", latest_version))

  # -- 4. Compare versions -----------------------------------------------------
  update_available <- numeric_version(latest_version) >
    numeric_version(local_version)

  if (update_available) {
    message(sprintf(
      "[version_check] Update available: %s -> %s",
      local_version,
      latest_version
    ))
  } else {
    message(sprintf("[version_check] App is up to date (%s).", local_version))
  }

  # -- 5. Return banner --------------------------------------------------------
  # An update was found       -> always return a warning banner
  # Up to date + verbose      -> return a success banner
  # Up to date + not verbose  -> return NULL (Shiny ignores NULL in the UI)
  # -- 5. Return banner with changelog link ------------------------------------
  if (update_available || verbose) {
    # Build the base banner
    banner <- .build_version_alert(
      current = local_version,
      latest = latest_version,
      update_available = update_available,
      github_user = github_user,
      github_repo = github_repo
    )

    return(banner)
  } else {
    NULL
  }
}


########
#### Current file: /Users/au301842/FreesearchR/R//visual_summary.R 
########

#' Data correlations evaluation module
#'
#' @param id id
#'
#' @name visual-summary
#' @returns Shiny ui module
#' @export
#'
visual_summary_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::plotOutput(outputId = ns("visual_plot"), height = "70vh")
  )
}

#' Visual summary server
#'
#' @param data_r reactive data
#' @param ... passed on to the visual_summary() function
#'
#' @name visual-summary
#' @returns shiny server
#' @export
#'
visual_summary_server <- function(id,
                                  data_r = shiny::reactive(NULL),
                                  ...) {
  shiny::moduleServer(
    id = id,
    module = function(input, output, session) {
      # ns <- session$ns
      rv <- shiny::reactiveValues(data = NULL)

      shiny::bindEvent(shiny::observe({
        data <- data_r()
        rv$data <- data
        # vars_num <- vapply(data, \(.x){
        #   is.numeric(.x) || is_datetime(.x)
        # }, logical(1))
        # vars_num <- names(vars_num)[vars_num]
        # shinyWidgets::updateVirtualSelect(
        #   inputId = "variable",
        #   choices = vars_num,
        #   selected = if (isTruthy(input$variable)) input$variable else vars_num[1]
        # )
      }), data_r(), input$hidden)

      # datar <- if (is.reactive(data)) data else reactive(data)


      # apexcharter::renderApexchart({
      #   missings_apex_plot(datar(), ...)
      # })
      output$visual_plot <- shiny::renderPlot(expr = {
        visual_summary(data = rv$data, na.label = i18n$t("Missings"), legend.title = i18n$t("Class"), ylab = i18n$t("Observations"), ...)
      })
    }
  )
}


#' Visual summary modal
#'
#' @param title title
#' @param easyClose easyClose
#' @param size modal size
#' @param footer modal footer
#' @param ... ignored
#'
#' @name visual-summary
#'
#' @returns shiny modal
#' @export
#'
modal_visual_summary <- function(id,
                                 title = "Visual overview of data classes and missing observations",
                                 easyClose = TRUE,
                                 size = "xl",
                                 footer = NULL,
                                 ...) {
  showModal(modalDialog(
    title = tagList(title, datamods:::button_close_modal()),
    visual_summary_ui(id = id),
    easyClose = easyClose,
    size = size,
    footer = footer
  ))
}


## Slow with many observations...

#' Plot missings and class with apexcharter. Not in use with FreesearchR.
#'
#' @param data data frame
#' @name visual-summary
#'
#' @returns An [apexchart()] `htmlwidget` object.
#' @export
#'
missings_apex_plot <- function(data, animation = FALSE, ...) {
  l <- data_summary_gather(data, ...)

  df_plot <- l$data

  out <- apexcharter::apex(
    data = df_plot,
    type = "heatmap",
    mapping = apexcharter::aes(x = variable, y = rows, fill = valueType_num),
    ...
  ) |>
    apexcharter::ax_stroke(width = NULL) |>
    apexcharter::ax_plotOptions(
      heatmap = apexcharter::heatmap_opts(
        radius = 0,
        enableShades = FALSE,
        colorScale = list(
          ranges = l$labels
        ),
        useFillColorAsStroke = TRUE
      )
    ) |>
    apexcharter::ax_dataLabels(enabled = FALSE) |>
    apexcharter::ax_tooltip(
      enabled = FALSE,
      intersect = FALSE
    )

  if (!isTRUE(animation)) {
    out <- out |>
      apexcharter::ax_chart(animations = list(enabled = FALSE))
  }

  out
}



#' Ggplot2 data summary visualisation based on visdat::vis_dat.
#'
#' @param data data
#' @param ... optional arguments passed to data_summary_gather()
#' @param legend.title Legend title
#' @param ylab Y axis label
#'
#' @name visual-summary
#'
#' @returns ggplot2 object
#' @export
#'
visual_summary <- function(data, legend.title = NULL, ylab = "Observations", ...) {
  l <- data_summary_gather(data, ...)

  if (is.null(legend.title)) {
    legend.title <- l$summary.fun
  }

  df <- l$data

  df$valueType <- factor(df$valueType, levels = names(l$colors))
  df$variable <- factor(df$variable, levels = unique_short(names(data)))

  ggplot2::ggplot(data = df, ggplot2::aes(x = variable, y = rows)) +
    ggplot2::geom_raster(ggplot2::aes(fill = valueType)) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(
      angle = 45,
      vjust = 0, hjust = 1
    )) +
    ggplot2::scale_fill_manual(values = l$colors) +
    ggplot2::labs(x = "", y = ylab) +
    ggplot2::scale_y_reverse() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(hjust = 0.5)) +
    ggplot2::guides(colour = "none") +
    ggplot2::guides(fill = ggplot2::guide_legend(title = legend.title)) +
    # change the limits etc.
    # ggplot2::guides(fill = ggplot2::guide_legend(title = guide.lab)) +
    # add info about the axes
    ggplot2::scale_x_discrete(position = "top") +
    ggplot2::theme(axis.text.x = ggplot2::element_text(hjust = 0)) +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      text = ggplot2::element_text(size = 18),
      plot.title = ggplot2::element_blank()
    )
}

#' Data summary for printing visual summary
#'
#' @param data data.frame
#' @param palette.fun optionally use specific palette functions. First argument
#' has to be the length.
#' @param summary.fun fun for summarising
#' @param na.label label for NA
#' @param ... overflow
#'
#' @returns data.frame
#' @export
#'
#' @examples
#' mtcars |> data_summary_gather() |> names()
data_summary_gather <- function(data, summary.fun = class, palette.fun = viridisLite::viridis, na.label = "NA", ...) {
  df_plot <- setNames(data, unique_short(names(data))) |>
    purrr::map_df(\(x){
      ifelse(is.na(x),
        yes = NA,
        no = glue::glue_collapse(summary.fun(x),
          sep = "\n"
        )
      )
    }) |>
    dplyr::mutate(rows = dplyr::row_number()) |>
    tidyr::pivot_longer(
      cols = -rows,
      names_to = "variable", values_to = "valueType", values_transform = list(valueType = as.character)
    ) |>
    dplyr::arrange(rows, variable, valueType)


  df_plot$valueType_num <- df_plot$valueType |>
    forcats::as_factor() |>
    as.numeric()

  df_plot$valueType[is.na(df_plot$valueType)] <- na.label
  df_plot$valueType_num[is.na(df_plot$valueType_num)] <- max(df_plot$valueType_num, na.rm = TRUE) + 1

  labels <- setNames(unique(df_plot$valueType_num), unique(df_plot$valueType)) |> sort()

  if (any(df_plot$valueType == na.label)) {
    colors <- setNames(c(palette.fun(length(labels) - 1), "#999999"), names(labels))
  } else {
    colors <- setNames(palette.fun(length(labels)), names(labels))
  }


  label_list <- labels |>
    purrr::imap(\(.x, .i){
      list(
        from = .x,
        to = .x,
        color = colors[[.i]],
        name = .i
      )
    }) |>
    setNames(NULL)

  list(data = df_plot, colors = colors, labels = label_list, summary.fun = deparse(substitute(summary.fun)))
}



#' Create unique short names of character vector items based on index
#'
#' @description
#' The function will prefer original names, and only append index to long
#' strings.
#'
#'
#' @param data character vector
#' @param max maximum final name length
#'
#' @returns character vector
#' @export
#'
#' @examples
#' c("kahdleidnsallskdj", "hej") |> unique_short()
unique_short <- function(data, max = 15) {
  purrr::imap(data, \(.x, .i){
    if (nchar(.x) > max) {
      glue::glue("{substr(.x,1,(max-(nchar(.i)+1)))}_{.i}")
    } else {
      .x
    }
  }) |> unlist()
}


########
#### Current file: /Users/au301842/FreesearchR/R//wide2long.R 
########

#' Alternative pivoting method for easily pivoting based on name pattern
#'
#' @description
#' This function requires and assumes a systematic naming of variables.
#' For now only supports one level pivoting. Adding more levels would require
#' an added "ignore" string pattern or similarly. Example 2.
#'
#'
#' @param data data
#' @param pattern pattern(s) to match. Character vector of length 1 or more.
#' @param type type of match. can be one of "prefix","infix" or "suffix".
#' @param id.col ID column. Will fill ID for all. Column name or numeric index.
#' Default is "1", first column.
#' @param instance.name name of the instance. Default is "instance".
#'
#' @returns data.frame
#' @export
#'
#' @examples
#' data.frame(
#'   1:20, sample(70:80, 20, TRUE),
#'   sample(70:100, 20, TRUE),
#'   sample(70:100, 20, TRUE),
#'   sample(170:200, 20, TRUE)
#' ) |>
#'   setNames(c("id", "age", "weight_0", "weight_1", "height_1")) |>
#'   wide2long(pattern = c("_0", "_1"), type = "suffix")
#' data.frame(
#'   1:20, sample(70:80, 20, TRUE),
#'   sample(70:100, 20, TRUE),
#'   sample(70:100, 20, TRUE),
#'   sample(170:200, 20, TRUE)
#' ) |>
#'   setNames(c("id", "age", "weight_0", "weight_a_1", "height_b_1")) |>
#'   wide2long(pattern = c("_0", "_1"), type = "suffix")
#' # Optional filling of missing values by last observation carried forward
#' # Needed for mmrm analyses
#' long_missings |>
#'   # Fills record ID assuming none are missing
#'   tidyr::fill(record_id) |>
#'   # Grouping by ID for the last step
#'   dplyr::group_by(record_id) |>
#'   # Filling missing data by ID
#'   tidyr::fill(names(long_missings)[!names(long_missings) %in% new_names]) |>
#'   # Remove grouping
#'   dplyr::ungroup()
wide2long <- function(
    data,
    pattern,
    type = c("prefix", "infix", "suffix"),
    id.col = 1,
    instance.name = "instance") {
  type <- match.arg(type)

  ## Give the unique suffix names to use for identifying repeated measures
  # suffixes <- c("_0", "_1")

  ## If no ID column is present, one is added
  if (id.col == "none" | is.null(id.col)) {
    data <- stats::setNames(
      data.frame(seq_len(nrow(data)), data),
      make.names(c("id", names(data)), unique = TRUE)
    )
    id.col <- 1
  }

  ## Relevant columns are determined based on suffixes
  cols <- names(data)[grepl_fix(names(data), pattern = pattern, type = type)]

  ## New colnames are created by removing suffixes
  new_names <- unique(gsub(paste(pattern, collapse = "|"), "", cols))

  out <- split(data, seq_len(nrow(data))) |> # Splits dataset by row
    # Starts data modifications for each subject
    lapply(\(.x){
      ## Pivots data with repeated measures as determined by the defined suffixes
      long_ls <- split.default(
        # Subset only repeated data
        .x[cols],
        # ... and split by meassure
        gsub(paste(new_names, collapse = "|"), "", cols)
      ) |>
        # Sort data by order of given suffixes to ensure chronology
        sort_by(pattern) |>
        # New colnames are applied
        lapply(\(.y){
          setNames(
            .y,
            gsub(paste(pattern, collapse = "|"), "", names(.y))
          )
        })

      # Subsets non-pivotted data (this is assumed to belong to same )
      single <- .x[-match(cols, names(.x))]

      # Extends with empty rows to get same dimensions as long data
      single[(nrow(single) + 1):length(long_ls), ] <- NA

      # Fills ID col
      single[id.col] <- single[1, id.col]

      # Everything is merged together
      merged <- dplyr::bind_cols(
        single,
        # Instance names are defined as suffixes without leading non-characters
        REDCapCAST::as_factor(data.frame(gsub(
          "^[^[:alnum:]]+", "",
          names(long_ls)
        ))),
        dplyr::bind_rows(long_ls)
      )

      # Ensure unique new names based on supplied
      colnames(merged) <- make.names(
        c(
          names(single),
          instance.name,
          names(merged)[(NCOL(single) + 2):NCOL(merged)]
        ),
        unique = TRUE
      )

      merged
    }) |> dplyr::bind_rows()

  rownames(out) <- NULL

  out
}


#' Matches pattern to vector based on match type
#'
#' @param data vector
#' @param pattern pattern(s) to match. Character vector of length 1 or more.
#' @param type type of match. can be one of "prefix","infix" or "suffix".
#'
#' @returns logical vector
#' @export
#'
#' @examples
#' c("id", "age", "weight_0", "weight_1") |> grepl_fix(pattern = c("_0", "_1"), type = "suffix")
grepl_fix <- function(data, pattern, type = c("prefix", "infix", "suffix")) {
  type <- match.arg(type)

  if (type == "prefix") {
    grepl(paste0("^(", paste(pattern, collapse = "|"), ")*"), data)
  } else if (type == "suffix") {
    grepl(paste0("*(", paste(pattern, collapse = "|"), ")$"), data)
  } else if (type == "infix") {
    grepl(paste0("*(", paste(pattern, collapse = "|"), ")*"), data)
  }
}


########
#### Current file: /Users/au301842/FreesearchR/R//zzz.R 
########

# .onLoad <- function(libname, pkgname) {
#   # Load translations folder
#   i18n_path <- system.file("translations", package = "FreesearchR")
#
#   library(shiny.i18n)
#
#   suppressWarnings({
#     ## Translation init
#     i18n <- shiny.i18n::Translator$new(translation_csvs_path = i18n_path)
#
#     i18n$set_translation_language("en")
#   })
#
#   # Your initialization code here
#   packageStartupMessage("FreesearchR loaded successfully!")
# }


########
#### Current file: /Users/au301842/FreesearchR/dev/header_include.R 
########

header_include <- function(){
  shiny::tags$head(
    includeHTML("www/umami-app.html"),
    tags$link(rel = "stylesheet", type = "text/css", href = "style.css"),
    tags$script(src="scripts.js"))
}


########
#### Current file: /Users/au301842/FreesearchR/dev/dev_banner.R 
########

dev_banner <- function(){
    NULL
      }


########
#### Current file: /Users/au301842/FreesearchR/app/globals.R 
########

## Setting global variables
INCLUDE_GLOBALENV <- get_config("INCLUDE_GLOBALENV", default = FALSE)
MISSINGNESS_CUTOFF <- get_config("MISSINGNESS_CUTOFF", default = 30)
DATA_LIMIT_DEFAULT <- get_config("DATA_LIMIT_DEFAULT", default = 10000)
DATA_LIMIT_UPPER <- get_config("DATA_LIMIT_UPPER", default = 100000)
DATA_LIMIT_LOWER <- get_config("DATA_LIMIT_LOWER", default = 1)
CHECK_APP_VERSION <- get_config("CHECK_APP_VERSION", default = FALSE)

## Loads folder passed to the docker container and mounted as below:
##
##    services:
##      shiny:
##        image: your-shiny-app
##      volumes:
##        - ./data:/app/data:ro
##
##  All files in the ./data/ folder is attempted loaded
load_folder()

## App version check

version_banner <- check_app_version("agdamsbo", "FreesearchR",app_version = app_version(),verbose=CHECK_APP_VERSION)


########
#### Current file: /Users/au301842/FreesearchR/app/ui.R 
########

# ns <- NS(id)




# Initial attempt at creating light and dark versions
light <- FreesearchR_theme()
dark <- FreesearchR_theme(
  bg = "#000",
  fg = "#fff"
)

# Fonts to consider:
# https://webdesignerdepot.com/17-open-source-fonts-youll-actually-love/

ui <- bslib::page_fixed(
  usei18n(i18n),
  ## Code formatting dependencies
  prismDependencies,
  # html_dependency_FreesearchR(),
  ## Version dependent header
  header_include(),
  ## This adds the actual favicon
  ## png and ico versions are kept for compatibility
  shiny::tags$head(tags$link(rel = "shortcut icon", href = "favicon.svg")),
  title = "FreesearchR",
  theme = light,
  shiny::useBusyIndicators(),
  shinyjs::useShinyjs(),
  shiny::div(
    id = "loading_page",
    # shiny::h1("Loading the FreesearchR app..."),
    shinybusy::add_busy_spinner(position = "full-page")
  ),
  shinyjs::hidden(
    shiny::div(
      id = "main_content",
      bslib::page_navbar(
        id = "main_panel",
        ui_elements("home"),
        ui_elements("import"),
        ui_elements("prepare"),
        ui_elements("describe"),
        ui_elements("visuals"),
        ui_elements("analyze"),
        ui_elements("download"),
        # bslib::nav_spacer(),
        # bslib::nav_panel(),
        # ui_elements$feedback,
        # ui_elements$docs,
        fillable = FALSE,
        footer = footer_ui(i18n)
      )
    )
  )
)


########
#### Current file: /Users/au301842/FreesearchR/app/server.R 
########

load_data <- function() {
  Sys.sleep(1)
  shinyjs::hide("loading_page")
  shinyjs::show("main_content")
}

# languages <- c("en", "da", "sw")

flags <- c(
  "https://cdn.rawgit.com/lipis/flag-icon-css/master/flags/4x3/dk.svg",
  "https://cdn.rawgit.com/lipis/flag-icon-css/master/flags/4x3/gb.svg",
  "https://cdn.rawgit.com/lipis/flag-icon-css/master/flags/4x3/tz.svg"
)


# is_local = is.na(Sys.getenv('SHINY_SERVER_VERSION', NA))

server <- function(input, output, session) {
  ## Listing files in www in session start to keep when ending and removing
  ## everything else.
  files.to.keep <- list.files("www/")

  ## This works in a minimal working example, but not here. Will investigate.
  #   shinyjs::runjs("var language =  window.navigator.userLanguage || window.navigator.language;
  # var shortLang = language.split('-')[0];
  # Shiny.onInputChange('browser_lang', shortLang);")

  load_data()

  ##############################################################################
  #########
  #########  Night mode (just very popular, not really needed)
  #########
  ##############################################################################

  # observeEvent(input$dark_mode,{
  #   session$setCurrentTheme(
  #   if (isTRUE(input$dark_mode)) dark else light
  # )})

  # observe({
  #   if(input$dark_mode==TRUE)
  #     session$setCurrentTheme(bs_theme_update(theme = custom_theme(version = 5)))
  #   if(input$dark_mode==FALSE)
  #     session$setCurrentTheme(bs_theme_update(theme = custom_theme(version = 5, bg = "#000",fg="#fff")))
  # })

  ##############################################################################
  #########
  #########  Setting reactive values
  #########
  ##############################################################################

  rv <- shiny::reactiveValues(
    list = list(),
    regression = NULL,
    missings = NULL,
    ds = NULL,
    local_temp = NULL,
    ready = NULL,
    test = "no",
    data_original = NULL,
    data_temp = NULL,
    data = NULL,
    data_variables = NULL,
    data_filtered = NULL,
    models = NULL,
    code = list(),
    corr_pairs = NULL
  )

  ##############################################################################
  #########
  #########  Validation data
  #########
  ##############################################################################

  rv_validations <- shiny::reactiveValues(
    obs_filter = NULL,
    var_filter = NULL,
    # missings = NULL,
    corr_pairs = NULL,
    mcar = NULL,
    validations = NULL
  )

  ##############################################################################
  #########
  #########  Internationalisation
  #########
  ##############################################################################

  rv_alerts <- shiny::reactiveValues(redcap_alert = NULL)

  # output$your_lang <- renderPrint(input$browser_lang)

  # output$language_select <- shiny::renderUI({
  #   shinyWidgets::pickerInput(
  #     inputId = "language_select",
  #     label = NULL,
  #     width = "fit",
  #     multiple = FALSE,
  #     selected = "en",
  #     choices = language_choices(),
  #     choicesOpt = list(
  #       content = mapply(
  #         language_choices(),
  #         flags,
  #         FUN = function(language, flagUrl) {
  #           HTML(paste(
  #             tags$img(src = flagUrl, width = 16, height = 12),
  #             tags$span(class = "flag-label", language)
  #           ))
  #         },
  #         SIMPLIFY = TRUE,
  #         USE.NAMES = FALSE
  #       )
  #     ),
  #     options = list(style = "language-toggle"),
  #     inline = TRUE
  #   )
  # })

  output$language_select <- shiny::renderUI({
    shiny::selectInput(
      inputId = "language_select",
      label = "",
      selected = "en",
      choices = language_choices(),
      # selectize = TRUE,
      width = "140px"
    )
  })

  shiny::observe({
    updateSelectInput(
      session,
      "language_select",
      choices = language_choices(),
      selected = input$browser_lang
    )
  })

  ## All updates on language change collected
  shiny::observeEvent(input$language_select, {
    ## Update language
    update_lang(language = input$language_select, session)
    # browser()
    ## Update source selection
    ## radioGroupButtons were used before introduction of translations, but does
    ## not render correctly after. Saved for possible future solution
    # updateRadioGroupButtons(
    #   session=session,
    #   inputId = "source",
    #   choices = setNames(
    #     c(
    #       "file", "redcap", "env"
    #     ),
    #     c(
    #       i18n$t("File upload"),
    #       i18n$t("REDCap server export"),
    #       i18n$t("Local or sample data")
    #     )
    #   ),
    #   selected = "file"
    # )

    if (isTruthy(INCLUDE_GLOBALENV)) {
      env_label <- i18n$t("Local or sample data")
      output$data_sample_text <- shiny::renderUI(shiny::helpText(
        i18n$t(
          "Upload a file, get data directly from REDCap or use local or sample data."
        )
      ))
      source_select <- "env"
    } else {
      env_label <- i18n$t("Sample data")
      output$data_sample_text <- shiny::renderUI(shiny::helpText(
        i18n$t(
          "Upload a file, get data directly from REDCap or use sample data."
        )
      ))
      source_select <- "file"
    }

    shiny::updateSelectInput(
      inputId = "source",
      selected = source_select,
      choices = setNames(
        c("file", "redcap", "env"),
        c(
          i18n$t("File upload"),
          i18n$t("REDCap server export"),
          env_label
          # i18n$t("Local or sample data")
        )
      )
    )

    # output$intro_text <- renderUI(includeHTML(i18n$t("www/intro.html")))
  })

  shiny::observeEvent(input$language_select, {
    bslib::accordion_panel_update(
      id = "acc_chars",
      title = i18n$t("Settings"),
      target = "acc_pan_chars"
    )
    bslib::accordion_panel_update(
      id = "acc_cor",
      title = i18n$t("Settings"),
      target = "acc_pan_cor"
    )
    bslib::accordion_panel_update(
      id = "acc_mis",
      title = i18n$t("Settings"),
      target = "acc_pan_mis"
    )
  })

  output$redcap_warning <- shiny::renderUI({
    rv_alerts$redcap_alert
  })

  ##############################################################################
  #########
  #########  Data import section
  #########
  ##############################################################################

  shiny::observeEvent(input$source, {
    ## Alert rendered on server as links do not render if only on client
    if (input$source == "redcap") {
      rv_alerts$redcap_alert <- shinyWidgets::alert(
        id = "redcap_warning",
        status = "info",
        shiny::tags$h2(i18n$t(
          "Please be mindfull handling sensitive data"
        )),
        shiny::markdown(
          i18n$t(
            "The ***FreesearchR*** app only stores data for analyses, but please only use with sensitive data when running locally. [Read more here](https://agdamsbo.github.io/FreesearchR/#run-locally-on-your-own-machine)."
          )
        ),
        # shiny::HTML(i18n$t("<p>The <em><strong>FreesearchR</strong></em> app only stores data for analyses, but please only use with sensitive data when running locally. <a href='https://agdamsbo.github.io/FreesearchR/#run-locally-on-your-own-machine'>Read more here</a></p>")),
        dismissible = FALSE
      )
    }
  })

  data_file <- import_file_server(
    id = "file_import",
    show_data_in = "popup",
    trigger_return = "change",
    return_class = "data.frame"
    ## Added data.frame size limit (number of cells), rows are dropped to fit
  )

  shiny::observeEvent(data_file$data(), {
    shiny::req(data_file$data())
    rv$data_temp <- data_file$data()
    rv$code <- modifyList(x = rv$code, list(import = data_file$code()))
  })

  from_redcap <- m_redcap_readServer(id = "redcap_import")

  shiny::observeEvent(from_redcap$data(), {
    rv$data_temp <- from_redcap$data()
    rv$code <- modifyList(x = rv$code, list(import = from_redcap$code()))
  })

  # from_env <- datamods::import_globalenv_server(
  from_env <- import_globalenv_server(
    id = "env",
    trigger_return = "change",
    btn_show_data = FALSE,
    reset = reactive(input$hidden),
    limit_data = DATA_LIMIT_UPPER
  )

  shiny::observeEvent(from_env$data(), {
    shiny::req(from_env$data())

    rv$data_temp <- from_env$data()
    rv$code <- modifyList(x = rv$code, list(import = from_env$name()))
  })

  visual_summary_server(
    id = "initial_summary",
    data_r = shiny::reactive({
      shiny::req(rv$data_temp)
      default_parsing(rv$data_temp)
    }),
    palette.fun = FreesearchR_palette
  )

  observeEvent(input$modal_initial_view, {
    tryCatch(
      {
        modal_visual_summary(
          id = "initial_summary",
          footer = NULL,
          size = "xl",
          title = i18n$t("Data classes and missing observations")
        )
      },
      error = function(err) {
        showNotification(
          paste(
            i18n$t("We encountered the following error showing missingness:"),
            err
          ),
          type = "error"
        )
      }
    )
  })

  output$import_var <- shiny::renderUI({
    shiny::req(rv$data_temp)

    preselect <- names(rv$data_temp)[
      sapply(rv$data_temp, missing_fraction) <= (input$complete_cutoff / 100)
    ]

    shinyWidgets::virtualSelectInput(
      inputId = "import_var",
      label = "Select variables to include",
      selected = preselect,
      choices = names(rv$data_temp),
      updateOn = "change",
      multiple = TRUE,
      search = TRUE,
      showValueAsTags = TRUE
    )
  })

  output$data_loaded <- shiny::reactive({
    !is.null(rv$data_temp)
  })

  shiny::observeEvent(input$source, {
    rv$data_temp <- NULL
    rv$code <- modifyList(x = rv$code, list(import = NULL))
  })

  shiny::outputOptions(output, "data_loaded", suspendWhenHidden = FALSE)

  shiny::observeEvent(
    eventExpr = list(input$import_var, input$complete_cutoff, rv$data_temp),
    handlerExpr = {
      shiny::req(rv$data_temp)
      shiny::req(input$import_var)
      # browser()
      temp_data <- rv$data_temp
      if (all(input$import_var %in% names(temp_data))) {
        temp_data <- temp_data |> dplyr::select(input$import_var)
      } else {
        rv$data_original <- temp_data <- NULL
      }

      if (!is.null(temp_data)) {
        rv$data_original <- temp_data |>
          default_parsing()
      }
    },
    ignoreNULL = FALSE
  )

  shiny::observeEvent(
    eventExpr = list(input$import_var, input$complete_cutoff, rv$data_temp),
    handlerExpr = {
      shiny::req(rv$data_temp)
      shiny::req(input$import_var)
      # browser()

      rv$code$import <- rv$code$import |>
        expression_string(assign.str = "df <-")

      rv$code$format <- list(
        "df",
        rlang::expr(dplyr::select(dplyr::all_of(
          !!input$import_var
        ))),
        rlang::call2(.fn = "default_parsing", .ns = "FreesearchR")
      ) |>
        lapply(expression_string) |>
        pipe_string() |>
        expression_string(assign.str = "df <-")

      rv$code$filter <- NULL
      rv$code$modify <- NULL
    },
    ignoreNULL = FALSE
  )

  output$data_info_import <- shiny::renderUI({
    shiny::req(rv$data_original)
    data_description(rv$data_original)
  })

  ## Activating action buttons on data imported
  shiny::observeEvent(list(rv$data_original, rv$data), {
    if (is.null(rv$data_original) | NROW(rv$data_original) == 0) {
      shiny::updateActionButton(inputId = "act_start", disabled = TRUE)
      shiny::updateActionButton(inputId = "modal_browse", disabled = TRUE)
      shiny::updateActionButton(
        inputId = "modal_visual_overview",
        disabled = TRUE
      )
      shiny::updateActionButton(inputId = "act_eval", disabled = TRUE)
      # shiny::updateActionButton(inputId = "act_miss", disabled = TRUE)

      # bslib::nav_hide(id = "main_panel",
      #                   target = "nav_visuals")
    } else {
      shiny::updateActionButton(inputId = "act_start", disabled = FALSE)
      shiny::updateActionButton(inputId = "modal_browse", disabled = FALSE)
      shiny::updateActionButton(
        inputId = "modal_visual_overview",
        disabled = FALSE
      )
      shiny::updateActionButton(inputId = "act_eval", disabled = FALSE)
      # shiny::updateActionButton(inputId = "act_miss", disabled = FALSE)

      # bslib::nav_show(id = "main_panel",
      #                 target = "nav_visuals")
    }
  })

  ### Activate edit buttons

  ## Modify factor
  shiny::observeEvent(list(rv$data_original, rv$data), {
    if (
      is.null(rv$data_original) |
        NROW(rv$data_original) == 0 |
        is.null(rv$data) |
        !any(sapply(rv$data, is.factor))
    ) {
      shiny::updateActionButton(inputId = "modal_update", disabled = TRUE)
    } else if (!is.null(rv$data) && any(sapply(rv$data, is.factor))) {
      shiny::updateActionButton(inputId = "modal_update", disabled = FALSE)
    }
  })

  ## Split string
  shiny::observeEvent(list(rv$data_original, rv$data), {
    if (
      is.null(rv$data_original) |
        NROW(rv$data_original) == 0 |
        is.null(rv$data) |
        !any(is_splittable(rv$data))
    ) {
      shiny::updateActionButton(inputId = "modal_string", disabled = TRUE)
    } else if (!is.null(rv$data) && any(is_splittable(rv$data))) {
      shiny::updateActionButton(inputId = "modal_string", disabled = FALSE)
    }
  })

  ##############################################################################
  #########
  #########  Data modification section
  #########
  ##############################################################################

  shiny::observeEvent(eventExpr = list(rv$data_original), handlerExpr = {
    shiny::req(rv$data_original)

    rv$data <- rv$data_original
  })

  ## For now this solution work, but I would prefer to solve this with the above
  shiny::observeEvent(
    input$reset_confirm,
    {
      if (isTRUE(input$reset_confirm)) {
        shiny::req(rv$data_original)
        rv$data <- rv$data_original
        rv$code$filter <- NULL
        rv$code$variables <- NULL
        rv$code$modify <- NULL
      }
    },
    ignoreNULL = TRUE
  )

  shiny::observeEvent(input$data_reset, {
    shinyWidgets::ask_confirmation(
      cancelOnDismiss = TRUE,
      inputId = "reset_confirm",
      title = i18n$t("Please confirm data reset!"),
      type = "warning",
      text = i18n$t("Sure you want to reset data? This cannot be undone."),
      btn_labels = c(i18n$t("Cancel"), i18n$t("Confirm"))
    )
  })

  #########
  #########  Modifications
  #########

  ## Using modified version of the datamods::cut_variable_server function
  ## Further modifications are needed to have cut/bin options based on class of variable
  ## Could be defined server-side

  output$data_info <- shiny::renderUI({
    shiny::req(data_filter())
    data_description(data_filter(), data_text = i18n$t("The filtered data"))
  })

  #########  Create factor

  shiny::observeEvent(
    input$modal_cut,
    modal_cut_variable("modal_cut", title = i18n$t("Create new factor"))
  )

  data_modal_cut <- cut_variable_server(
    id = "modal_cut",
    data_r = shiny::reactive(rv$data)
  )

  shiny::observeEvent(data_modal_cut(), {
    rv$data <- data_modal_cut()
    rv$code$modify[[length(rv$code$modify) + 1]] <- attr(rv$data, "code")
  })

  #########  Modify factor

  shiny::observeEvent(
    input$modal_update,
    # datamods::modal_update_factor(id = "modal_update", title = i18n$t("Reorder factor levels"))
    modal_update_factor(
      id = "modal_update",
      title = i18n$t("Reorder factor levels")
    )
  )

  # data_modal_update <- datamods::update_factor_server(
  data_modal_update <- update_factor_server(
    id = "modal_update",
    data_r = reactive(rv$data)
  )

  shiny::observeEvent(data_modal_update(), {
    shiny::removeModal()
    rv$data <- data_modal_update()
    rv$code$modify[[length(rv$code$modify) + 1]] <- attr(rv$data, "code")
  })

  #########  Split string

  shiny::observeEvent(
    input$modal_string,
    modal_string_split(
      id = "modal_string",
      title = i18n$t("Split a character string by a common delimiter")
    )
  )

  data_modal_string <- string_split_server(
    id = "modal_string",
    data_r = reactive(rv$data)
  )

  shiny::observeEvent(data_modal_string(), {
    shiny::removeModal()
    rv$data <- data_modal_string()
    rv$code$modify[[length(rv$code$modify) + 1]] <- attr(rv$data, "code")
  })

  #########  Create column

  shiny::observeEvent(
    input$modal_column,
    modal_create_column(
      id = "modal_column",
      footer = shiny::markdown(
        i18n$t(
          "This window is aimed at advanced users and require some *R*-experience!"
        )
      ),
      title = i18n$t("Create new variables")
    )
  )
  data_modal_r <- create_column_server(
    id = "modal_column",
    data_r = reactive(rv$data)
  )
  shiny::observeEvent(data_modal_r(), {
    rv$data <- data_modal_r()
    rv$code$modify[[length(rv$code$modify) + 1]] <- attr(rv$data, "code")
  })

  #########  Subset, rename, re-class

  updated_data <- update_variables_server(
    id = "modal_variables",
    data = shiny::reactive(rv$data),
    return_data_on_init = TRUE
  )

  shiny::observeEvent(updated_data(), {
    rv$data <- updated_data()
    rv$code$modify[[length(rv$code$modify) + 1]] <- attr(rv$data, "code")
  })

  ### Column filter
  ### Completely implemented, but it takes a little considering where in the
  ### data flow to implement, as it will act destructively on previous
  ### manipulations

  output$column_filter <- shiny::renderUI({
    shiny::req(rv$data)
    # c("dichotomous", "ordinal", "categorical", "datatime", "continuous")
    shinyWidgets::virtualSelectInput(
      inputId = "column_filter",
      label = i18n$t("Select data types to include"),
      selected = unique(data_type(rv$data)),
      #[unique(data_type(rv$data))!="text"],
      choices = unique(data_type(rv$data)),
      updateOn = "change",
      multiple = TRUE,
      search = FALSE,
      showValueAsTags = TRUE
    )
  })

  shiny::observe({
    # shiny::req(input$column_filter)
    out <- data_type_filter(rv$data, input$column_filter)
    rv$data_variables <- out
    if (!is.null(input$column_filter)) {
      rv$code$variables <- attr(out, "code")
    }
    # rv$code$modify[[length(rv$code$modify) + 1]] <- attr(rv$data, "code")
  })

  shiny::observe(
    ## This could possibly be rewritten to include all validations
    ## and rendering would just subset relevant or all
    # list(
    #   rv$data,
    #   rv$data_filtered,
    #   rv$data_variables,
    #   rv$corr_pairs,
    #   input$language_select
    # ),
    {
      if (!is.null(rv$data_filtered)) {
        rv_validations$obs_filter <- make_validation(
          ls = validation_lib("obs_filter"),
          list(x = rv$data, y = rv$data_filtered)
        )
      }

      if (!is.null(rv$data_variables)) {
        rv_validations$var_filter <- make_validation(
          ls = validation_lib("var_filter"),
          list(x = rv$data, y = rv$data_variables)
        )
      }

      if (!is.null(rv$data)) {
        rv_validations$missings <- make_validation(
          ls = validation_lib("missings"),
          list(x = rv$data)
        )
      }

      if (!is.null(rv$corr_pairs())) {
        req(rv$corr_pairs())
        rv_validations$corr_pairs <- make_validation(
          ls = validation_lib("corr_pairs"),
          list(x = rv$corr_pairs)
        )
      }

      # mcar_validate(data=rv$missings()[["_data"]],outcome = input$missings_var)
      if (!is.null(rv$missings())) {
        req(rv$missings())
        # req(input$missings_var)
        # browser()
        rv_validations$mcar <- make_validation(
          ls = validation_lib("mcar"),
          list(
            x = rv$missings()[["_data"]],
            y = attr(rv$missings(), "strat_var")
          )
        )
      }
    }
  )

  ## Validation alerts are rendered both individually and as a whole
  ## Individually to display at point of interest
  ## and as a whole to display on the final download panel

  shiny::observeEvent(rv_validations$obs_filter, {
    validation_server(id = "validation_obs", data = rv_validations$obs_filter)
  })

  shiny::observeEvent(rv_validations$var_filter, {
    validation_server(id = "validation_var", data = rv_validations$var_filter)
  })

  shiny::observeEvent(rv_validations$mcar, {
    validation_server(id = "validation_mcar", data = rv_validations$mcar)
  })

  shiny::observeEvent(
    list(
      rv_validations$var_filter,
      rv_validations$obs_filter,
      rv_validations$missings,
      rv_validations$mcar,
      rv_validations$corr_pairs
    ),
    {
      validation_server(id = "validation_all", data = rv_validations)
    }
  )

  #########  Data filter
  # IDEAFilter has the least cluttered UI, but might have a License issue
  # Consider using shinyDataFilter, though not on CRAN
  data_filter_raw <- IDEAFilter::IDEAFilter(
    "data_filter",
    data = shiny::reactive(non_character_cols(rv$data_variables)),
    verbose = TRUE
  )

  data_filter <- reactive({
    apply_idea_filter(data_filter_raw, rv$data_variables)
  })

  shiny::observeEvent(
    list(
      shiny::reactive(rv$data_variables),
      shiny::reactive(rv$data_original),
      data_filter_raw(),
      # data_filter(),
      # regression_vars(),
      input$complete_cutoff
    ),
    {
      ###  Save filtered data
      # browser()
      # rv$data_filtered <- apply_idea_filter(data_filter_raw, rv$data_variables)()
      rv$data_filtered <- data_filter()

      ###  Save filtered data
      ###  ~~without empty factor levels~~
      ###  All factor levels are kept, but can be manually removed
      # browser()
      rv$list$data <- rv$data_filtered #|>
      # # REDCapCAST::fct_drop() |>
      # (\(.x) {
      #   .x[!sapply(.x, is.character)]
      # })()

      ## This looks messy!! But it works as intended for now
      # browser()
      out <- gsub(
        "filter",
        "dplyr::filter",
        gsub(
          "\\s{2,}",
          " ",
          paste0(
            capture.output(
              attr(data_filter_raw(), "code")
            ),
            collapse = " "
          )
        )
      )

      out <- strsplit(out, "%>%") |>
        unlist() |>
        (\(.x) {
          paste(c("df <- df", .x[-1]), collapse = "|> \n ")
        })()

      rv$code <- append_list(data = out, list = rv$code, index = "filter")
    }
  )

  #########  Data preview

  ###  Overview

  data_summary_server(
    id = "data_summary",
    data = shiny::reactive({
      rv$data_filtered
    }),
    color.main = "#2A004E",
    color.sec = "#C62300",
    pagination = 10
  )

  observeEvent(input$modal_browse, {
    tryCatch(
      {
        show_data(
          rv$data_filtered,
          title = i18n$t("Uploaded data overview"),
          type = "modal"
        )
      },
      error = function(err) {
        showNotification(
          paste(
            i18n$t("We encountered the following error browsing your data:"),
            err
          ),
          type = "error"
        )
      }
    )
  })

  visual_summary_server(
    id = "visual_overview",
    data_r = shiny::reactive({
      shiny::req(rv$data_filtered)
      REDCapCAST::fct_drop(rv$data_filtered)
    }),
    palette.fun = FreesearchR_palette
  )

  observeEvent(input$modal_visual_overview, {
    tryCatch(
      {
        modal_visual_summary(
          id = "visual_overview",
          footer = i18n$t(
            "Here is an overview of how your data is interpreted, and where data is missing. Use this information to consider if data is missing at random or if some observations are missing systematically wich may be caused by an observation bias."
          ),
          size = "xl"
        )
      },
      error = function(err) {
        showNotification(
          paste(
            i18n$t("We encountered the following error showing missingness:"),
            err
          ),
          type = "error"
        )
      }
    )
  })

  output$original_str <- renderPrint({
    str(rv$data_original)
  })

  output$modified_str <- renderPrint({
    str(
      as.data.frame(rv$data_filtered) |>
        REDCapCAST::set_attr(label = NULL, attr = "code")
    )
  })

  ## Evaluation table/plots reset on data change
  ## This does not work (!?)
  shiny::observeEvent(list(rv$data_filtered), {
    shiny::req(rv$data_filtered)

    rv$list$table1 <- NULL
  })

  ##############################################################################
  #########
  #########  Code export
  #########
  ##############################################################################

  ## This really should be collapsed to only one call, but I'll leave it for now
  ## as a working example of dynamically defining outputs and rendering.

  # output$code_import <- shiny::renderPrint({
  #   shiny::req(rv$code$import)
  #   cat(c("#Data import\n", rv$code$import))
  # })

  output$code_import <- shiny::renderUI({
    shiny::req(rv$code$import)
    prismCodeBlock(paste0("#", i18n$t("Data import"), "\n", rv$code$import))
  })

  output$code_format <- shiny::renderUI({
    shiny::req(rv$code$format)
    prismCodeBlock(paste0(
      "#",
      i18n$t("Data import formatting"),
      "\n",
      rv$code$format
    ))
  })

  output$code_data <- shiny::renderUI({
    shiny::req(rv$code$modify)
    # browser()
    ## This will create three lines for each modification
    # ls <- rv$code$modify
    ## This will remove all non-unique entries
    # ls <- rv$code$modify |> unique()
    ## This will only remove all non-repeating entries
    ls <- rv$code$modify[!is_identical_to_previous(rv$code$modify)]

    out <- ls |>
      lapply(expression_string) |>
      pipe_string() |>
      expression_string(assign.str = "df <- df |>\n")

    prismCodeBlock(paste0("#", i18n$t("Data modifications"), "\n", out))
  })

  output$code_variables <- shiny::renderUI({
    shiny::req(rv$code$variables)
    out <- expression_string(rv$code$variables, assign.str = "df <- df |>\n")
    prismCodeBlock(paste0("#", i18n$t("Variables filter"), "\n", out))
  })

  output$code_filter <- shiny::renderUI({
    shiny::req(rv$code$filter)
    prismCodeBlock(paste0("#", i18n$t("Data filter"), "\n", rv$code$filter))
  })

  output$code_table1 <- shiny::renderUI({
    shiny::req(rv$code$table1)
    prismCodeBlock(paste0(
      "#",
      i18n$t("Data characteristics table"),
      "\n",
      rv$code$table1
    ))
  })

  ## Just a note to self
  ## This is a very rewarding couple of lines marking new insights to dynamically rendering code
  shiny::observe({
    shiny::req(rv$regression)
    rv$regression()$regression$models |>
      purrr::imap(\(.x, .i) {
        output[[paste0("code_", tolower(.i))]] <- shiny::renderUI({
          prismCodeBlock(paste0(
            paste("#", .i, "regression model\n"),
            .x$code_table
          ))
        })
      })
  })

  ##############################################################################
  #########
  #########  Data analyses Inputs
  #########
  ##############################################################################

  output$strat_var <- shiny::renderUI({
    columnSelectInput(
      inputId = "strat_var",
      selected = "none",
      label = i18n$t("Select variable to stratify baseline"),
      data = shiny::reactive(rv$data_filtered)(),
      col_subset = c(
        "none",
        names(rv$data_filtered)[
          unlist(lapply(rv$data_filtered, data_type)) %in%
            c("dichotomous", "categorical", "ordinal")
        ]
      )
    )
  })

  # output$baseline_theme <- shiny::renderUI({
  #   choices <-
  #
  #   vectorSelectInput(
  #     inputId = "baseline_theme",
  #     selected = "none",
  #     label = i18n$t("Select table theme"),
  #     choices = c(
  #       "The Journal of the American Medical Association" = "jama",
  #       "The Lancet"="lancet",
  #       "The New England Journal of Medicine" = "nejm",
  #       "The Quarterly Journal of Economics" = "qjecon")
  #   )
  # })

  output$detail_level <- shiny::renderUI({
    shiny::radioButtons(
      inputId = "detail_level",
      label = i18n$t("Level of detail"),
      selected = "minimal",
      inline = TRUE,
      choiceValues = c("minimal", "extended"),
      choiceNames = c(i18n$t("Minimal"), i18n$t("Extensive"))
    )
  })

  ##############################################################################
  #########
  #########  Descriptive evaluations
  #########
  ##############################################################################

  output$data_info_nochar <- shiny::renderUI({
    shiny::req(rv$list$data)
    data_description(
      rv$list$data,
      data_text = i18n$t("The dataset without text variables")
    )
  })

  ## Only allow evaluation if the dataset has fewer then 50 variables
  ##

  # shiny::observeEvent(
  #   list(
  #     rv$list$data
  #   ),
  #   {
  #     shiny::req(rv$list$data)
  #
  #   })

  shiny::observeEvent(list(input$act_eval), {
    shiny::req(input$strat_var)
    # shiny::req(input$baseline_theme)
    shiny::req(input$detail_level)
    shiny::req(rv$list$data)

    parameters <- list(
      by.var = input$strat_var,
      add.p = input$add_p == "yes",
      add.overall = TRUE,
      add.diff = input$add_diff == "yes",
      # theme = input$baseline_theme,
      detail_level = input$detail_level
    )

    ## Limits maximum number of levels included in baseline table to 20.
    data <- rv$list$data |>
      lapply(\(.x) {
        # browser()
        if (is.factor(.x)) {
          cut_var(.x, breaks = 20, type = "top")
        } else {
          .x
        }
      }) |>
      dplyr::bind_cols()

    # Attempt to introduce error on analysing too large dataset
    # tryCatch(
    #   {
    #     if (ncol(rv$list$data) > 10) {
    #       n_col <- ncol(rv$list$data)
    #       # stop(glue::glue(i18n$t("The data includes {n_col} variables. Please limit to 100.")))
    #       print("Please limit to 100.")
    #     } else {
    shiny::withProgress(
      message = i18n$t("Creating the table. Hold on for a moment.."),
      {
        rv$list$table1 <- rlang::exec(
          create_baseline,
          !!!append_list(data, parameters, "data")
        )
      }
    )
    #     }
    #   },
    #   error = function(err) {
    #     showNotification(err, type = "error")
    #   }
    # )

    rv$code$table1 <- glue::glue(
      "FreesearchR::create_baseline(df,{list2str(parameters)})"
    )
  })

  output$table1 <- gt::render_gt({
    if (!is.null(rv$list$table1)) {
      rv$list$table1 |>
        gtsummary::as_gt() |>
        gt::tab_header(gt::md("**Table 1: Baseline Characteristics**"))
    } else {
      return(NULL)
    }
  })

  output$outcome_var_cor <- shiny::renderUI({
    columnSelectInput(
      inputId = "outcome_var_cor",
      selected = "none",
      data = rv$list$data,
      label = i18n$t("Select outcome variable"),
      col_subset = c("none", colnames(rv$list$data)),
      multiple = FALSE
    )
  })

  rv$corr_pairs <- data_correlations_server(
    id = "correlations",
    data = shiny::reactive({
      shiny::req(rv$list$data)
      out <- rv$list$data
      if (
        !is.null(input$outcome_var_cor) &&
          input$outcome_var_cor != "none"
      ) {
        out <- out[!names(out) %in% input$outcome_var_cor]
      }
      out
    }),
    cutoff = shiny::reactive(input$cor_cutoff)
  )

  ## Missingness evaluation

  rv$missings <- data_missings_server(
    id = "missingness",
    data = shiny::reactive(rv$data_filtered)
  )

  #   shiny::observe({
  # req(rv$missings())
  #     browser()
  # # table <- rv$missings()
  #
  #     mcar_validate(data=rv$missings()[["_data"]],outcome = input$missings_var)
  #   })

  ##############################################################################
  #########
  #########  Data visuals
  #########
  ##############################################################################

  pl <- data_visuals_server(
    "visuals",
    data = shiny::reactive(rv$list$data),
    palettes = color_choices()
  )

  ##############################################################################
  #########
  #########  Regression model analyses
  #########
  ##############################################################################

  rv$regression <- regression_server(
    "regression",
    data = shiny::reactive(rv$list$data)
  )

  ##############################################################################
  #########
  #########  Page navigation
  #########
  ##############################################################################

  shiny::observeEvent(input$act_data, {
    bslib::nav_select(id = "main_panel", selected = "nav_import")
  })

  shiny::observeEvent(input$act_start, {
    bslib::nav_select(id = "main_panel", selected = "nav_prepare_overview")
  })

  ##############################################################################
  #########
  #########  Reactivity
  #########
  ##############################################################################

  output$uploaded <- shiny::reactive({
    if (is.null(rv$ds)) {
      "no"
    } else {
      "yes"
    }
  })

  shiny::outputOptions(output, "uploaded", suspendWhenHidden = FALSE)

  output$ready <- shiny::reactive({
    if (is.null(rv$ready)) {
      "no"
    } else {
      "yes"
    }
  })

  shiny::outputOptions(output, "ready", suspendWhenHidden = FALSE)

  ##############################################################################
  #########
  #########  Downloads
  #########
  ##############################################################################

  # Could be rendered with other tables or should show progress
  # Investigate quarto render problems
  # On temp file handling: https://github.com/quarto-dev/quarto-cli/issues/3992
  output$report <- downloadHandler(
    filename = shiny::reactive({
      paste0("report.", input$output_type)
    }),
    content = function(file, type = input$output_type) {
      ## Notification is not progressing
      ## Presumably due to missing
      # Simplified for .rmd output attempt
      format <- ifelse(type == "docx", "word_document", "odt_document")

      rv$list$regression <- rv$regression()
      rv$list$missings <- rv$missings()

      shiny::withProgress(
        message = i18n$t("Generating the report. Hold on for a moment.."),
        {
          tryCatch(
            {
              out <- rv$list |>
                write_rmd(
                  params.args = list(
                    regression.p = rv$list$regression$input$add_regression_p
                  ),
                  output_format = format,
                  input = file.path(getwd(), "www/report.rmd")
                )
              # This only works locally and was disabled
              # if (type == "docx") {
              #   ## This handles the the following MS Word warning:
              #   ##   >> "This document contains fields that may refer to other files."
              #   out |> doconv::docx_update()
              # } else {
              #   out
              # }

              out
            },
            error = function(err) {
              showNotification(
                paste0(
                  i18n$t(
                    "We encountered the following error creating your report: "
                  ),
                  err
                ),
                type = "error"
              )
            }
          )
        }
      )
      file.rename(paste0("www/report.", type), file)
    }
  )

  output$data_modified <- downloadHandler(
    filename = shiny::reactive({
      paste0("modified_data.", input$data_type)
    }),
    content = function(file, type = input$data_type) {
      if (type == "rds") {
        readr::write_rds(rv$list$data, file = file)
      } else if (type == "dta") {
        haven::write_dta(as.data.frame(rv$list$data), path = file)
      } else if (type == "csv") {
        readr::write_csv(rv$list$data, file = file)
      }
    }
  )

  ##############################################################################
  #########
  #########  Clearing the session on end
  #########
  ##############################################################################

  session$onSessionEnded(function() {
    cat("Session Ended\n")
    files <- list.files("www/")
    lapply(files[!files %in% files.to.keep], \(.x) {
      unlink(paste0("www/", .x), recursive = FALSE)
      print(paste(.x, "deleted"))
    })
  })
}


########
#### Current file: /Users/au301842/FreesearchR/app/launch.R 
########

shinyApp(ui, server)
