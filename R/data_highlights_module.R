
# ui --------------------------------------------------------------------------
data_highlights_ui <- function(id) {
  ns <- NS(id)

  card_body(
    layout_column_wrap(
      spada_value_box(
        title = 'Numeric Vars',
        value = textOutput(ns('var_num_vars')),
        icon = "123",
        accent = "#E6A21A"
      ),
      spada_value_box(
        title = 'Character Vars',
        value = textOutput(ns('var_char_vars')),
        icon = "alphabet",
        accent = "#0876B9"
      ),
      spada_value_box(
        title = 'Factor Vars',
        value = textOutput(ns('var_factor_vars')),
        icon = "diagram-3",
        accent = "#389651"
      ),
      spada_value_box(
        title = 'Date Vars',
        value = textOutput(ns('var_date_vars')),
        icon = "calendar3",
        accent = "#4338CA"
      )
    ),
    layout_column_wrap(
      spada_value_box(
        title = 'Rows',
        value = textOutput(ns('n_rows')),
        icon = "list",
        accent = "#0876B9"
      ),
      spada_value_box(
        title = 'Columns',
        value = textOutput(ns('n_cols')),
        icon = "grid-3x3-gap-fill",
        accent = "#5145CD"
      ),
      spada_value_box(
        title = 'Most valid values',
        value = textOutput(ns('var_most_valid')),
        icon = "list-check",
        accent = "#0876B9",
        p(class = "spada-value-description",
          'Number of valid:', textOutput(ns('var_most_valid_n_valid'), inline = T)
          )
      ) |> tooltip('Showing 1, there may be ties', placement = 'top'),

      spada_value_box(
        title = "Most NA's",
        value = textOutput(ns('var_most_nas')),
        icon = "database-x",
        accent = "#DC3545",
        p(class = "spada-value-description",
          "Number of NA's:", textOutput(ns('var_most_nas_n'), inline = T), ' rows'
        )
      ) |> tooltip('Showing 1, there may be ties', placement = 'top')
    ),
    layout_column_wrap(
      spada_value_box(
        title = "Max value",
        value = textOutput(ns("var_max_value"), inline = TRUE),
        icon = "graph-up-arrow",
        accent = "#0876B9",
        p(
          class = "spada-value-description",
          "Max value: ",
          textOutput(ns("max_value"), inline = TRUE)
        )
      ) |> tooltip("Showing 1, there may be ties", placement = "top"),

      spada_value_box(
        title = "Min value",
        value = textOutput(ns("var_min_value")),
        icon = "graph-down-arrow",
        accent = "#9063D8",
        p(
          class = "spada-value-description",
          "Min value: ",
          textOutput(ns("min_value"), inline = TRUE)
        )
      ) |> tooltip("Showing 1, there may be ties", placement = "top"),

      spada_value_box(
        title = "Most zeros",
        value = textOutput(ns("var_most_zeros")),
        icon = "0-circle",
        accent = "#FF8C42",
        p(
          class = "spada-value-description",
          "Number of zeros: ",
          textOutput(ns("var_most_zeros_n_zeros"), inline = TRUE)
        )
      ) |> tooltip("Showing 1, there may be ties", placement = "top"),

      spada_value_box(
        title = "Size",
        value = p(textOutput(ns("act_dt_size"), inline = TRUE), " MB"),
        icon = "sd-card",
        accent = "#159B78"
      )
    )
  )
}

# server ----------------------------------------------------------------------
data_highlights_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    dt <- reactive({
      req(session$userData$dt$dt)
      get_act_dt(session)
    })

    dt_meta <- reactive({
      req(session$userData$dt$act_meta())
      copy(session$userData$dt$act_meta())
    })

    output$var_num_vars <- renderText(sapply(dt(), is.numeric) |> sum_nona())
    output$var_char_vars <- renderText(sapply(dt(), is.character) |> sum_nona())
    output$var_factor_vars <- renderText(sapply(dt(), is.factor) |> sum_nona())
    output$var_date_vars <- renderText(sapply(dt(), is_date) |> sum_nona())

    output$n_rows <- renderText( dt_meta()[1, ]$rows |> f_num() )

    output$n_cols <- renderText( dt_meta()[1, ]$cols |> f_num() )

    output$var_most_valid <- renderText(
      if (dt_meta()[n_valid > 0, ] |> nrow() < 1) {
        '---'
      } else {
        setorderv(dt_meta(), 'n_valid', -1, na.last = T)[1, var]
      }
    )

    output$var_most_valid_n_valid <- renderText(
      if (dt_meta()[n_valid > 0, ] |> nrow() < 1) {
        '0'
      } else {
        setorderv(dt_meta(), 'n_valid', -1, na.last = T)[1, f_num(n_valid)]
      }
    )

    output$var_most_zeros <- renderText(
      if (dt_meta()[n_zero > 0, ] |> nrow() < 1) {
        '---'
      } else {
        setorderv(dt_meta(), 'n_zero', -1, na.last = T)[1, var]
      }
    )

    output$var_most_zeros_n_zeros <- renderText(
      if (dt_meta()[n_zero > 0, ] |> nrow() < 1) {
        '0'
      } else {
        setorderv(dt_meta(), 'n_zero', -1, na.last = T)[1, f_num(n_zero)]
      }
    )

    output$var_most_nas <- renderText({
      if (dt_meta()[n_nas > 0, ] |> nrow() < 1) {
        '---'
      } else {
        setorderv(dt_meta()[n_nas > 0, ],
                  c('n_nas', 'perc_nas'), c(-1, -1), na.last = T)[1, var]
      }
    })

    output$var_most_nas_n <- renderText({
      if (dt_meta()[n_nas > 0, ] |> nrow() < 1) {
        '0'
      } else {
        setorderv(dt_meta()[n_nas > 0, ],
                  c('n_nas', 'perc_nas'), c(-1, -1), na.last = T)[1, f_num(n_nas)]
      }
    })

    output$var_max_value <- renderText(
      if (dt_meta()[!is.na(max), ] |> nrow() < 1) {
        '---'
      } else {
        setorderv(dt_meta(), 'max', -1, na.last = T)[1, var]
      }
    )

    output$max_value <- renderText(
      if (dt_meta()[!is.na(max), ] |> nrow() < 1) {
        '0'
      } else {
        setorderv(dt_meta(), 'max', -1, na.last = T)[1, f_num(max, dig = 3)]
      }
    )

    output$var_min_value <- renderText(
      if (dt_meta()[!is.na(min), ] |> nrow() < 1) {
        '---'
      } else {
        setorderv(dt_meta(), 'min', na.last = T)[1, var]
      }
    )

    output$min_value <- renderText(
      if (dt_meta()[!is.na(min), ] |> nrow() < 1) {
        '0'
      } else {
        setorderv(dt_meta(), 'min', na.last = T)[1, f_num(min, dig = 3)]
      }
    )

    act_dt_size <- reactive({
      req(dt())
      (object.size(dt()) / 2^20) |> as.numeric() |> round(2) |>
        format(big.mark = ',', decimal.mark = '.')
    })

    output$act_dt_size <- renderText({
      req(act_dt_size())
      act_dt_size()
    })
  })
}
