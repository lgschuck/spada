
# ui --------------------------------------------------------------------------
save_gt_ui <- function(id) {
  ns <- NS(id)

  btn_task(ns('drop_btn'), 'Save', icon('download')) |>
  popover(
    title = character(0),
    placement = 'top',

    tagList(
      h3('Save table'),

      textInput(ns('file_name'), 'File name', value = 'table'),

      radioGroupButtons(
        ns('radio_format'),
        'Format',
        choices = c('html', 'rtf'),
        size = 'sm',
        individual = TRUE
      ),

      downloadButton(ns('down_handler'), 'Save table', icon = icon('download'))
    )
  )
}

# server ----------------------------------------------------------------------
save_gt_server <- function(id, input_table) {
  moduleServer(id, function(input, output, session) {

    output$down_handler <- downloadHandler(

      filename = function() {
        req(input_table())
        paste0(input$file_name, '.', input$radio_format)
      },
      content = function(file) {
        req(input_table())
        gtsave(input_table(), file)
      }
    )
  })
}
