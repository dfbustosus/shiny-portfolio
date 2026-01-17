# Task Form Module
# Modal form for creating and editing tasks

library(shiny)

# Module UI (returns the modal content)
task_form_ui <- function(id) {
  ns <- NS(id)

  tagList(
    textInput(ns("title"), "Title *", placeholder = "Enter task title"),
    textAreaInput(ns("description"), "Description", rows = 3,
                  placeholder = "Enter task description (optional)"),
    layout_columns(
      col_widths = c(6, 6),
      selectInput(
        ns("priority"),
        "Priority",
        choices = c("Low", "Medium", "High", "Critical"),
        selected = "Medium"
      ),
      selectInput(
        ns("status"),
        "Status",
        choices = c("Pending", "In Progress", "Completed", "Cancelled"),
        selected = "Pending"
      )
    ),
    dateInput(ns("due_date"), "Due Date", value = Sys.Date() + 7),
    div(
      id = ns("error_message"),
      class = "text-danger mb-2",
      style = "display: none;",
      ""
    )
  )
}

# Module Server
task_form_server <- function(id, task_data = reactive(NULL), on_save = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Track if we're editing an existing task
    editing_id <- reactiveVal(NULL)

    # Populate form when editing
    observeEvent(task_data(), {
      task <- task_data()
      if (!is.null(task)) {
        editing_id(task$id)
        updateTextInput(session, "title", value = task$title)
        updateTextAreaInput(session, "description", value = task$description %||% "")
        updateSelectInput(session, "priority", selected = task$priority)
        updateSelectInput(session, "status", selected = task$status)
        updateDateInput(session, "due_date", value = task$due_date)
      } else {
        # Reset form for new task
        editing_id(NULL)
        updateTextInput(session, "title", value = "")
        updateTextAreaInput(session, "description", value = "")
        updateSelectInput(session, "priority", selected = "Medium")
        updateSelectInput(session, "status", selected = "Pending")
        updateDateInput(session, "due_date", value = Sys.Date() + 7)
      }

      # Hide any previous error message
      shinyjs::hide("error_message")
    }, ignoreNULL = FALSE)

    # Validate and return form data
    get_form_data <- function() {
      # Validate title
      if (is.null(input$title) || trimws(input$title) == "") {
        shinyjs::show("error_message")
        shinyjs::html("error_message", "Title is required")
        return(NULL)
      }

      list(
        id = editing_id(),
        title = trimws(input$title),
        description = trimws(input$description),
        priority = input$priority,
        status = input$status,
        due_date = input$due_date
      )
    }

    # Reset form
    reset_form <- function() {
      editing_id(NULL)
      updateTextInput(session, "title", value = "")
      updateTextAreaInput(session, "description", value = "")
      updateSelectInput(session, "priority", selected = "Medium")
      updateSelectInput(session, "status", selected = "Pending")
      updateDateInput(session, "due_date", value = Sys.Date() + 7)
      shinyjs::hide("error_message")
    }

    # Return functions for parent to use
    list(
      get_form_data = get_form_data,
      reset_form = reset_form,
      is_editing = reactive({ !is.null(editing_id()) })
    )
  })
}
