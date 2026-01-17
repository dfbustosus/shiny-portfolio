# Task Manager Application
# Full CRUD application with SQLite backend
#
# Skills demonstrated:
# - Database integration with SQLite
# - Complete CRUD operations
# - Modal dialogs
# - Form validation
# - Shiny modules
# - reactiveValues for state management

library(shiny)
library(bslib)
library(bsicons)
library(DT)
library(DBI)
library(RSQLite)
library(shinyjs)

# Source database and modules
source("R/database.R")
source("R/mod_task_form.R")

# Initialize database
init_database()

# Priority badge colors
priority_colors <- c(
  "Low" = "secondary",
  "Medium" = "info",
  "High" = "warning",
  "Critical" = "danger"
)

# Status badge colors
status_colors <- c(
  "Pending" = "secondary",
  "In Progress" = "primary",
  "Completed" = "success",
  "Cancelled" = "dark"
)

# ============================================================================
# UI
# ============================================================================

ui <- page_navbar(
  title = "Task Manager",
  id = "nav",

  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#9B59B6",
    secondary = "#2C3E50",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter")
  ),

  # Enable shinyjs
  header = tagList(
    useShinyjs(),
    tags$style(HTML("
      .task-card {
        transition: transform 0.2s, box-shadow 0.2s;
        cursor: pointer;
      }
      .task-card:hover {
        transform: translateY(-2px);
        box-shadow: 0 4px 12px rgba(0,0,0,0.15);
      }
      .task-overdue {
        border-left: 4px solid #E74C3C;
      }
      .task-due-today {
        border-left: 4px solid #F39C12;
      }
      .stat-card {
        text-align: center;
        padding: 1rem;
      }
      .stat-value {
        font-size: 2rem;
        font-weight: bold;
      }
      .action-btn {
        padding: 0.25rem 0.5rem;
        font-size: 0.875rem;
      }
    "))
  ),

  # Tasks Panel
  nav_panel(
    title = "Tasks",
    icon = bsicons::bs_icon("list-task"),

    # Statistics cards
    layout_column_wrap(
      width = 1/5,
      fill = FALSE,
      value_box(
        title = "Total Tasks",
        value = textOutput("stat_total", inline = TRUE),
        showcase = bsicons::bs_icon("collection"),
        theme = "secondary"
      ),
      value_box(
        title = "Pending",
        value = textOutput("stat_pending", inline = TRUE),
        showcase = bsicons::bs_icon("hourglass"),
        theme = "secondary"
      ),
      value_box(
        title = "In Progress",
        value = textOutput("stat_in_progress", inline = TRUE),
        showcase = bsicons::bs_icon("play-circle"),
        theme = "primary"
      ),
      value_box(
        title = "Completed",
        value = textOutput("stat_completed", inline = TRUE),
        showcase = bsicons::bs_icon("check-circle"),
        theme = "success"
      ),
      value_box(
        title = "Overdue",
        value = textOutput("stat_overdue", inline = TRUE),
        showcase = bsicons::bs_icon("exclamation-circle"),
        theme = "danger"
      )
    ),

    # Filters and Add button
    card(
      card_body(
        class = "py-2",
        layout_columns(
          col_widths = c(3, 3, 4, 2),
          selectInput(
            "filter_status",
            NULL,
            choices = c("All Statuses" = "All", "Pending", "In Progress", "Completed", "Cancelled"),
            selected = "All"
          ),
          selectInput(
            "filter_priority",
            NULL,
            choices = c("All Priorities" = "All", "Critical", "High", "Medium", "Low"),
            selected = "All"
          ),
          textInput("search", NULL, placeholder = "Search tasks..."),
          actionButton("add_task", "Add Task", class = "btn-primary w-100",
                      icon = icon("plus"))
        )
      )
    ),

    # Task list
    uiOutput("task_list")
  ),

  # Table View Panel
  nav_panel(
    title = "Table View",
    icon = bsicons::bs_icon("table"),

    card(
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("All Tasks"),
        downloadButton("download_tasks", "Export CSV", class = "btn-sm btn-outline-primary")
      ),
      card_body(
        DTOutput("task_table")
      )
    )
  ),

  # About Panel
  nav_panel(
    title = "About",
    icon = bsicons::bs_icon("info-circle"),

    layout_column_wrap(
      width = 1/2,
      card(
        card_header("About This App"),
        card_body(
          h4("Task Manager"),
          p("A full-featured task management application demonstrating CRUD
            operations with a SQLite database backend."),
          h5("Features"),
          tags$ul(
            tags$li("Create, read, update, and delete tasks"),
            tags$li("Priority levels (Low, Medium, High, Critical)"),
            tags$li("Status tracking (Pending, In Progress, Completed, Cancelled)"),
            tags$li("Due date management with overdue highlighting"),
            tags$li("Search and filter functionality"),
            tags$li("Persistent storage with SQLite")
          )
        )
      ),
      card(
        card_header("Technical Stack"),
        card_body(
          h5("Technologies Used"),
          tags$ul(
            tags$li(tags$strong("RSQLite"), " - Embedded database"),
            tags$li(tags$strong("DBI"), " - Database interface"),
            tags$li(tags$strong("shiny"), " - Reactive framework"),
            tags$li(tags$strong("bslib"), " - Bootstrap 5 theming"),
            tags$li(tags$strong("shinyjs"), " - JavaScript utilities"),
            tags$li(tags$strong("DT"), " - Data tables")
          ),
          h5("Database Schema"),
          tags$ul(
            tags$li("tasks - Main task storage"),
            tags$li("categories - Task categorization"),
            tags$li("Automatic timestamps for created_at/updated_at")
          )
        )
      )
    )
  ),

  nav_spacer(),
  nav_item(
    tags$a(
      bsicons::bs_icon("github"),
      " Source",
      href = "https://github.com",
      target = "_blank",
      class = "nav-link"
    )
  )
)

# ============================================================================
# Server
# ============================================================================

server <- function(input, output, session) {

  # Reactive value to trigger data refresh
  refresh_trigger <- reactiveVal(0)

  # Task being edited
  editing_task <- reactiveVal(NULL)

  # Get filtered tasks
  tasks <- reactive({
    refresh_trigger()

    status_filter <- if (input$filter_status == "All") NULL else input$filter_status
    priority_filter <- if (input$filter_priority == "All") NULL else input$filter_priority
    search_term <- if (is.null(input$search) || input$search == "") NULL else input$search

    get_filtered_tasks(
      status_filter = status_filter,
      priority_filter = priority_filter,
      search_term = search_term
    )
  })

  # Statistics
  stats <- reactive({
    refresh_trigger()
    get_task_stats()
  })

  output$stat_total <- renderText({ stats()$total })
  output$stat_pending <- renderText({ stats()$by_status["Pending"] %||% 0 })
  output$stat_in_progress <- renderText({ stats()$by_status["In Progress"] %||% 0 })
  output$stat_completed <- renderText({ stats()$by_status["Completed"] %||% 0 })
  output$stat_overdue <- renderText({ stats()$overdue })

  # Render task cards
  output$task_list <- renderUI({
    task_data <- tasks()

    if (nrow(task_data) == 0) {
      return(
        card(
          card_body(
            class = "text-center py-5",
            tags$i(class = "bi bi-inbox text-muted", style = "font-size: 3rem;"),
            tags$p(class = "text-muted mt-3", "No tasks found. Add a new task to get started!")
          )
        )
      )
    }

    task_cards <- lapply(seq_len(nrow(task_data)), function(i) {
      task <- task_data[i, ]

      # Determine if overdue
      is_overdue <- !is.na(task$due_date) &&
                    task$due_date < Sys.Date() &&
                    !(task$status %in% c("Completed", "Cancelled"))

      is_due_today <- !is.na(task$due_date) &&
                      task$due_date == Sys.Date() &&
                      !(task$status %in% c("Completed", "Cancelled"))

      card_class <- "task-card mb-2"
      if (is_overdue) card_class <- paste(card_class, "task-overdue")
      else if (is_due_today) card_class <- paste(card_class, "task-due-today")

      card(
        class = card_class,
        card_body(
          class = "py-2",
          div(
            class = "d-flex justify-content-between align-items-start",
            div(
              tags$h6(
                class = "mb-1",
                style = if (task$status == "Completed") "text-decoration: line-through; color: #6c757d;" else "",
                task$title
              ),
              if (!is.null(task$description) && task$description != "") {
                tags$p(class = "text-muted small mb-1",
                       substr(task$description, 1, 100),
                       if (nchar(task$description) > 100) "..." else "")
              }
            ),
            div(
              class = "d-flex gap-1",
              actionButton(
                inputId = paste0("edit_", task$id),
                label = NULL,
                icon = icon("pen"),
                class = "btn btn-outline-secondary action-btn"
              ),
              actionButton(
                inputId = paste0("delete_", task$id),
                label = NULL,
                icon = icon("trash"),
                class = "btn btn-outline-danger action-btn"
              )
            )
          ),
          div(
            class = "d-flex justify-content-between align-items-center mt-2",
            div(
              span(class = paste0("badge bg-", priority_colors[task$priority], " me-1"),
                   task$priority),
              span(class = paste0("badge bg-", status_colors[task$status]),
                   task$status)
            ),
            if (!is.na(task$due_date)) {
              tags$small(
                class = if (is_overdue) "text-danger" else if (is_due_today) "text-warning" else "text-muted",
                bsicons::bs_icon("calendar"),
                " ",
                format(task$due_date, "%b %d, %Y"),
                if (is_overdue) " (Overdue)" else if (is_due_today) " (Today)"
              )
            }
          )
        )
      )
    })

    do.call(tagList, task_cards)
  })

  # Handle edit button clicks
  observe({
    task_data <- tasks()
    lapply(seq_len(nrow(task_data)), function(i) {
      task <- task_data[i, ]
      observeEvent(input[[paste0("edit_", task$id)]], {
        editing_task(get_task(task$id))
        showModal(
          modalDialog(
            title = "Edit Task",
            task_form_ui("task_form"),
            footer = tagList(
              modalButton("Cancel"),
              actionButton("save_task", "Save Changes", class = "btn-primary")
            ),
            size = "m"
          )
        )
      }, ignoreInit = TRUE, once = TRUE)
    })
  })

  # Handle delete button clicks
  observe({
    task_data <- tasks()
    lapply(seq_len(nrow(task_data)), function(i) {
      task <- task_data[i, ]
      observeEvent(input[[paste0("delete_", task$id)]], {
        showModal(
          modalDialog(
            title = "Confirm Delete",
            tags$p("Are you sure you want to delete this task?"),
            tags$p(tags$strong(task$title)),
            footer = tagList(
              modalButton("Cancel"),
              actionButton("confirm_delete", "Delete", class = "btn-danger",
                          `data-task-id` = task$id)
            ),
            size = "s"
          )
        )
      }, ignoreInit = TRUE, once = TRUE)
    })
  })

  # Initialize form module
  form_handler <- task_form_server("task_form", editing_task)

  # Add new task button
  observeEvent(input$add_task, {
    editing_task(NULL)
    showModal(
      modalDialog(
        title = "Add New Task",
        task_form_ui("task_form"),
        footer = tagList(
          modalButton("Cancel"),
          actionButton("save_task", "Add Task", class = "btn-primary")
        ),
        size = "m"
      )
    )
  })

  # Save task (create or update)
  observeEvent(input$save_task, {
    form_data <- form_handler$get_form_data()

    if (is.null(form_data)) return()

    tryCatch({
      if (is.null(form_data$id)) {
        # Create new task
        create_task(
          title = form_data$title,
          description = form_data$description,
          priority = form_data$priority,
          status = form_data$status,
          due_date = form_data$due_date
        )
        showNotification("Task created successfully!", type = "message")
      } else {
        # Update existing task
        update_task(
          task_id = form_data$id,
          title = form_data$title,
          description = form_data$description,
          priority = form_data$priority,
          status = form_data$status,
          due_date = form_data$due_date
        )
        showNotification("Task updated successfully!", type = "message")
      }

      removeModal()
      form_handler$reset_form()
      refresh_trigger(refresh_trigger() + 1)
    }, error = function(e) {
      showNotification(paste("Error:", e$message), type = "error")
    })
  })

  # Confirm delete
  observeEvent(input$confirm_delete, {
    task_id <- as.integer(input$confirm_delete)
    # Get from session attribute
    if (is.na(task_id)) {
      # Try to extract from tasks
      task_data <- tasks()
      if (nrow(task_data) > 0) {
        # The modal stores the task ID, we need to retrieve it differently
        # For simplicity, we'll use a reactiveVal to store the task to delete
      }
    }
  })

  # Handle delete with stored task ID
  task_to_delete <- reactiveVal(NULL)

  observe({
    task_data <- tasks()
    lapply(seq_len(nrow(task_data)), function(i) {
      task <- task_data[i, ]
      local({
        local_id <- task$id
        local_title <- task$title
        observeEvent(input[[paste0("delete_", local_id)]], {
          task_to_delete(local_id)
          showModal(
            modalDialog(
              title = "Confirm Delete",
              tags$p("Are you sure you want to delete this task?"),
              tags$p(tags$strong(local_title)),
              footer = tagList(
                modalButton("Cancel"),
                actionButton("do_delete", "Delete", class = "btn-danger")
              ),
              size = "s"
            )
          )
        }, ignoreInit = TRUE)
      })
    })
  })

  observeEvent(input$do_delete, {
    req(task_to_delete())
    tryCatch({
      delete_task(task_to_delete())
      removeModal()
      task_to_delete(NULL)
      refresh_trigger(refresh_trigger() + 1)
      showNotification("Task deleted successfully!", type = "message")
    }, error = function(e) {
      showNotification(paste("Error:", e$message), type = "error")
    })
  })

  # Data table
  output$task_table <- renderDT({
    task_data <- tasks()

    if (nrow(task_data) == 0) {
      return(datatable(data.frame(Message = "No tasks found"), options = list(dom = 't')))
    }

    display_data <- task_data[, c("id", "title", "priority", "status", "due_date", "created_at")]
    names(display_data) <- c("ID", "Title", "Priority", "Status", "Due Date", "Created")

    datatable(
      display_data,
      options = list(
        pageLength = 20,
        dom = 'Bfrtip',
        order = list(list(3, 'asc'), list(2, 'desc'))
      ),
      rownames = FALSE,
      class = "display compact"
    ) %>%
      formatDate(columns = c("Due Date", "Created"), method = "toLocaleDateString")
  })

  # Download handler
  output$download_tasks <- downloadHandler(
    filename = function() {
      paste0("tasks_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      write.csv(tasks(), file, row.names = FALSE)
    }
  )
}

# ============================================================================
# Run App
# ============================================================================

shinyApp(ui = ui, server = server)
