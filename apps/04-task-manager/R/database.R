# Database Module
# Handles SQLite database operations for task management

library(DBI)
library(RSQLite)

# Database file path
DB_PATH <- "tasks.sqlite"

# Initialize database and create tables
init_database <- function(db_path = DB_PATH) {
  con <- dbConnect(SQLite(), db_path)

  # Create tasks table if it doesn't exist
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS tasks (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      title TEXT NOT NULL,
      description TEXT,
      priority TEXT CHECK(priority IN ('Low', 'Medium', 'High', 'Critical')) DEFAULT 'Medium',
      status TEXT CHECK(status IN ('Pending', 'In Progress', 'Completed', 'Cancelled')) DEFAULT 'Pending',
      due_date TEXT,
      created_at TEXT DEFAULT (datetime('now', 'localtime')),
      updated_at TEXT DEFAULT (datetime('now', 'localtime'))
    )
  ")

  # Create categories table
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS categories (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      name TEXT NOT NULL UNIQUE
    )
  ")

  # Create task_categories junction table
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS task_categories (
      task_id INTEGER,
      category_id INTEGER,
      PRIMARY KEY (task_id, category_id),
      FOREIGN KEY (task_id) REFERENCES tasks(id) ON DELETE CASCADE,
      FOREIGN KEY (category_id) REFERENCES categories(id) ON DELETE CASCADE
    )
  ")

  # Insert default categories if empty
  existing <- dbGetQuery(con, "SELECT COUNT(*) as n FROM categories")
  if (existing$n == 0) {
    default_categories <- c("Work", "Personal", "Shopping", "Health", "Learning")
    for (cat in default_categories) {
      dbExecute(con, "INSERT INTO categories (name) VALUES (?)", params = list(cat))
    }
  }

  # Insert sample tasks if empty
  task_count <- dbGetQuery(con, "SELECT COUNT(*) as n FROM tasks")
  if (task_count$n == 0) {
    sample_tasks <- list(
      list(title = "Review quarterly report", description = "Analyze Q4 sales figures and prepare summary", priority = "High", status = "In Progress", due_date = as.character(Sys.Date() + 3)),
      list(title = "Update project documentation", description = "Add new API endpoints to the docs", priority = "Medium", status = "Pending", due_date = as.character(Sys.Date() + 7)),
      list(title = "Team meeting", description = "Weekly sync with development team", priority = "Medium", status = "Pending", due_date = as.character(Sys.Date() + 1)),
      list(title = "Fix login bug", description = "Users reporting intermittent login failures", priority = "Critical", status = "In Progress", due_date = as.character(Sys.Date())),
      list(title = "Learn Shiny modules", description = "Complete the advanced Shiny course", priority = "Low", status = "Completed", due_date = as.character(Sys.Date() - 5))
    )

    for (task in sample_tasks) {
      dbExecute(con,
        "INSERT INTO tasks (title, description, priority, status, due_date) VALUES (?, ?, ?, ?, ?)",
        params = list(task$title, task$description, task$priority, task$status, task$due_date)
      )
    }
  }

  dbDisconnect(con)
}

# Get database connection
get_connection <- function(db_path = DB_PATH) {
  dbConnect(SQLite(), db_path)
}

# Get all tasks
get_all_tasks <- function(db_path = DB_PATH) {
  con <- get_connection(db_path)
  on.exit(dbDisconnect(con))

  tasks <- dbGetQuery(con, "
    SELECT
      id,
      title,
      description,
      priority,
      status,
      due_date,
      created_at,
      updated_at
    FROM tasks
    ORDER BY
      CASE status
        WHEN 'In Progress' THEN 1
        WHEN 'Pending' THEN 2
        WHEN 'Completed' THEN 3
        WHEN 'Cancelled' THEN 4
      END,
      CASE priority
        WHEN 'Critical' THEN 1
        WHEN 'High' THEN 2
        WHEN 'Medium' THEN 3
        WHEN 'Low' THEN 4
      END,
      due_date
  ")

  tasks$due_date <- as.Date(tasks$due_date)
  tasks
}

# Get filtered tasks
get_filtered_tasks <- function(status_filter = NULL, priority_filter = NULL,
                               search_term = NULL, db_path = DB_PATH) {
  con <- get_connection(db_path)
  on.exit(dbDisconnect(con))

  query <- "SELECT * FROM tasks WHERE 1=1"
  params <- list()

  if (!is.null(status_filter) && length(status_filter) > 0 && !("All" %in% status_filter)) {
    placeholders <- paste(rep("?", length(status_filter)), collapse = ", ")
    query <- paste0(query, " AND status IN (", placeholders, ")")
    params <- c(params, as.list(status_filter))
  }

  if (!is.null(priority_filter) && length(priority_filter) > 0 && !("All" %in% priority_filter)) {
    placeholders <- paste(rep("?", length(priority_filter)), collapse = ", ")
    query <- paste0(query, " AND priority IN (", placeholders, ")")
    params <- c(params, as.list(priority_filter))
  }

  if (!is.null(search_term) && search_term != "") {
    query <- paste0(query, " AND (title LIKE ? OR description LIKE ?)")
    search_pattern <- paste0("%", search_term, "%")
    params <- c(params, list(search_pattern, search_pattern))
  }

  query <- paste0(query, "
    ORDER BY
      CASE status
        WHEN 'In Progress' THEN 1
        WHEN 'Pending' THEN 2
        WHEN 'Completed' THEN 3
        WHEN 'Cancelled' THEN 4
      END,
      CASE priority
        WHEN 'Critical' THEN 1
        WHEN 'High' THEN 2
        WHEN 'Medium' THEN 3
        WHEN 'Low' THEN 4
      END
  ")

  if (length(params) > 0) {
    tasks <- dbGetQuery(con, query, params = params)
  } else {
    tasks <- dbGetQuery(con, query)
  }

  if (nrow(tasks) > 0) {
    tasks$due_date <- as.Date(tasks$due_date)
  }

  tasks
}

# Get single task by ID
get_task <- function(task_id, db_path = DB_PATH) {
  con <- get_connection(db_path)
  on.exit(dbDisconnect(con))

  task <- dbGetQuery(con,
    "SELECT * FROM tasks WHERE id = ?",
    params = list(task_id)
  )

  if (nrow(task) > 0) {
    task$due_date <- as.Date(task$due_date)
    return(as.list(task[1, ]))
  }

  NULL
}

# Create new task
create_task <- function(title, description = "", priority = "Medium",
                        status = "Pending", due_date = NULL, db_path = DB_PATH) {
  if (is.null(title) || title == "") {
    stop("Title is required")
  }

  con <- get_connection(db_path)
  on.exit(dbDisconnect(con))

  dbExecute(con,
    "INSERT INTO tasks (title, description, priority, status, due_date) VALUES (?, ?, ?, ?, ?)",
    params = list(
      title,
      description,
      priority,
      status,
      if (is.null(due_date)) NA else as.character(due_date)
    )
  )

  # Return the new task ID
  result <- dbGetQuery(con, "SELECT last_insert_rowid() as id")
  result$id
}

# Update existing task
update_task <- function(task_id, title = NULL, description = NULL,
                        priority = NULL, status = NULL, due_date = NULL,
                        db_path = DB_PATH) {
  con <- get_connection(db_path)
  on.exit(dbDisconnect(con))

  updates <- c()
  params <- list()

  if (!is.null(title)) {
    updates <- c(updates, "title = ?")
    params <- c(params, list(title))
  }
  if (!is.null(description)) {
    updates <- c(updates, "description = ?")
    params <- c(params, list(description))
  }
  if (!is.null(priority)) {
    updates <- c(updates, "priority = ?")
    params <- c(params, list(priority))
  }
  if (!is.null(status)) {
    updates <- c(updates, "status = ?")
    params <- c(params, list(status))
  }
  if (!is.null(due_date)) {
    updates <- c(updates, "due_date = ?")
    params <- c(params, list(as.character(due_date)))
  }

  if (length(updates) == 0) return(FALSE)

  updates <- c(updates, "updated_at = datetime('now', 'localtime')")
  params <- c(params, list(task_id))

  query <- paste0("UPDATE tasks SET ", paste(updates, collapse = ", "), " WHERE id = ?")
  dbExecute(con, query, params = params)

  TRUE
}

# Delete task
delete_task <- function(task_id, db_path = DB_PATH) {
  con <- get_connection(db_path)
  on.exit(dbDisconnect(con))

  dbExecute(con, "DELETE FROM tasks WHERE id = ?", params = list(task_id))
}

# Update task status only
update_task_status <- function(task_id, new_status, db_path = DB_PATH) {
  update_task(task_id, status = new_status, db_path = db_path)
}

# Get task statistics
get_task_stats <- function(db_path = DB_PATH) {
  con <- get_connection(db_path)
  on.exit(dbDisconnect(con))

  stats <- list()

  # Count by status
  status_counts <- dbGetQuery(con, "
    SELECT status, COUNT(*) as count
    FROM tasks
    GROUP BY status
  ")
  stats$by_status <- setNames(status_counts$count, status_counts$status)

  # Count by priority
  priority_counts <- dbGetQuery(con, "
    SELECT priority, COUNT(*) as count
    FROM tasks
    GROUP BY priority
  ")
  stats$by_priority <- setNames(priority_counts$count, priority_counts$priority)

  # Total count
  stats$total <- dbGetQuery(con, "SELECT COUNT(*) as n FROM tasks")$n

  # Overdue count
  stats$overdue <- dbGetQuery(con, "
    SELECT COUNT(*) as n FROM tasks
    WHERE due_date < date('now') AND status NOT IN ('Completed', 'Cancelled')
  ")$n

  stats
}

# Get all categories
get_categories <- function(db_path = DB_PATH) {
  con <- get_connection(db_path)
  on.exit(dbDisconnect(con))

  dbGetQuery(con, "SELECT * FROM categories ORDER BY name")
}
