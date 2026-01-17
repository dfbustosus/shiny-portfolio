# Task Manager Application

A full-featured task management application demonstrating CRUD operations with a SQLite database backend.

## Features

- **Complete CRUD Operations**:
  - Create new tasks with title, description, priority, status, and due date
  - Read tasks with filtering and search
  - Update existing tasks through modal forms
  - Delete tasks with confirmation dialog

- **Task Properties**:
  - Title (required)
  - Description (optional)
  - Priority: Low, Medium, High, Critical
  - Status: Pending, In Progress, Completed, Cancelled
  - Due Date with overdue highlighting

- **User Interface**:
  - Statistics dashboard with task counts
  - Card-based task list with visual indicators
  - Table view for detailed overview
  - Search and filter functionality
  - CSV export

## Technical Highlights

### Architecture
- **SQLite Database**: Persistent storage with DBI/RSQLite
- **Modular Design**: Separate modules for forms and database operations
- **State Management**: Efficient use of reactiveVal for UI state
- **Form Validation**: Input validation before database operations

### Technologies
- `RSQLite` - Embedded SQLite database
- `DBI` - Database interface
- `shiny` - Reactive framework
- `bslib` - Bootstrap 5 theming
- `shinyjs` - JavaScript utilities
- `DT` - Data tables

### Database Schema

```sql
CREATE TABLE tasks (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  title TEXT NOT NULL,
  description TEXT,
  priority TEXT CHECK(priority IN ('Low', 'Medium', 'High', 'Critical')),
  status TEXT CHECK(status IN ('Pending', 'In Progress', 'Completed', 'Cancelled')),
  due_date TEXT,
  created_at TEXT DEFAULT (datetime('now', 'localtime')),
  updated_at TEXT DEFAULT (datetime('now', 'localtime'))
);
```

## File Structure

```
04-task-manager/
├── app.R                  # Main application
├── R/
│   ├── database.R         # SQLite database operations
│   └── mod_task_form.R    # Form module for add/edit
├── www/                   # Static assets
├── tasks.sqlite           # Database file (auto-created)
└── README.md
```

## Running the App

```r
# From the app directory
shiny::runApp()

# Or from parent directory
shiny::runApp("apps/04-task-manager")
```

## Database Operations

The application automatically:
1. Creates the SQLite database file on first run
2. Creates required tables if they don't exist
3. Seeds sample tasks for demonstration

### Available Functions (database.R)

- `init_database()` - Initialize database and tables
- `get_all_tasks()` - Retrieve all tasks
- `get_filtered_tasks()` - Filter by status, priority, search term
- `get_task(id)` - Get single task by ID
- `create_task()` - Insert new task
- `update_task()` - Modify existing task
- `delete_task()` - Remove task
- `get_task_stats()` - Get summary statistics

## Visual Indicators

- **Border Colors**:
  - Red left border: Overdue task
  - Yellow left border: Due today
- **Priority Badges**: Color-coded by severity
- **Status Badges**: Color-coded by completion state
- **Strikethrough**: Completed tasks

## Notes

- The SQLite database file (`tasks.sqlite`) is created in the app directory
- All timestamps are stored in local time
- Sample tasks are seeded on first run for demonstration
