# Portfolio Theme Configuration
# Consistent theming across all apps using bslib

library(bslib)

# Primary portfolio theme - professional and modern
portfolio_theme <- function(
    primary = "#2C3E50",
    secondary = "#18BC9C",
    success = "#18BC9C",
    info = "#3498DB",
    warning = "#F39C12",
    danger = "#E74C3C",
    base_font_size = "1rem"
) {
  bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = primary,
    secondary = secondary,
    success = success,
    info = info,
    warning = warning,
    danger = danger,
    base_font = font_google("Inter"),
    heading_font = font_google("Inter"),
    code_font = font_google("Fira Code"),
    "navbar-bg" = primary,
    "card-border-radius" = "0.5rem",
    "card-cap-bg" = "transparent"
  )
}

# Dark theme variant
portfolio_theme_dark <- function() {
  bs_theme(
    version = 5,
    bootswatch = "darkly",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter"),
    code_font = font_google("Fira Code"),
    "card-border-radius" = "0.5rem"
  )
}

# Value box styling helper
value_box_theme <- function(
    title,
    value,
    subtitle = NULL,
    icon = NULL,
    theme_color = "primary"
) {
  list(
    title = title,
    value = value,
    subtitle = subtitle,
    icon = icon,
    theme_color = theme_color
  )
}
