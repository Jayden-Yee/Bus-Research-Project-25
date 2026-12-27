library(dplyr)
library(purrr)
library(cli)
library(quarto)
library(fansi)

### Initial data profiling -----------------------------------------------

### Prints the cardinality and distribution of each attribute to console
# Arguments:
# Type = "C": profiles only attributes identified as character or factor
# Type = "I": profiles every other attribute type (i.e. integer and temporal)
# Type = "all" or any other string: profiles every attribute of any type
profile <- function(df, type = "all") {
  cardinality_header <- function() {
    cli_div(theme = list(h3 = list("margin-top" = 0, "margin-bottom" = 0)))
    cli_h3(col_blue("{.strong Cardinality}"))
    cli_end()
  }
  distribution_header <- function() {
    cli_div(theme = list(h3 = list("margin-top" = 0, "margin-bottom" = 0)))
    cli_h3(col_blue("{.strong Distribution}"))
    cli_end()
  }
  
  if(type == "C") {
    df <- df |>
      select(where(~(is.character(.x) | is.factor(.x))))
    cli_alert_info(col_red("Profiling only character and factor attributes"))
  } else if(type == "I") {
    df <- df |>
      select(where(~(!is.character(.x) & !is.factor(.x))))
    cli_alert_info(col_red("Profiling only non-character/non-factor attributes (i.e. integers and temporal)"))
  } else {
    cli_alert_info(col_red("Profiling all attributes"))
  }
  print_distribution <- function(col, var_name) {
    df <- tibble(x = col)
    
    cli_div(theme = list(h1 = list("margin-bottom" = 0)))
    cli_h1(col_red("{var_name} ({class(col)})"))
    
    # if column is nominal or ordinal:
    # 1. print number of categories and the category names
    # 2. print the count and percentage of each category
    if(is.character(col) | is.factor(col)) {
      count <- df |>
        count(x) |>
        mutate(percentage = round(n / length(col), 3) * 100)
      
      category_count <- nrow(filter(count, !is.na(x)))
      cardinality_header()
      cli_text("{.strong {category_count}}")
      for (i in 1:(category_count - 1)) {
        row <- count[i, ]
        cli_text("{row$x},")
      }
      cli_text("{count[category_count, ]$x}")
      
      distribution_header()
      for (i in 1:nrow(count)) {
        row <- count[i, ]
        cli_text("{.strong {row$x}:}")
        cli_text("{row$n} ({row$percentage}%)")
      }
      cat("\n")
      
      return(count)
    } 
    # if column is quantitative or temporal:
    # 1. print the range (min, max)
    # 2. print the count and percentage of NAs
    else {
      cardinality_header()
      cli_text("{.strong [{min(col, na.rm = TRUE)}, {max(col, na.rm = TRUE)}]}")
      
      distribution_header()
      cli_text("{.strong NA:}")
      na_count <- sum(is.na(col))
      cli_text("{na_count} ({round(na_count / length(col), 3) * 100}%)")
      cat("\n")
      
      return(summary(col))
    }
    return("")
  }
  # print column names
  cli_div(theme = list(h1 = list("margin-bottom" = 0)))
  cli_h1(col_red("Columns"))
  cat(colnames(df), sep = "\n")
  cat("")
  
  # loop through each column and print distribution
  print(imap(df, ~print_distribution(.x, .y)))
}

### Creates a full html report of the initial data profiling and writes to file
# Arguments:
# Type = "C": profiles only attributes identified as character or factor
# Type = "I": profiles every other attribute type (i.e. integer and temporal)
# Type = "all" or any other string: profiles every attribute of any type
profile_report <- function(df, type = "all", 
                           name = "profile_report", out_dir = "output",
                           font = "Arial", font_size = "11pt") {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  tmp_qmd <- paste0(name, ".qmd")
  html_file <- paste0(name, ".html")
  out_path <- file.path(out_dir, html_file)
  
  old_opts <- options(cli.num_colors = 256, cli.dynamic = FALSE)
  on.exit(options(old_opts), add = TRUE)
  
  tmp_txt <- tempfile(fileext = ".txt")
  con <- file(tmp_txt, open = "wt")
  on.exit({
    if (sink.number(type = "message") > 2) sink(type = "message")
    if (sink.number(type = "output") > 0) sink(type = "output")
    try(close(con), silent = TRUE)
  }, add = TRUE)
  
  sink(con, type = "output")
  sink(con, type = "message")
  profile(df, type = type)
  
  sink(type = "message")
  sink(type = "output")
  close(con)
  
  all_text <- readLines(tmp_txt, warn = FALSE)
  all_text <- gsub("\033G[0-9]+;|\033g", "", all_text)
  html_text <- sgr_to_html(all_text)
  
  qmd <- c(
    "---",
    'title: "Initial Data Profiling Report"',
    "format: { html: { embed-resources: true } }",
    "execute: { echo: false, warning: false, message: false }",
    "---",
    "```{=html}",
    paste0('<pre style="font-family: ', font, ', sans-serif; font-size: ', font_size, '; line-height: 1.4;">'),    
    html_text,
    "</pre>",
    "```"
  )
  
  writeLines(qmd, tmp_qmd)
  quarto_render(tmp_qmd, output_file = html_file, quiet = TRUE)
  file.rename(html_file, out_path)
  unlink(c(tmp_txt, tmp_qmd))
  browseURL(out_path)
}