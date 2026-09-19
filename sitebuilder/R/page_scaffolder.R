#' Create Quarto Page
#'
#' @import shiny
#' @import miniUI
#' @export
create_quarto_page <- function() {
  
  # Set the Quarto website root directory
  site_root <- fs::path_expand(
    "~/website/jonathan-durbs.github.io"
  )
  
  if (!fs::dir_exists(site_root)) {
    stop(
      "The website directory does not exist: ",
      site_root,
      call. = FALSE
    )
  }
  
  # Set the working directory to the website root
  setwd(site_root)
  
  # Use the website root directly as the page creation directory
  pages_base <- site_root
  
  # Find existing directories under the website root
  existing_dir_paths <- fs::dir_ls(
    pages_base,
    recurse = TRUE,
    type = "directory"
  )
  
  # Exclude hidden directories such as .git and .quarto
  existing_dir_paths <- existing_dir_paths[
    !grepl(
      paste0(
        "(^|[/\\\\])\\.",
        "|[/\\\\]\\.git([/\\\\]|$)"
      ),
      existing_dir_paths
    )
  ]
  
  # Display paths relative to the website root
  existing_dir_labels <- if (length(existing_dir_paths) > 0) {
    fs::path_rel(
      existing_dir_paths,
      start = site_root
    )
  } else {
    character()
  }
  
  existing_dirs <- c(
    "(Root / Top-Level)" = "",
    stats::setNames(
      existing_dir_paths,
      existing_dir_labels
    )
  )
  
  ui <- miniPage(
    gadgetTitleBar("Create Quarto Page"),
    
    miniContentPanel(
      selectInput(
        "parent_dir",
        "Parent Folder (Optional for Nesting)",
        choices = existing_dirs
      ),
      
      textInput(
        "title",
        "Page Title",
        placeholder = "e.g., Leaflet Mapping"
      ),
      
      textInput(
        "subtitle",
        "Subtitle",
        placeholder = "e.g., Spatial analysis in R"
      ),
      
      textInput(
        "slug",
        "Custom Folder Slug (Optional)",
        placeholder = "e.g., Test or maps/leaflet"
      ),
      
      textInput(
        "tags",
        "Categories/Tags (Comma Separated)",
        placeholder = "Maps, R, Spatial"
      ),
      
      dateInput(
        "date",
        "Publication Date",
        value = Sys.Date()
      ),
      
      checkboxInput(
        "draft",
        "Mark as Draft",
        value = FALSE
      )
    )
  )
  
  server <- function(input, output, session) {
    
    observeEvent(input$done, {
      req(input$title)
      
      # Use the custom slug, or derive one from the page title
      raw_slug <- if (nzchar(trimws(input$slug))) {
        trimws(input$slug)
      } else {
        trimws(input$title)
      }
      
      # Convert spaces to hyphens while preserving nested paths
      sanitized_slug <- tolower(
        gsub(
          "[^A-Za-z0-9/_-]",
          "",
          gsub("\\s+", "-", raw_slug)
        )
      )
      
      # Normalize slashes
      sanitized_slug <- gsub(
        "/+",
        "/",
        sanitized_slug
      )
      
      sanitized_slug <- gsub(
        "^/+|/+$",
        "",
        sanitized_slug
      )
      
      if (!nzchar(sanitized_slug)) {
        showNotification(
          "Please provide a valid title or slug.",
          type = "error"
        )
        return()
      }
      
      # Create the page directly under the website root
      #
      # With slug "Test", this becomes:
      # ~/website/jonathan-durbs.github.io/Test
      target_dir <- if (nzchar(input$parent_dir)) {
        fs::path(
          input$parent_dir,
          sanitized_slug
        )
      } else {
        fs::path(
          site_root,
          sanitized_slug
        )
      }
      
      if (fs::dir_exists(target_dir)) {
        showNotification(
          "Target directory already exists!",
          type = "error"
        )
        return()
      }
      
      fs::dir_create(
        target_dir,
        recurse = TRUE
      )
      
      # Format the YAML categories
      category_formatted <- if (nzchar(trimws(input$tags))) {
        parsed_tags <- trimws(
          unlist(strsplit(input$tags, ","))
        )
        
        paste0(
          "\ncategories:\n",
          paste0(
            "  - ",
            parsed_tags,
            collapse = "\n"
          )
        )
      } else {
        ""
      }
      
      author_name <- getOption(
        "sitebuilder.author",
        "Jonathan Durbin"
      )
      
      # Calculate the relative CSS path from the new page directory
      css_path <- fs::path_rel(
        fs::path(site_root, "styles.css"),
        start = target_dir
      )
      
      qmd_content <- glue::glue(
        '---
title: "{input$title}"
subtitle: "{input$subtitle}"
author: "{author_name}"
date: {format(input$date, "%Y-%m-%d")}
draft: {tolower(as.character(input$draft))}{category_formatted}
format:
  html:
    css: "{css_path}"
---

## Introduction

Write post content here...
'
      )
      
      target_file <- fs::path(
        target_dir,
        "index.qmd"
      )
      
      readr::write_file(
        qmd_content,
        target_file
      )
      
      stopApp()
      
      rstudioapi::documentOpen(
        target_file
      )
    })
    
    observeEvent(input$cancel, {
      stopApp()
    })
  }
  
  viewer <- dialogViewer(
    "New Quarto Page Generator",
    width = 520,
    height = 500
  )
  
  runGadget(
    ui,
    server,
    viewer = viewer
  )
}
