#' Create Quarto Page
#'
#' Interactive GUI gadget to scaffold a new Quarto post or page with YAML header.
#' Targets the Quarto website root directory and creates a folder named directly after
#' the slugified page title, including user-specified tags/categories in the YAML front matter.
#'
#' @param site_dir Path to the Quarto site root directory. Defaults to "~/website/jonathan-durbs.github.io".
#' @export
create_quarto_page <- function(site_dir = "~/website/jonathan-durbs.github.io") {
  # Resolve expanded site directory path; fallback to getwd() if target doesn't exist
  expanded_site_dir <- path.expand(site_dir)
  if (!dir.exists(expanded_site_dir)) {
    expanded_site_dir <- getwd()
  }
  
  # Scan existing top-level directories inside the Quarto site root folder
  existing_dirs <- list.dirs(expanded_site_dir, full.names = FALSE, recursive = FALSE)
  
  # Filter out hidden folders, build outputs, and package system folders
  ignored_dirs <- c("docs", "site_libs", "sitebuilder", "_site", "_freeze", ".git", ".quarto", ".Rproj.user")
  valid_dirs <- setdiff(existing_dirs, ignored_dirs)
  valid_dirs <- valid_dirs[!grep("^\\.", valid_dirs)]
  
  # Default section options
  default_sections <- c("Posts" = "posts", "About" = "about", "Projects" = "projects", "Fun Stuff" = "fun_stuff")
  
  # Dynamically construct selection options for UI
  dir_choices <- default_sections
  for (d in valid_dirs) {
    if (!d %in% dir_choices) {
      formatted_label <- paste0(toupper(substr(d, 1, 1)), substring(d, 2))
      dir_choices[formatted_label] <- d
    }
  }
  dir_choices["Custom / New Subfolder..."] <- "custom"
  dir_choices <- dir_choices[!duplicated(dir_choices)]
  
  ui <- miniUI::miniPage(
    miniUI::gadgetTitleBar("Create Quarto Page"),
    miniUI::miniContentPanel(
      shiny::textInput("title", "Page / Post Title:", placeholder = "e.g., My New Research Page"),
      shiny::selectInput("section", "Target Folder / Section:", choices = dir_choices),
      shiny::conditionalPanel(
        condition = "input.section == 'custom'",
        shiny::textInput("custom_section", "Custom Subfolder Path:", placeholder = "e.g., about/subfolder or research")
      ),
      shiny::textInput("author", "Author:", value = "Jonathan"),
      shiny::textInput("tags", "Tags / Categories (comma-separated):", placeholder = "e.g., R, Docker, Quarto, Web"),
      shiny::checkboxInput("draft", "Mark as Draft?", value = FALSE)
    )
  )
  
  server <- function(input, output, session) {
    shiny::observeEvent(input$done, {
      shiny::req(input$title)
      
      # Determine section directory
      target_folder <- if (input$section == "custom") input$custom_section else input$section
      shiny::req(target_folder)
      
      # Create clean folder slug purely from the title
      slug <- tolower(gsub("[^a-zA-Z0-9]+", "-", input$title))
      slug <- gsub("^-|-$", "", slug)
      
      full_dir_path <- file.path(expanded_site_dir, target_folder, slug)
      
      if (!dir.exists(full_dir_path)) {
        dir.create(full_dir_path, recursive = TRUE, showWarnings = FALSE)
      }
      
      file_path <- file.path(full_dir_path, "index.qmd")
      
      # Process tags into YAML list format
      tags_str <- ""
      if (nzchar(trimws(input$tags))) {
        tag_list <- trimws(unlist(strsplit(input$tags, ",")))
        tag_list <- tag_list[nzchar(tag_list)]
        if (length(tag_list) > 0) {
          formatted_tags <- paste0("  - \"", tag_list, "\"", collapse = "\n")
          tags_str <- paste0("categories:\n", formatted_tags, "\n")
        }
      }
      
      # Generate YAML front matter
      yaml_content <- sprintf(
        "---\ntitle: \"%s\"\nauthor: \"%s\"\ndate: \"%s\"\n%sdraft: %s\n---\n\nWrite your content here...\n",
        input$title, input$author, Sys.Date(), tags_str, tolower(as.character(input$draft))
      )
      
      writeLines(yaml_content, file_path)
      
      if (rstudioapi::isAvailable()) {
        rstudioapi::navigateToFile(file_path)
        rstudioapi::showDialog("Success", paste("Created new page at:", file_path))
      } else {
        message("Created new page at: ", file_path)
      }
      shiny::stopApp()
    })
    
    shiny::observeEvent(input$cancel, {
      shiny::stopApp()
    })
  }
  
  shiny::runGadget(ui, server, viewer = shiny::dialogViewer("Create Quarto Page", width = 450, height = 480))
}
