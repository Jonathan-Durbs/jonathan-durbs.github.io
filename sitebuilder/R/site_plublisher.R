#' Publish Pre-Rendered Quarto Site
#'
#' Syncs the pre-rendered `docs/` folder to the Captainsblog web server
#' Docker volume, sets proper permissions for Nginx, and commits changes to Git.
#' Uses base R file operations to eliminate external package dependencies (e.g., 'fs').
#'
#' @param target_dir Path to the Docker volume directory. Defaults to "~/docker/volumes/website".
#' @export
publish_site <- function(target_dir = "~/docker/volumes/website") {
  if (rstudioapi::isAvailable()) {
    rstudioapi::showDialog("Publishing Site", "Syncing pre-rendered site to web server...")
  }
  
  tryCatch({
    # Step 1: Verify pre-rendered docs/ directory using base R
    docs_folder <- normalizePath("docs", mustWork = FALSE)
    if (!dir.exists(docs_folder)) {
      stop("Publish failed: 'docs' directory was not found. Please render your site before publishing.")
    }
    
    # Step 2: Ensure target volume directory exists using base R
    target_path <- path.expand(target_dir)
    if (!dir.exists(target_path)) {
      dir.create(target_path, recursive = TRUE, showWarnings = FALSE)
    }
    
    # Step 3: Sync pre-rendered files to Docker volume
    message(paste("Syncing files to Docker volume:", target_path))
    if (nzchar(Sys.which("rsync"))) {
      system2("rsync", c("-av", "--delete", paste0(docs_folder, "/"), paste0(target_path, "/")))
    } else {
      system2("cp", c("-r", paste0(docs_folder, "/."), paste0(target_path, "/")))
    }
    
    # Step 4: Ensure readable permissions (755) for Nginx
    system2("chmod", c("-R", "755", docs_folder))
    system2("chmod", c("-R", "755", target_path))
    
    # Step 5: Git tracking (safe shell system call)
    if (nzchar(Sys.which("git"))) {
      system2("git", c("add", "."))
      commit_msg <- shQuote(paste("Automated Site Publish:", Sys.time()))
      tryCatch({
        system2("git", c("commit", "-m", commit_msg))
      }, error = function(e) {
        message("Git commit skipped: ", e$message)
      })
    }
    
    if (rstudioapi::isAvailable()) {
      rstudioapi::showDialog("Success", "Pre-rendered site synced successfully to Nginx volume!")
    }
  }, error = function(e) {
    if (rstudioapi::isAvailable()) {
      rstudioapi::showDialog("Publishing Error", e$message)
    }
  })
}
