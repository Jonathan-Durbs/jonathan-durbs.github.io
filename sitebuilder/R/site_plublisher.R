#' Publish Pre-Rendered Quarto Site
#'
#' Syncs the pre-rendered `docs/` folder to the Captainsblog web server
#' Docker volume, sets proper permissions for Nginx, and commits changes to Git.
#' Uses base R file operations to eliminate external package dependencies and system binary issues.
#'
#' @param target_dir Path to the Docker volume directory. Defaults to "/mnt/website" (or Sys.getenv("PUBLISH_TARGET_DIR")).
#' @export
publish_site <- function(target_dir = Sys.getenv("PUBLISH_TARGET_DIR", "/mnt/website")) {
  if (rstudioapi::isAvailable()) {
    rstudioapi::showDialog("Publishing Site", "Syncing pre-rendered site to web server volume...")
  }
  
  tryCatch({
    # Step 1: Verify pre-rendered docs/ directory using base R
    docs_folder <- normalizePath("docs", mustWork = FALSE)
    if (!dir.exists(docs_folder)) {
      stop("Publish failed: 'docs' directory was not found. Please render your site before publishing.")
    }
    
    # Step 2: Ensure target volume directory exists
    target_path <- path.expand(target_dir)
    if (!dir.exists(target_path)) {
      dir.create(target_path, recursive = TRUE, showWarnings = FALSE)
    }
    
    # Step 3: Pure Base R File Sync (Copy files & directories)
    message(paste("Syncing files to web server volume:", target_path))
    
    # Find all files and subdirectories inside docs/
    all_files <- list.files(docs_folder, full.names = TRUE, recursive = TRUE, include.dirs = TRUE)
    
    if (length(all_files) > 0) {
      # Calculate relative paths
      rel_paths <- substring(all_files, nchar(docs_folder) + 2)
      dest_paths <- file.path(target_path, rel_paths)
      
      # Recreate directory structure first
      dirs <- all_files[dir.exists(all_files)]
      if (length(dirs) > 0) {
        rel_dirs <- substring(dirs, nchar(docs_folder) + 2)
        target_dirs <- file.path(target_path, rel_dirs)
        for (d in target_dirs) {
          if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
        }
      }
      
      # Copy actual files
      files_only <- all_files[!dir.exists(all_files)]
      if (length(files_only) > 0) {
        rel_files_only <- substring(files_only, nchar(docs_folder) + 2)
        target_files_only <- file.path(target_path, rel_files_only)
        file.copy(from = files_only, to = target_files_only, overwrite = TRUE)
      }
    }
    
    # Step 4: Ensure proper Nginx permissions (755 for dirs, 644 for files) via base R
    all_target_items <- list.files(target_path, full.names = TRUE, recursive = TRUE, include.dirs = TRUE)
    
    Sys.chmod(target_path, mode = "0755")
    if (length(all_target_items) > 0) {
      target_dirs_only <- all_target_items[dir.exists(all_target_items)]
      target_files_only <- all_target_items[!dir.exists(all_target_items)]
      
      if (length(target_dirs_only) > 0) Sys.chmod(target_dirs_only, mode = "0755")
      if (length(target_files_only) > 0) Sys.chmod(target_files_only, mode = "0644")
    }
    
    # Step 5: Git tracking (safe shell system call)
    if (nzchar(Sys.which("git"))) {
      tryCatch({
        system2("git", c("add", "."), stdout = FALSE, stderr = FALSE)
        commit_msg <- shQuote(paste("Automated Site Publish:", Sys.time()))
        system2("git", c("commit", "-m", commit_msg), stdout = FALSE, stderr = FALSE)
      }, error = function(e) {
        message("Git commit skipped: ", e$message)
      })
    }
    
    if (rstudioapi::isAvailable()) {
      rstudioapi::showDialog("Success", "Pre-rendered site synced successfully to Nginx volume!")
    }
    message("Site published successfully!")
  }, error = function(e) {
    if (rstudioapi::isAvailable()) {
      rstudioapi::showDialog("Publishing Error", e$message)
    } else {
      stop(e)
    }
  })
}
