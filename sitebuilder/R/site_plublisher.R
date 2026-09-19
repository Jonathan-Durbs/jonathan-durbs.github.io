#' Publish Pre-Rendered Quarto Site
#'
#' Syncs the pre-rendered `docs/` folder to the Captainsblog web server
#' Docker volume, sets proper permissions for Nginx, and commits changes to Git.
#'
#' @param target_dir Path to the Docker volume directory. Defaults to "~/docker/volumes/website".
#' @export
publish_site <- function(target_dir = "~/docker/volumes/website") {
  if (rstudioapi::isAvailable()) {
    rstudioapi::showDialog("Publishing Site", "Syncing pre-rendered site to web server...")
  }
  
  tryCatch({
    # Step 1: Verify that already-rendered docs/ folder exists
    docs_folder <- fs::path_real("docs")
    if (!fs::dir_exists(docs_folder)) {
      stop("Publish failed: 'docs' directory was not found. Please render your site before publishing.")
    }
    
    # Step 2: Ensure target volume directory exists
    target_path <- fs::path_expand(target_dir)
    if (!fs::dir_exists(target_path)) {
      fs::dir_create(target_path, recurse = TRUE)
    }
    
    # Step 3: Sync pre-rendered files to Docker volume
    message(paste("Syncing files to Docker volume:", target_path))
    if (nzchar(Sys.which("rsync"))) {
      system2("rsync", c("-av", "--delete", paste0(docs_folder, "/"), paste0(target_path, "/")))
    } else {
      items <- fs::dir_ls(docs_folder)
      for (item in items) {
        dest <- fs::path(target_path, fs::path_file(item))
        if (fs::is_dir(item)) {
          if (fs::dir_exists(dest)) fs::dir_delete(dest)
          fs::dir_copy(item, dest, overwrite = TRUE)
        } else {
          fs::file_copy(item, dest, overwrite = TRUE)
        }
      }
    }
    
    # Step 4: Ensure readable permissions (755) for Nginx
    system2("chmod", c("-R", "755", docs_folder))
    system2("chmod", c("-R", "755", target_path))
    
    # Step 5: Git tracking with shell-quoted commit message
    commit_msg <- shQuote(paste("Automated Site Publish:", Sys.time()))
    if (nzchar(Sys.which("git"))) {
      system2("git", c("add", "."))
      system2("git", c("commit", "-m", commit_msg))
    } else if (requireNamespace("gert", quietly = TRUE) && gert::git_is_repo()) {
      gert::git_add(files = ".")
      gert::git_commit(message = paste("Automated Site Publish:", Sys.time()))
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
