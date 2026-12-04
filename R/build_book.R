#' Build a bookdown project in isolated sessions
#'
#' This function automates the process of building a Bookdown project with `new_session = TRUE`.
#' It copies and injects setup and chapter files, gives each chapter the objects of a master file saved
#' with [cwp_save_object()], and restores the working directory after completion.
#'
#' @param master_qs_rel Path to the master file (.rds), relative to the initial working directory: a
#'   named list (or an environment, as written by earlier versions) of the objects the chapters use,
#'   mostly paths of files saved with [cwp_save_object()].
#' @param orig_setup_rmd Path to the Setup_markdown.Rmd file (typically via `system.file()`).
#' @param src_paths Character vector of source Rmd paths to include in the book.
#' @param book_filename Filename (without extension) for the output book.
#' @param output_dir Directory where the rendered book will be placed.
#' @param template Path to the LaTeX template (.tex) to use for PDF output.
#' @param output_format Output format string for `render_book`, e.g. "bookdown::pdf_book" or "bookdown::html_book".
#' @param new_session Logical; if TRUE, each chapter is rendered in a new R session.
#' @param delete_merged_file Logical; passed to Bookdown to delete intermediate merged files.
#' @param root Root directory of the project where Bookdown should run (defaults to here::here()).
#'
#' @import bookdown yaml fs here knitr
#'
#' @examples
#' \dontrun{
#' build_book(
#'   master_qs_rel = "everything_for_bookdown_fixed.rds",
#'   orig_setup_rmd = system.file("rmd/Setup_markdown.Rmd", package = "CWP.dataset"),
#'   src_paths = c(
#'     system.file("rmd/index.Rmd", package = "CWP.dataset"),
#'     system.file("rmd/first_and_first_to_last_and_process.Rmd", package = "CWP.dataset"),
#'     system.file("rmd/all_child_process.Rmd", package = "CWP.dataset"),
#'     system.file("rmd/Annexenew.Rmd", package = "CWP.dataset")
#'   ),
#'   book_filename = "tableau_recapbookdowntest",
#'   output_dir = "_book",
#'   template = system.file("rmd/template.tex", package = "CWP.dataset"),
#'   output_format = "bookdown::pdf_document2",
#'   new_session = TRUE,
#'   delete_merged_file = TRUE
#' )
#' }
#' @export
build_book <- function(master_qs_rel,
                       orig_setup_rmd = system.file("rmd/Setup_markdown.Rmd", package = "CWP.dataset"),
                       src_paths = c(
                         system.file("rmd/index.Rmd", package = "CWP.dataset"),
                         system.file("rmd/first_and_first_to_last_and_process.Rmd", package = "CWP.dataset"),
                         system.file("rmd/all_child_process.Rmd", package = "CWP.dataset"),
                         system.file("rmd/Annexenew.Rmd", package = "CWP.dataset")
                       ),
                       book_filename = "tableau_recapbookdowntest",
                       output_dir = "_book",
                       template = system.file("rmd/template.tex", package = "CWP.dataset"),
                       output_format = "bookdown::pdf_document2",
                       new_session = TRUE,
                       delete_merged_file = TRUE,
                       root = here::here()) {
  # Store original working directory and compute absolute master Qs path
  orig_wd <- getwd()
  on.exit(setwd(orig_wd), add = TRUE)
  # In one session the chapters are merged: their setup chunks share labels
  old_options <- options(knitr.duplicate.label = "allow")
  on.exit(options(old_options), add = TRUE)
  master_qs_abs <- fs::path_abs(master_qs_rel, start = orig_wd)

  # Read the master file (a named list, or an environment written by earlier
  # versions) and make its paths absolute
  master <- cwp_read_object(master_qs_abs)
  if (is.environment(master)) master <- as.list(master, all.names = TRUE)
  fixed <- lapply(master, function(val) {
    if (is.character(val) && length(val) > 0 && any(grepl("[./]", val))) {
      val <- as.character(fs::path_abs(val, start = orig_wd))
    }
    val
  })
  fixed_qs <- "everything_for_bookdown_fixed.rds"
  if (file.exists(fixed_qs)) unlink(fixed_qs)
  cwp_save_object(fixed, fixed_qs)
  master_qs_abs <- fs::path_abs(fixed_qs, start = orig_wd)

  # Prepare Bookdown configuration
  dest_files <- basename(src_paths)
  book_cfg <- list(
    book_filename      = book_filename,
    output_dir         = output_dir,
    delete_merged_file = delete_merged_file,
    new_session        = new_session,
    rmd_files          = dest_files,
    template           = template
  )

  # Set working directory to project root
  setwd(root)

  # Write _bookdown.yml
  yaml::write_yaml(book_cfg, "_bookdown.yml")

  # Copy setup and source Rmd files
  fs::file_copy(orig_setup_rmd, "Setup_markdown.Rmd", overwrite = TRUE)
  fs::file_copy(src_paths, dest_files, overwrite = TRUE)

  # Inject load and setup chunks into each Rmd
  for (dest in dest_files) {
    lines <- readLines(dest, warn = FALSE)
    chunk_load_master <- c(
      "```{r load_master, include=FALSE}",
      sprintf("master_list <- CWP.dataset::cwp_read_object('%s')", master_qs_abs),
      "if (is.environment(master_list)) master_list <- as.list(master_list, all.names = TRUE)",
      "knitr::opts_chunk$set(duplicate.label = 'allow')",
      # The children (comparison.Rmd...) are knitted several times per chapter
      "options(knitr.duplicate.label = 'allow')",
      # Chapters can be rendered in a new R session: pass the choice on
      sprintf("options(CWP.dataset.interactive = %s)", isTRUE(getOption("CWP.dataset.interactive", TRUE))),
      # Into the environment of the chapter, not the global one of the caller
      "list2env(master_list, envir = environment())",
      "rm(master_list)",
      "```", ""
    )
    chunk_setup <- c(
      "```{r setup, include=FALSE, child='Setup_markdown.Rmd'}", "", "```", ""
    )
    writeLines(c(chunk_load_master, chunk_setup, lines), con = dest)
  }
  # Build the book. Without new sessions, the chapters are knitted in a new
  # environment: they only see what the master file gives them.
  output_dir_abs <- fs::path_abs(output_dir, start = orig_wd)
  bookdown::render_book(
    input         = dest_files,
    config_file   = "_bookdown.yml",
    output_dir    = output_dir_abs,
    output_format = output_format,
    envir         = new.env(parent = globalenv())
  )

  # Cleanup temporary files (with new sessions, bookdown leaves the Markdown of
  # each chapter in the output directory)
  fs::file_delete(dest_files)
  chapter_md <- file.path(output_dir_abs, sub("\\.Rmd$", ".md", dest_files))
  unlink(chapter_md[file.exists(chapter_md)])
  fs::file_delete("Setup_markdown.Rmd")
  fs::file_delete("_bookdown.yml")
  # Restore original working directory
  setwd(orig_wd)
  fs::file_delete(fixed_qs)

  message("Build completed successfully.")
}
