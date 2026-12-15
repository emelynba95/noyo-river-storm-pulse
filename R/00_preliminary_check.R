project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (tolower(basename(project_dir)) == "final_project" ||
    !file.exists(file.path(project_dir, "index.qmd")) ||
    !dir.exists(file.path(project_dir, "data", "inputs"))) {
  stop("Run from the portable project root, not the original FINAL_PROJECT or R folder.")
}

dir.create(project_dir,
           recursive = TRUE,
           showWarnings = FALSE)

folders <- c("R", "data", "outputs", "figures")

for (folder in folders) {
  dir.create(
    file.path(project_dir, folder),
    showWarnings = FALSE
  )
}

list.files(project_dir)