# Builds one page of the site into docs/. The "knit:" line in each page calls
# this, so clicking Knit in RStudio is all you need to do.
#
# Fonts, icons and images stay in separate files that the pages share. Packed
# into the pages, they made each one 4-10 MB, and Googlebot reads only the
# first 2 MB of a page.
knit_page <- function(input_file, encoding, output_name) {
  root <- normalizePath(dirname(input_file), "/")
  docs <- file.path(root, "docs")

  # Copy the images and css files that this page mentions.
  page <- readLines(input_file, warn = FALSE)
  assets <- list.files(root, "[.](png|jpe?g|gif|svg|css)$", ignore.case = TRUE)
  used <- Filter(function(f) any(grepl(f, page, fixed = TRUE)), assets)
  file.copy(file.path(root, used), docs, overwrite = TRUE)

  out <- rmarkdown::render(input_file, encoding = encoding,
                           output_file = file.path(docs, output_name))

  # rmarkdown points images at the folder on this computer, which breaks them
  # online. Keep only the part after the folder.
  html <- readLines(out, warn = FALSE, encoding = "UTF-8")
  for (folder in unique(c(root, utils::URLencode(root))))
    html <- gsub(paste0(folder, "/"), "", html, fixed = TRUE)
  if (any(grepl("(src|href)=[\"']([A-Za-z]:[/\\\\]|file:)", html)))
    stop("A link in ", output_name, " still points to a file on this computer.")
  writeLines(html, out, useBytes = TRUE)
  invisible(out)
}
