# Header, footer and colours of the Word file. The reference document in
# inst/docx is written in the navy palette and carries {{tokens}} in its header
# and footer; a filled copy is made for each render.

reference_docx <- function(document, study = current_study()) {
  info <- document_info(document, study)
  tokens <- c(
    id = study$id %||% "[STUDY-ID]",
    document = info$title,
    sponsor = study$sponsor$name %||% "[Sponsor]",
    version = info$version,
    date = info$date,
    status = info$status
  )
  dir <- tempfile("trialdown-reference-")
  out <- tempfile("trialdown-reference-", fileext = ".docx")
  officer::unpack_folder(pkg_file("docx", "reference.docx"), dir)
  on.exit(unlink(dir, recursive = TRUE))

  from <- trial_palette("navy")
  to <- trial_palette(study$style %||% "navy")
  for (part in c("header1.xml", "footer1.xml", "styles.xml")) {
    f <- file.path(dir, "word", part)
    x <- paste(read_lines(f), collapse = "\n")
    for (t in names(tokens)) {
      x <- gsub(paste0("{{", t, "}}"), xml_escape(tokens[[t]]), x, fixed = TRUE)
    }
    for (k in names(from)) {
      x <- gsub(sub("#", "", from[[k]]), sub("#", "", to[[k]]), x, fixed = TRUE)
    }
    write_lines(x, f)
  }
  officer::pack_folder(dir, out)
  out
}

xml_escape <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
