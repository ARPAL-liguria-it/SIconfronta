# Run by the docker workflow: the reports must be created inside the image,
# by the user that runs the app and without a network connection
helpers <- new.env(parent = asNamespace("SIconfronta"))
sys.source("/tmp/helper-report.R", envir = helpers)

for (aim in helpers$aims) {
  for (format in c("pdf", "docx")) {
    output <- tempfile(fileext = paste0(".", format))
    SIconfronta:::render_report(output, helpers$app_params(aim), format)
    stopifnot(file.size(output) > 10000)
    cat(aim, format, file.size(output), "bytes\n")
  }
}
