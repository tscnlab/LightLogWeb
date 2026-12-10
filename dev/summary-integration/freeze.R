# Copy the application and its offline inputs. Fingerprint both trees.
source("dev/summary-integration/app.R")
id <- summary_integration_id()
destination <- file.path("/private/tmp", id)
files <- summary_integration_files()
if (!dir.exists(destination)) {
  for (dir in unique(dirname(files))) dir.create(file.path(destination,dir), recursive = TRUE, showWarnings = FALSE)
  for (file in files) stopifnot(file.copy(file, file.path(destination,file), overwrite = FALSE))
}
digest_files <- function(files) vapply(files, function(f) digest::digest(file=f, algo="sha256"), character(1), USE.NAMES = FALSE)
stopifnot(identical(digest_files(files),digest_files(file.path(destination,files))))
cat(id,"·",length(files),"matching inputs\n",destination,"\n",.libPaths()[1],"\n")
