project_dir <- normalizePath(".", winslash = "/", mustWork = TRUE)
local_lib <- file.path(project_dir, "_local_r_libs")

if (!dir.exists(local_lib)) {
  dir.create(local_lib, recursive = TRUE)
}

.libPaths(c(local_lib, .libPaths()))

required_pkgs <- c("ggplot2", "rlang")
optional_pkgs <- c("GGally", "patchwork")

missing_required <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_required) > 0) {
  install.packages(missing_required, lib = local_lib, repos = "https://cloud.r-project.org")
}

missing_optional <- optional_pkgs[!vapply(optional_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_optional) > 0) {
  tryCatch(
    install.packages(missing_optional, lib = local_lib, repos = "https://cloud.r-project.org"),
    error = function(e) {
      message("Optional package install failed: ", paste(missing_optional, collapse = ", "))
      message("Install it manually if you want the full correlation-pairs plot with diagonal distributions.")
    }
  )
}

install.packages(
  pkgs = project_dir,
  repos = NULL,
  type = "source",
  lib = local_lib,
  INSTALL_opts = "--no-lock"
)

message("Installed bdbplots to: ", local_lib)
message(".libPaths() now starts with: ", .libPaths()[1])
