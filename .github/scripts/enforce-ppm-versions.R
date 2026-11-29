# Reinstall any repository package whose installed version is NEWER than
# PPM's source index, so the renv snapshot pins exactly what the render
# CI's PPM-restricted restore can serve. Sources of ahead-of-PPM drift:
#   - setup-r-dependencies' pak falling back to CRAN (RcppArmadillo, #407)
#   - BiocManager::install(update = TRUE) updating CRAN dependencies
#     alongside the Bioconductor release alignment (PMCMRplus, #490)
# Packages absent from PPM entirely (Bioc, GitHub sources) are skipped by
# construction; older-installed versions are handled by the dedicated
# Bioc alignment step. Fails hard when alignment is impossible so the
# weekly lockfile PR never pins an unrestorable version.
options(warn = 1)
repos <- Sys.getenv("RSPM")
if (!nzchar(repos)) stop("RSPM env is not set")
idx <- available.packages(repos = repos, type = "source")[, "Version"]
ip <- installed.packages(lib.loc = .libPaths())[, "Version"]
common <- intersect(rownames(ip), rownames(idx))
ahead <- common[vapply(common, function(p)
  utils::compareVersion(ip[[p]], idx[[p]]) > 0, logical(1))]
if (length(ahead)) {
  message("Reinstalling from PPM (CRAN drifted ahead): ",
          paste(ahead, collapse = ", "))
  install.packages(ahead, repos = repos)
  ip2 <- installed.packages(lib.loc = .libPaths())[, "Version"]
  still <- ahead[vapply(ahead, function(p)
    !identical(unname(ip2[[p]]), unname(idx[[p]])), logical(1))]
  if (length(still)) {
    stop("Could not align to PPM versions: ", paste(still, collapse = ", "))
  }
} else {
  message("All repository packages match PPM's index")
}
