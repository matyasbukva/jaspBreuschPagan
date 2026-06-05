### ==========================================================================
### Telepito script a jaspGgplotBuilder JASP-modulhoz
### ==========================================================================
###
### HASZNALAT:
###   1. Nyisd meg a jaspGgplotBuilder.Rproj fajlt RStudio-ban.
###   2. Console-ban:  source("install.R")
###   3. A vegen kiirja a Project library utvonalat.
###   4. JASP -> Preferences -> Advanced -> Development module:
###         Project library : <a kiirt utvonal>
###         Module name     : jaspGgplotBuilder
###      majd a Modules listaban refresh.
### ==========================================================================

message("\n=== jaspGgplotBuilder telepito script ===\n")

if (!file.exists("DESCRIPTION") || !dir.exists("inst"))
  stop("Ezt a modul fo mappajabol futtasd (ahol a DESCRIPTION es az inst van).")

if (!requireNamespace("renv", quietly = TRUE)) {
  message("Az 'renv' nincs telepitve. Telepitem...")
  install.packages("renv", repos = "https://cloud.r-project.org")
}

renv::consent(provided = TRUE)

if (is.null(renv::project())) {
  if (file.exists("renv.lock")) { message("Van renv.lock, aktivalom."); renv::activate() }
  else { message("Nincs renv.lock, inicializalom (renv::init)."); renv::init(bare = TRUE, restart = FALSE) }
} else message("Mar aktiv renv projekt.")

if (file.exists("renv.lock")) {
  message("Lockfile szinkronizalasa (renv::restore)...")
  try(renv::restore(clean = FALSE, prompt = FALSE), silent = TRUE)
}

message("\nA modul es fuggosegeinek telepitese (renv::install)...\n")
renv::install(".", prompt = FALSE)

message("\nLockfile frissitese (renv::snapshot)...")
try(renv::snapshot(prompt = FALSE), silent = TRUE)

libPath <- .libPaths()[1]
message("\n==========================================================")
message(" KESZ! Ezt add meg a JASP-ban:")
message("----------------------------------------------------------")
message(" Project library : ", libPath)
message(" Module name     : jaspGgplotBuilder")
message("==========================================================\n")

## GitHub token, ha 401/403: usethis::edit_r_environ() -> GITHUB_PAT=... -> Restart R
