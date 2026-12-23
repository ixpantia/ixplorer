testthat::test_that("git commands are well executed", {
  testthat::expect_silent(ixplorer::set_git_credentials_cache(global = TRUE,
                                                                hours = 6))

  testthat::expect_silent(ixplorer::set_git_credentials_cache(global = FALSE, hours = 8))

  testthat::expect_silent(ixplorer::set_git_timeout(timeout = 14402, global = TRUE))

  testthat::expect_silent(ixplorer::set_git_timeout(timeout = 14403, global = FALSE))

  testthat::expect_silent(ixplorer::fijar_tiempo_credenciales(pausa = 14404, global = FALSE))

  testthat::expect_silent(ixplorer::fijar_tiempo_credenciales(pausa = 14405, global = TRUE))
})

testthat::test_that("set_git_credentials_cache sets valid credential.helper without --replace-all", {
  testthat::skip_if(Sys.which("git") == "", "git is not available")

  old_git_config_global <- Sys.getenv("GIT_CONFIG_GLOBAL", unset = NA_character_)
  tmp_gitconfig <- tempfile("gitconfig_")
  file.create(tmp_gitconfig)
  on.exit({
    if (is.na(old_git_config_global)) {
      Sys.unsetenv("GIT_CONFIG_GLOBAL")
    } else {
      Sys.setenv(GIT_CONFIG_GLOBAL = old_git_config_global)
    }
    unlink(tmp_gitconfig)
  }, add = TRUE)

  Sys.setenv(GIT_CONFIG_GLOBAL = tmp_gitconfig)

  # Pre-populate credential.helper = cache as described in issue #165
  status <- system2("git", c("config", "--global", "credential.helper", "cache"))
  testthat::expect_equal(status, 0)

  testthat::expect_silent(ixplorer::set_git_credentials_cache(hours = 6, global = TRUE))

  helpers <- system2(
    "git",
    c("config", "--global", "--get-all", "credential.helper"),
    stdout = TRUE
  )
  testthat::expect_equal(helpers, "cache --timeout=21600")
})

