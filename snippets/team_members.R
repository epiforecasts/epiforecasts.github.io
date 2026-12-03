team <- fs::dir_ls("_data/team", regexp = "\\w+\\-\\w+\\.yml") |>
  purrr::map(yaml::read_yaml)

# Longest-standing members first, by the start of their earliest position
first_start <- purrr::map_vec(team, \(x) {
  min(as.Date(purrr::map_chr(x$position, \(y) as.character(y$start))))
})
team <- team[order(first_start)]

## keep current team members
current_team <- team |>
  purrr::keep(\(x) {
    any(purrr::map_lgl(x$position, \(y) {
      is.null(y$end) || y$end > Sys.Date()
    }))
  })
