phf_team_logos <- read.csv("data-raw/phf_teams.csv")

usethis::use_data(phf_team_logos, overwrite = TRUE, version = 2)
