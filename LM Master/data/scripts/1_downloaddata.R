library(zen4R)

download2020data <- function(team, year) {
  
  path <- "/Volumes/Untitled/SoccerMon/2020/"
  
  if (!dir.exists(path)) dir.create(path, recursive = TRUE)
  
  zip_file <- paste0(path, "objective-", team, "-", year, ".zip")
  
  zen4R::download_zenodo(
    "10.5281/zenodo.10033832",
    path = path,
    files = list(paste0("objective-", team, "-", year, ".zip")),
    timeout = 60000
  )
  
  unzip(zip_file, exdir = path)
  file.remove(zip_file)
}


#Example
download2020data(team = "TeamA", year = "2020")
download2020data(team = "TeamA", year = "2021")
download2020data(team = "TeamB", year = "2020")
download2020data(team = "TeamB", year = "2021")