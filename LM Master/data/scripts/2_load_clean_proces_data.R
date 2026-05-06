library(ggplot2)
library(dplyr)
library(arrow)
library(lubridate)
library(data.table)
library(furrr)
library(purrr)


#####load_data(): function to change from .PARQUET to RDS####
# Only need to run once #

load_data <- function(year_path_folder){
  
  files <- list.files(
    year_path_folder,
    recursive = TRUE,
    full.names = TRUE,
    pattern = "\\.parquet$"
  )
  
  cat("File parquet trovati:", length(files), "\n")
  
  for (i in seq_along(files)){
    
    file <- files[i]
    
    cat("Processing:", i, "/", length(files), "\n")
    
    df <- arrow::read_parquet(file)
    
    saveRDS(df, file = sub("\\.parquet$", ".rds", file))
    
    file.remove(file)  # libera spazio
  }
}



#####function to create a resume database of trainings####
# Only need to run once, it demores 1 houre minimum #

create_database_fast <- function(year_path_folder, output_file = "output/database.Rdata"){
  
  resume_file <- function(file, year_path_folder) {
    
    df <- readRDS(file)
    
    # --- data dal path ---
    rel_path <- gsub(paste0("^", year_path_folder, "/"), "", file)
    parts <- strsplit(rel_path, "/")[[1]]
    day <- parts[2]
    date_session <- as.Date(day)
    
    # --- preprocess GPS ---
    df_gps <- df %>%
      distinct(time, .keep_all = TRUE) %>%
      arrange(time) %>%
      mutate(speed_kmh = speed * 3.6)
    
    # duration
    df <- df %>% mutate(time = hms::as_hms(time))
    duration <- as.numeric(max(df$time) - min(df$time), units = "secs")
    
    # player
    player_name <- df$player_name[1]
    
    # distance
    dist_total <- sum(df_gps$speed * 0.1, na.rm = TRUE)
    dist_21 <- sum((df_gps$speed * 0.1) * (df_gps$speed_kmh > 21), na.rm = TRUE)
    
    # sprints
    n_sprints <- sum(
      df_gps$speed_kmh > 21 & lag(df_gps$speed_kmh, default = 0) <= 21,
      na.rm = TRUE
    )
    
    # playerload
    df <- df %>%
      mutate(
        d_acc_x = c(0, diff(accl_x)),
        d_acc_y = c(0, diff(accl_y)),
        d_acc_z = c(0, diff(accl_z)),
        pl_inst = sqrt(d_acc_x^2 + d_acc_y^2 + d_acc_z^2)
      )
    
    playerload <- sum(df$pl_inst, na.rm = TRUE) / 100
    
    # heart rate
    hr_mean <- mean(df_gps$heart_rate[df_gps$heart_rate > 0], na.rm = TRUE)
    hr_max <- max(df_gps$heart_rate, na.rm = TRUE)
    
    tibble(
      date = date_session,
      player = player_name,
      duration = duration,
      distance = dist_total,
      distance_21 = dist_21,
      sprints_21 = n_sprints,
      playerload = playerload,
      hr_mean = hr_mean,
      hr_max = hr_max
    )
  }
  
  # ✅ SOLO file RDS (fix fondamentale)
  files <- list.files(
    year_path_folder,
    recursive = TRUE,
    full.names = TRUE,
    pattern = "\\.rds$"
  )
  
  # applica funzione
  df_final <- map_dfr(files, resume_file, year_path_folder = year_path_folder)
  
  # crea cartella output se serve
  if (!dir.exists(dirname(output_file))) {
    dir.create(dirname(output_file), recursive = TRUE)
  }
  
  save(df_final, file = output_file)
  
  return(df_final)
}

load_data("/Volumes/Untitled/SoccerMon/data_TeamB/2021")
load_data("/Volumes/Untitled/SoccerMon/data_TeamB/2020")

# Example of command #
obj_2020 = create_database_fast("/Volumes/Untitled/SoccerMon/data/2020")
obj = create_database_fast("/Volumes/Untitled/SoccerMon/data/2021")

obj_2020_b = create_database_fast("/Volumes/Untitled/SoccerMon/data_TeamB/2020")
obj_2021_b =  create_database_fast("/Volumes/Untitled/SoccerMon/data_TeamB/2021")

library(writexl)

# funzione generica per salvare una lista di data frame in Excel
# funzione per salvare una lista di data frame in CSV
save_db_to_csv <- function(db, path, prefix) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE)
  
  for (name in names(db)) {
    file_path <- file.path(path, paste0(prefix, "_", name, ".csv"))
    write.csv(db[[name]], file_path, row.names = FALSE)
  }
}

# salva il database 2020
save_db_to_csv(
  db = obj_2020,
  path = "/Volumes/Untitled/SoccerMon/output/2020_csv",
  prefix = "2020"
)

save_db_to_csv(
  db = obj_2020_b,
  path = "/Volumes/Untitled/SoccerMon/output/2020_csv_B",
  prefix = "2020"
)

# salva il database 2021
save_db_to_csv(
  db = obj_2021_b,
  path = "/Volumes/Untitled/SoccerMon/output/2021_csv_B",
  prefix = "2021"
)



