library(DBI)
library(RSQLite)
library(readxl)
library(openxlsx)

# ---- Users stored as Excel instead of SQLite ----
get_users_path <- function() "D:/new_project/users.xlsx"

read_users_df <- function() {
  path <- get_users_path()
  if (file.exists(path)) {
    df <- read.xlsx(path)
    if (is.null(df) || nrow(df) == 0) {
      df <- data.frame(username=character(), password=character(), name=character(),
                       phone=character(), gmail=character(), stringsAsFactors = FALSE)
    }
    return(df)
  }
  data.frame(username=character(), password=character(), name=character(),
             phone=character(), gmail=character(), stringsAsFactors = FALSE)
}

write_users_df <- function(df) {
  write.xlsx(df, get_users_path(), overwrite = TRUE)
}

add_user <- function(username, password, name, phone, gmail) {
  users <- read_users_df()
  new_row <- data.frame(username=username, password=password, name=name,
                        phone=phone, gmail=gmail, stringsAsFactors = FALSE)
  users <- rbind(users, new_row)
  write_users_df(users)
}

check_login <- function(username, password) {
  users <- read_users_df()
  if (nrow(users) == 0) return(users)
  users[users$username == username & users$password == password, ]
}

username_exists <- function(username) {
  users <- read_users_df()
  if (nrow(users) == 0) return(FALSE)
  username %in% users$username
}

update_user <- function(old_username, new_username, new_password, new_name, new_phone, new_gmail) {
  users <- read_users_df()
  idx <- which(users$username == old_username)
  if (length(idx) == 0) stop("User not found.")
  users$username[idx] <- new_username
  users$password[idx] <- new_password
  users$name[idx]     <- new_name
  users$phone[idx]     <- new_phone
  users$gmail[idx]     <- new_gmail
  write_users_df(users)
}

delete_user <- function(username) {
  users <- read_users_df()
  users <- users[users$username != username, ]
  write_users_df(users)
}

# ---- Course / job role / skills database (sqlite) ----
get_db_conn <- function() {
  db_path <- "D:/new_project/career_matrix_local.sqlite"
  con <- dbConnect(RSQLite::SQLite(), dbname = db_path)
  
  if (!dbExistsTable(con, "courses")) {
    message("Initializing local database storage tables...")
    
    if (file.exists("D:/new_project/coursefile.xlsx")) {
      cf <- read_excel("D:/new_project/coursefile.xlsx", sheet = "Sheet1")
      courses_normalized <- data.frame(stream = character(), course = character(), stringsAsFactors = FALSE)
      for (col_name in colnames(cf)) {
        clean_stream <- trimws(col_name)
        vals <- cf[[col_name]]
        courses_list <- vals[!is.na(vals) & trimws(vals) != ""]
        if (length(courses_list) > 0) {
          courses_normalized <- rbind(courses_normalized,
                                      data.frame(stream = clean_stream, course = trimws(courses_list), stringsAsFactors = FALSE))
        }
      }
      dbWriteTable(con, "courses", courses_normalized, overwrite = TRUE, row.names = FALSE)
    } else {
      warning("coursefile.xlsx not found in D:/new_project - 'courses' table not created.")
    }
    
    if (file.exists("D:/new_project/data.xlsx")) {
      jobs_normalized <- read_excel("D:/new_project/data.xlsx", sheet = 1)
      jobs_normalized$course <- trimws(jobs_normalized$course)
      jobs_normalized$job_role <- trimws(jobs_normalized$job_role)
      jobs_normalized <- jobs_normalized[!is.na(jobs_normalized$course) & jobs_normalized$course != "" &
                                           !is.na(jobs_normalized$job_role) & jobs_normalized$job_role != "", ]
      dbWriteTable(con, "job_roles", jobs_normalized, overwrite = TRUE, row.names = FALSE)
    } else {
      warning("data.xlsx not found in D:/new_project - 'job_roles' table not created.")
    }
    
    if (file.exists("D:/new_project/skills.xlsx")) {
      sf <- read_excel("D:/new_project/skills.xlsx", sheet = "Skills Grid")
      skills_normalized <- data.frame(job_role = character(), skill = character(), stringsAsFactors = FALSE)
      for (col_name in colnames(sf)) {
        clean_job <- trimws(col_name)
        vals <- sf[[col_name]]
        skills_list <- vals[!is.na(vals) & trimws(vals) != ""]
        if (length(skills_list) > 0) {
          skills_normalized <- rbind(skills_normalized,
                                     data.frame(job_role = clean_job, skill = trimws(skills_list), stringsAsFactors = FALSE))
        }
      }
      dbWriteTable(con, "skills", skills_normalized, overwrite = TRUE, row.names = FALSE)
    } else {
      warning("skills.xlsx not found in D:/new_project - 'skills' table not created.")
    }
  }
  if (!dbExistsTable(con, "streams")) {
    dbWriteTable(con, "streams", data.frame(stream = c("ITI", "Diploma", "UG", "PG"), stringsAsFactors = FALSE),
                 overwrite = TRUE, row.names = FALSE)
  }
  
  return(con)
}

# ---- Admin: add new taxonomy entries ----
add_stream <- function(stream) {
  con <- get_db_conn(); on.exit(dbDisconnect(con))
  dbExecute(con, "INSERT INTO streams (stream) VALUES (?)", params = list(trimws(stream)))
}

add_course <- function(stream, course) {
  con <- get_db_conn(); on.exit(dbDisconnect(con))
  dbExecute(con, "INSERT INTO courses (stream, course) VALUES (?, ?)", params = list(trimws(stream), trimws(course)))
}

add_job_role <- function(course, job_role) {
  con <- get_db_conn(); on.exit(dbDisconnect(con))
  dbExecute(con, "INSERT INTO job_roles (course, job_role) VALUES (?, ?)", params = list(trimws(course), trimws(job_role)))
}

add_skill <- function(job_role, skill) {
  con <- get_db_conn(); on.exit(dbDisconnect(con))
  dbExecute(con, "INSERT INTO skills (job_role, skill) VALUES (?, ?)", params = list(trimws(job_role), trimws(skill)))
}

# ---- Admin: read taxonomy lists (used to populate dropdowns app-wide) ----
get_all_streams <- function() {
  con <- get_db_conn(); on.exit(dbDisconnect(con))
  sort(unique(dbGetQuery(con, "SELECT stream FROM streams")$stream))
}

get_all_courses <- function() {
  con <- get_db_conn(); on.exit(dbDisconnect(con))
  sort(unique(dbGetQuery(con, "SELECT course FROM courses")$course))
}

get_all_job_roles <- function() {
  con <- get_db_conn(); on.exit(dbDisconnect(con))
  sort(unique(dbGetQuery(con, "SELECT job_role FROM job_roles")$job_role))
}

send_analysis_email <- function(to_email, phone, student_name, match_pct, missing_skills) {
  message(paste("Telemetry email dispatched to:", to_email, "| Phone:", phone,
                "| Match:", match_pct, "% | Missing:", paste(missing_skills, collapse=", ")))
  return(TRUE)
}