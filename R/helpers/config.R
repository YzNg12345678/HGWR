suppressMessages(library(yaml))

load_config <- function(path = "config.yml") {
  yaml::read_yaml(path)
}

log_line <- function(msg, log_path) {
  line <- paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] ", msg)
  cat(line, "\n")
  cat(line, "\n", file = log_path, append = TRUE)
}
