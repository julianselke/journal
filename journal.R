library(R6)
library(stringr)
library(dplyr)
library(cli)
library(S7)
library(ggplot2)
library(lubridate)
library(tidyr)
library(stringr)

todo <- new_class("TODO",
                   properties = list(
                     do = new_property(class_character),
                     done = new_property(class_logical, default = FALSE),
                     priority = new_property(
                       class_numeric,
                       validator = function(value) {
                         if (!value %in% 0:3) sprintf("must be in range 0:3, but is %s", value)
                         }),
                     do_date = new_property(class_Date, default = Sys.Date()),
                     done_date = new_property(class_Date, default = Sys.Date())
                   )
)



Journal <- R6Class("Journal",
                   public = list(
                     initialize = function() {
                       if (file.exists("/home/juli/.local/share/journal/journal.rds")) {
                         private$journal <- readRDS("/home/juli/.local/share/journal/journal.rds")
                         cli::cli_alert_success(cli::col_grey("loaded cached journal.rds"))
                         self$summary()
                       }
                       if (file.exists("/home/juli/.local/share/journal/todo.rds")) {
                         private$todo_list <- readRDS("/home/juli/.local/share/journal/todo.rds")
                         cli::cli_alert_success(cli::col_grey("loaded cached todo.rds"))
                         self$todo_summary()
                       }
                     },
                     todo = function(x = NULL, prio = 0) {
                       if (is.null(x)) {
                         if (!length(private$todo_list$do)) {
                           cli::cli_alert_info("nothing to do")
                           return(invisible(NULL))
                         }
                         cat_0_prio <- function(x) cat(make_ansi_style("#9999a9")(x))
                         cat_1_prio <- function(x) cat(make_ansi_style("#ddddfd")(x))
                         cat_2_prio <- function(x) cat(make_ansi_style("orange")(x))
                         cat_3_prio <- function(x) cat(make_ansi_style("#ff0022")(x))
                         for (i in seq_along(private$todo_list$do)) {
                           item <- private$todo_list$do[[i]]
                           if (item@priority == 3) {
                             cat_3_prio(paste0(i, ". ", item@do, "\n"))
                           } else if (item@priority == 2) {
                             cat_2_prio(paste0(i, ". ", item@do, "\n"))
                           } else if (item@priority == 1) {
                             cat_1_prio(paste0(i, ". ", item@do, "\n"))
                           } else {
                             cat_0_prio(paste0(i, ". ", item@do, "\n"))
                           }
                         }
                       } else if (is.character(x)) {
                         private$todo_list$do <- append(private$todo_list$do, todo(x, priority = prio))
                         saveRDS(private$todo_list, "/home/juli/.local/share/journal/todo.rds")
                       } else if (is.integer(x) && x < 0) {
                         x <- abs(x)
                         private$todo_list$do[[x]]@done <- TRUE
                         private$todo_list$do[[x]]@done_date <- Sys.Date()
                         private$todo_list$done <- append(private$todo_list$done, private$todo_list$do[[x]])
                         cli::cli_alert_warning("removing entry: '{substr(private$todo_list$do[[x]]@do, 1, min(15, nchar(private$todo_list$do[[x]]@do)))} ...'")
                         private$todo_list$do[[x]] <- NULL
                         saveRDS(private$todo_list, "/home/juli/.local/share/journal/todo.rds")
                       } else {
                         stop("invald input")
                       }
                     },
                     add = function(entry, day_offset = 0) {
                       day <- as.character(Sys.Date() + day_offset)
                       if (day %in% names(private$journal)) entry <- c(private$journal[[day]], entry)
                       private$journal[[day]] <- if (is.list(entry)) entry else as.list(entry)
                       saveRDS(private$journal, "/home/juli/.local/share/journal/journal.rds")
                     },
                     print = function(last_n_days = 0 ) {
                       .f <- function(j) {
                         for (jn in names(j)) {
                           cli::cli_h1(stringr::str_split(jn, "-") %>% unlist() %>% rev() %>% paste(collapse = "."))
                           cli::cli_li(unlist(j[jn]))
                         }
                       }
                       if (last_n_days == 0) {
                         .f(private$journal)
                         return(invisible(NULL))
                       }
                       .f(tail(private$journal, last_n_days))
                     },
                     summary = function() {
                       days <- length(private$journal)
                       entries <- length(unlist(private$journal))
                       get_date <- \(index) {
                         date <- names(private$journal)[index] %>% stringr::str_split("-") %>% unlist() %>% rev()
                         paste(paste0("{.val {", date, "}}"), collapse = ".")
                       }
                       first <- get_date(1)
                       last <- get_date(days)
                       cli::cli_text(
                         paste0(
                           "Journal starting on ",
                           first,
                           " with {.val {entries}} entries across {.val {days}} days.",
                           "\nLast entry on ",
                           last
                         )
                       )
                     },
                     todo_summary = function() {
                       n_todos <- length(private$todo_list$do)
                       prio_counts <- as.data.frame(table(sapply(private$todo_list$do, \(x) prop(x, "priority"))))
                       cli::cli_text(
                         paste0(
                           "{.val {n_todos}} to-do items of ",
                           make_ansi_style("#9999a9")("no"), " ({.val {prio_counts$Freq[prio_counts$Var1 == 0]}}), ",
                           make_ansi_style("#ddddfd")("low"), " ({.val {prio_counts$Freq[prio_counts$Var1 == 1]}}), ",
                           make_ansi_style("orange")("mid"), " ({.val {prio_counts$Freq[prio_counts$Var1 == 2]}}), and ",
                           make_ansi_style("#ff0022")("high"), " ({.val {prio_counts$Freq[prio_counts$Var1 == 3]}}) ",
                           "importance, respectively."
                         )
                       )
                     },
                     find = function(query = "TODO", days = Inf) {
                       journal <- private$journal
                       n <- length(journal)
                       k <- min(n, max(0, days))
                       journal <- journal[(n-k):n]
                       match_indices <- lapply(journal, stringr::str_detect, query) %>% unlist()
                       match_entries <- unlist(journal)[match_indices]
                       names(match_entries) <- substr(names(match_entries), 1, 10)
                       if (length(match_entries) == 0) {
                         cli::cli_alert_danger("no match for {.emph {query}}")
                         return(invisible(1))
                       }
                       self$vw(dict = match_entries, highlight = query)
                     },
                     vw = function(dict = private$journal, highlight = NULL) {
                       for(i in 1:length(dict)) {
                         cat(
                           paste0(
                             cli::col_green(names(dict)[i]),
                             " - ",
                             ifelse(is.null(highlight),
                                    cli::col_grey(dict[i]),
                                    private$highlight_match(highlight, string = dict[i])
                             ),
                             "\n"
                           )
                         )
                       }
                     },
                     plot = function(pattern = NULL) {
                       data_list <- private$journal
                       # Count regex matches per date
                       counts <- sapply(data_list, function(entries) {
                         if (is.null(pattern)) {
                           length(entries)
                         } else {
                           sum(str_count(entries, pattern))
                         }
                       })

                       # Create data frame
                       df <- data.frame(
                         date = as.Date(names(data_list)),
                         count = counts
                       )

                       # Fill missing dates
                       all_dates <- seq(min(df$date), max(df$date), by = "day")
                       df_full <- data.frame(date = all_dates) %>%
                         left_join(df, by = "date")

                       # Align week to Monday and set wday factor (Monday at bottom, Sunday at top)
                       df_full <- df_full %>%
                         mutate(
                           week = floor_date(date, unit = "week", week_start = 1),
                           wday = wday(date, week_start = 1),   # Monday = 1
                           wday = factor(wday, levels = 1:7, labels = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"))
                         )


                       # Plot
                       ggplot(df_full, aes(x = week, y = wday, fill = count)) +
                         geom_tile(color = "white") +
                         scale_fill_gradient(
                           na.value = "gray90",
                           low = "thistle",
                           high = "steelblue"
                         ) +
                         labs(x = "Week", y = "", fill = "Matches") +
                         theme_minimal() +
                         theme(
                           legend.position = "none",
                           axis.text.y = element_text(size = 10),
                           axis.text.x = element_text(angle = 45, hjust = 1),
                           panel.grid = element_blank()
                         )
                     }
                   ),
                   private = list(
                     journal = list(),
                     todo_list = list(do = list(), done = list()),
                     highlight_match = function(kmer, string) {
                       highlighted_string <- stringr::str_split(string, kmer) %>%
                         unlist() %>%
                         sapply(cli::col_none) %>%
                         paste0(collapse = paste0("\033[48;5;214m", cli::col_black(kmer)))
                       return(highlighted_string)

                     })
)
