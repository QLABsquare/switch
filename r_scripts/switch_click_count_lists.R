## This code counts the number of study version participants completed
## Written on February 24, 2026 by Heesu Yun

library(dplyr)

data_folder <- "/Volumes/data/projects/switch/gorilla_csv/raw_csv"

#excluding 115 due to undetectable eye movements
participant_ids <- c("017", "018", "019", "021", "024", "035", 
                     "027", "022", "029", "031", "026", "042", 
                     "025", "028", "030", "046", "044", "037", 
                     "040", "038", "047", "050", "051", "049", 
                     "052", "053", "041", "054", "048", "055", 
                     "062", "064", "066", "067", "072", "073", 
                     "074", "068", "070", "078", "077", "081",
                     "076", "083", "089", "083", "093", "092", 
                     "094", "100", "102", "106", "105", "107", 
                     "109", "111", "113", "104", "112", "075"
                     )

file_paths <- file.path(data_folder, paste0("switch_", participant_ids, ".csv"))

participant_lists <- lapply(file_paths, function(fp) {
  df <- read.csv(fp, stringsAsFactors = FALSE)
  
  if (!"Manipulation..Spreadsheet" %in% names(df)) {
    message("Column missing in: ", basename(fp))
    return(NULL)
  }
  df %>%
    select(Participant.Public.ID, Manipulation..Spreadsheet) %>%
    distinct() %>%
    slice(1)
}) %>%
  bind_rows()

list_num <- table(participant_lists$Manipulation..Spreadsheet)
print(list_num)

## count adults csvs
library(dplyr)

data_folder <- "/Volumes/data/projects/switch/gorilla_csv/raw_csv"

participant_ids <- c("200", "201", "206", "207", "209", "213", "214",
                     "222", "225", "232", "226", "223", "227", "228",
                     "230", "236", "231", "234", "237", "238", "239",
                     "241", "245", "235", "242", "243", "250", "227",
                     "211", "244", "246", "247", "252")

file_paths <- file.path(data_folder, paste0("switch_a_", participant_ids, ".csv"))

participant_lists <- lapply(file_paths, function(fp) {
  df <- read.csv(fp, stringsAsFactors = FALSE)
  
  if (!"Manipulation..Spreadsheet" %in% names(df)) {
    message("Column missing in: ", basename(fp))
    return(NULL)
  }
  df %>%
    select(Participant.Public.ID, Manipulation..Spreadsheet) %>%
    distinct() %>%
    slice(1)
}) %>%
  bind_rows()

list_num <- table(participant_lists$Manipulation..Spreadsheet)
print(list_num)
