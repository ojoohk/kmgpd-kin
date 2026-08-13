# 단성현 호적대장 원자료 전처리
#
#   1. data/kmgpd-raw/17-18c에서 8개 면의 정규 호적 파일만 선택한다.
#   2. 각 엑셀 파일의 실제 헤더 행을 탐지한다.
#   3. 헤더 위의 URL/설명 행을 제거하고, 한 행짜리 헤더를 가진 표로 만든다.
#   4. 정리된 파일을 data/kmgpd-selected에 .xlsx로 저장한다.
#


# 1. Setup

library(tidyverse)
library(tibble)
library(readxl)
library(writexl)


# 2. filtering

myeon_codes <- c(
  "01wondang",
  "02hyunnae",
  "03ohdong",
  "04bukdong",
  "05dosan",
  "06saengbiryang",
  "07shindeung",
  "08bubmul",
  "08bubmulya"
)

scope_pattern <- paste0(
  "^[0-9]{4}-(",
  paste(myeon_codes, collapse = "|"),
  ")[.]xls[x]?$"
)

raw_dir <- "data/kmgpd-raw/17-18c"
selected_dir <- "data/kmgpd-selected"

files <- list.files(
  raw_dir,
  pattern = scope_pattern,
  full.names = TRUE,
  ignore.case = TRUE
) %>%
  sort()

file_scope <- tibble(
  source_path = files,
  source_file = basename(files)
) %>%
  mutate(
    year_from_file = as.integer(str_sub(source_file, 1, 4)),
    myeon_number = as.integer(str_sub(source_file, 6, 7))
  )


find_header_row <- function(path) {
  
  preview <- readxl::read_excel(
    path,
    col_names = FALSE,
    col_types = "text",
    n_max = 10,
    .name_repair = "minimal"
  )
  
  header_keys <- c(
    "原本", "年度", "順番", "戶", "年齡", "備考"
  )
  
  header_score <- apply(
    preview,
    1,
    function(row) sum(header_keys %in% row)
  )
  
  header_row <- which(
    header_score == length(header_keys)
  )
  
  if (length(header_row) == 0) {
    return(NA_integer_)
  }
  
  header_row[1]
}


file_scope <- file_scope %>%
  mutate(
    header_row = map_int(source_path, find_header_row)
  )

file_scope %>%
  filter(is.na(header_row)) %>%
  select(source_file)


repair_header_names <- function(header_names) {
  
  for (i in seq_along(header_names)) {
    
    if (
      i > 1 &&
      header_names[i] == "本" &&
      header_names[i - 1] == "本貫"
    ) {
      header_names[i] <- "본"
    }
  }
  
  header_names[header_names == "本관"] <- "본관"
  
  header_names
}


read_regular_file <- function(path, header_row) {
  
  raw <- read_excel(
    path,
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  )
  
  header <- unlist(
    raw[header_row, ],
    use.names = FALSE
  )
  
  year_col <- match("年度", header)
  
  start_col <- max(
    which(
      header == "原本" &
        seq_along(header) < year_col
    )
  )
  
  end_col <- max(
    which(header == "備考")
  )
  
  header_names <- header[start_col:end_col] %>%
    repair_header_names()
  
  data <- raw[
    (header_row + 1):nrow(raw),
    start_col:end_col,
    drop = FALSE
  ]
  
  names(data) <- header_names
  
  # 완전히 비어 있는 행 제거
  keep_row <- apply(
    data,
    1,
    function(row) {
      any(!is.na(row) & str_trim(row) != "")
    }
  )
  
  data[keep_row, , drop = FALSE]
}


standard_info <- file_scope %>%
  filter(source_file == "1786-02hyunnae.xls")

standard_data <- read_regular_file(
  standard_info$source_path,
  standard_info$header_row
)

standard_names <- names(standard_data)

length(standard_names)
# 64


read_exception_file <- function(
    path,
    year_from_file,
    standard_names
) {
  
  raw <- read_excel(
    path,
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  )
  
  year_text <- as.character(year_from_file)
  
  rows <- map(
    seq_len(nrow(raw)),
    function(i) {
      
      row <- unlist(
        raw[i, ],
        use.names = FALSE
      )
      
      search_range <- seq_len(
        min(6, length(row))
      )
      
      year_position <- which(
        row[search_range] == year_text
      )
      
      if (length(year_position) == 0) {
        return(NULL)
      }
      
      year_col <- year_position[1]
      
      source_value <- if (year_col > 1) {
        row[year_col - 1]
      } else {
        NA_character_
      }
      
      if (
        is.na(source_value) ||
        source_value == "" ||
        source_value == "原本" ||
        str_detect(source_value, "^https?://")
      ) {
        source_value <- NA_character_
      }
      
      # 原本을 제외한 나머지 63열
      last_col <- year_col + length(standard_names) - 2
      
      values <- row[
        year_col:min(last_col, length(row))
      ]
      
      required_length <- length(standard_names) - 1
      
      if (length(values) < required_length) {
        values <- c(
          values,
          rep(
            NA_character_,
            required_length - length(values)
          )
        )
      }
      
      c(source_value, values)
    }
  ) %>%
    compact()
  
  data <- as_tibble(
    do.call(rbind, rows),
    .name_repair = "minimal"
  )
  
  names(data) <- standard_names
  
  # 첫 관측치에서 누락된 原本을 다음 유효 값으로 보완
  data %>%
    fill(原本, .direction = "updown")
}



exception_files <- c(
  "1678-08bubmul.xls",
  "1786-01wondang.xls"
)

file_scope <- file_scope %>%
  mutate(
    data = pmap(
      list(
        source_path,
        source_file,
        header_row,
        year_from_file
      ),
      function(
    source_path,
    source_file,
    header_row,
    year_from_file
      ) {
        
        if (source_file %in% exception_files) {
          
          read_exception_file(
            source_path,
            year_from_file,
            standard_names
          )
          
        } else {
          
          read_regular_file(
            source_path,
            header_row
          )
        }
      }
    ),
    n_rows = map_int(data, nrow),
    n_cols = map_int(data, ncol)
  )


file_scope %>%
  count(n_cols)


# 파일 수
nrow(file_scope)
# 104

# 열 구조
file_scope %>%
  count(n_cols)
# 37열: 6개
# 64열: 98개

# 전체 행 수
sum(file_scope$n_rows)
# 208183


dir.create(
  selected_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

walk2(
  file_scope$data,
  file_scope$source_file,
  function(data, source_file) {
    
    output_file <- str_replace(
      source_file,
      regex("\\.xlsx?$", ignore_case = TRUE),
      ".xlsx"
    )
    
    write_xlsx(
      data,
      file.path(selected_dir, output_file)
    )
  }
)

selected_files <- list.files(
  selected_dir,
  pattern = "\\.xlsx$",
  full.names = TRUE
)

length(selected_files)
# 104
