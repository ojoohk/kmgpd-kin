library(tidyverse)

# 1. selected 파일 읽기 --------------------------------------------

selected_dir <- "data/kmgpd-selected"

selected_files <- list.files(
  selected_dir,
  pattern = "[.]xlsx$",
  full.names = TRUE
) %>%
  sort()

if (length(selected_files) != 104) {
  stop("selected 파일이 104개가 아닙니다: ", length(selected_files))
}

data_list <- selected_files %>%
  set_names(basename(selected_files)) %>%
  map(
    ~ readxl::read_excel(
      .x,
      col_types = "text"
    )
  )

# 2. 사용할 원본 열 정의 -------------------------------------------

standard_vars <- c(
  "原本", "年度", "面名", "順番",
  "里順", "里名", "統", "統首", "戶",
  "主戶", "戶內位相",
  "職役", "姓", "名", "年齡", "干支",
  "出入", "處", "加入",
  "本", "本貫",
  "主居", "主職役", "主姓名",
  "父職役", "父名",
  "母職役", "母名", "所生",
  "祖職役", "祖名",
  "曾祖職役", "曾祖名",
  "外祖職役", "外祖名", "外本",
  "備考"
)

# 3. 37열·64열 구조 통일 ------------------------------------------

# 후보 열 가운데 존재하는 열을 선택하고,
# 여러 개가 있으면 앞쪽 열을 우선하여 결측값을 보완
combine_columns <- function(data, candidates) {
  
  existing <- intersect(candidates, names(data))
  
  if (length(existing) == 0) {
    return(rep(NA_character_, nrow(data)))
  }
  
  reduce(
    data[existing],
    coalesce
  )
}

standardize_structure <- function(data, source_file) {
  
  data <- data %>%
    mutate(
      # 37열 파일과 64열 파일의 지리 열 이름 통일
      `里順` = combine_columns(data, c("里順", "里")),
      `里名` = combine_columns(data, c("里名", "村名", "村")),
      
      # 1780년 법물야 파일의 알려진 헤더 표기 차이
      `父職役` = combine_columns(data, c("父職役", "婦職役")),
      `父名` = combine_columns(data, c("父名", "婦名"))
    )
  
  missing_vars <- setdiff(
    standard_vars,
    names(data)
  )
  
  if (length(missing_vars) > 0) {
    stop(
      source_file,
      "에 필요한 열이 없습니다: ",
      paste(missing_vars, collapse = ", ")
    )
  }
  
  data %>%
    select(all_of(standard_vars))
}

data_standardized <- imap(
  data_list,
  standardize_structure
)


structure_check <- tibble(
  source_file = names(data_standardized),
  n_rows = map_int(data_standardized, nrow),
  n_cols = map_int(data_standardized, ncol)
)

structure_check %>%
  count(n_cols)

sum(structure_check$n_rows)




# 4. 필요한 원자료 선택 및 영문명 부여 -----------------------------

needed_raw_vars <- c(
  "原本", "年度", "面名", "順番",
  "里順", "里名", "統", "戶",
  "主戶", "戶內位相",
  "職役", "姓", "名", "年齡", "干支",
  "出入", "處", "加入",
  "父名", "母名", "備考"
)

data_clean_list <- imap(
  data_standardized,
  function(data, source_file) {
    
    file_name <- source_file
    
    data %>%
      select(all_of(needed_raw_vars)) %>%
      rename(
        register_page = `原本`,
        register_year = `年度`,
        myeon_name_raw = `面名`,
        case = `順番`,
        ri_order = `里順`,
        village_name_raw = `里名`,
        tong = `統`,
        ho = `戶`,
        household_head_name = `主戶`,
        relation_to_head = `戶內位相`,
        occupation = `職役`,
        surname = `姓`,
        given_name = `名`,
        age = `年齡`,
        birth_ganzhi = `干支`,
        movement = `出入`,
        movement_destination = `處`,
        entry_status = `加入`,
        father_name_raw = `父名`,
        mother_name_raw = `母名`,
        note = `備考`
      ) %>%
      mutate(
        source_file = file_name,
        myeon_code = as.integer(str_sub(file_name, 6, 7)),
        register_year = as.integer(register_year),
        case = as.integer(case),
        full_name_raw = na_if(
          str_c(
            replace_na(surname, ""),
            replace_na(given_name, "")
          ),
          ""
        )
      ) %>%
      relocate(
        source_file,
        register_page,
        register_year,
        myeon_code,
        case
      )
  }
)

# 5. 전 파일 병합 --------------------------------------------------

kmgpd_merged <- bind_rows(data_clean_list)

nrow(kmgpd_merged)
# 208183 예상


kmgpd_merged <- kmgpd_merged %>%
  mutate(
    household_wave_id = str_c(
      register_year,
      myeon_code,
      ri_order,
      tong,
      ho,
      sep = "-"
    )
  ) %>%
  relocate(
    household_wave_id,
    .after = case
  )


# 6. KMGPD-TS 링크 결합 --------------------------------------------

link_file <- paste0(
  "data/KMGPD-TS/",
  "KMGPDTSlinksforTHREncodingUTF8.csv"
)

kmgpd_links <- read_csv(
  link_file,
  col_types = cols(.default = col_character())
) %>%
  transmute(
    register_year = as.integer(year),
    
    myeon_code = recode_values(
      as.integer(myeon_name_n),
      1L ~ 5L,
      2L ~ 8L,
      3L ~ 4L,
      4L ~ 6L,
      5L ~ 7L,
      6L ~ 3L,
      7L ~ 1L,
      8L ~ 2L,
      unmatched = "error"
    ),
    
    case = as.integer(case),
    person_id = id,
    father_id,
    mother_id,
    husband_id
  )

if (anyNA(kmgpd_links$myeon_code)) {
  stop("변환되지 않은 KMGPD 면 번호가 있습니다.")
}


duplicate_link_keys <- kmgpd_links %>%
  count(register_year, myeon_code, case) %>%
  filter(n > 1)

if (nrow(duplicate_link_keys) > 0) {
  stop("KMGPD-TS 링크에 중복 결합키가 있습니다.")
}



kmgpd_clean <- kmgpd_merged %>%
  left_join(
    kmgpd_links,
    by = c(
      "register_year",
      "myeon_code",
      "case"
    ),
    relationship = "many-to-one"
  ) %>%
  relocate(
    person_id,
    father_id,
    mother_id,
    husband_id,
    .after = source_file
  )

kmgpd_clean %>%
  summarise(
    total_rows = n(),
    linked_rows = sum(!is.na(person_id)),
    unlinked_rows = sum(is.na(person_id)),
    link_rate = mean(!is.na(person_id))
  )

write_csv(
  kmgpd_clean,
  "data/kmgpd-clean.csv",
  na = ""
)


