library(tidyverse)
source("scripts/sex-rules.R")
source("scripts/natal-rules.R")



data <- read_csv(
  "data/kmgpd-clean.csv",
  col_types = cols(.default = col_character()),
  locale = locale(encoding = "UTF-8")
)


data <- data %>%
  mutate(
    across(
      c(person_id, father_id, mother_id, husband_id),
      ~ na_if(str_squish(.x), "")
    ),
    register_year = as.integer(register_year),
    age_raw = na_if(str_squish(age), ""),
    age = as.integer(
      if_else(
        str_detect(age_raw, "^[0-9]+$"),
        age_raw,
        NA_character_
      )
    )
  )

# 3. 성별 정리 ---------------------------------------------------

sex_rules_selftest()

data <- data %>%
  mutate(
    # 1단계: 정규화 (NFKC · 공백제거 · 이체자 통합)
    rel_norm   = norm_rel(relation_to_head),
    rel_class  = relation_class(rel_norm),
    
    # 2~4단계: 각 열에서 독립적으로 추정
    sex_rel    = sex_from_relation(rel_norm),
    sex_occ    = sex_from_occupation(occupation),
    sex_name   = sex_from_name(full_name_raw),
    
    # 통합: relation → occupation → 이름 존칭 순으로 우선
    sex = coalesce(sex_rel, sex_occ, sex_name),
    sex_source = case_when(
      !is.na(sex_rel)  ~ relation_rule(rel_norm),
      !is.na(sex_occ)  ~ "occupation",
      !is.na(sex_name) ~ "name_honorific",
      TRUE             ~ "unresolved"
    ),
    sex_conf = sex_confidence(sex, rel_norm, sex_source),
    
    # 단계 간 판정이 엇갈린 행 (원본 확인 대상)
    sex_conflict = coalesce(
      (!is.na(sex_rel) & !is.na(sex_occ)  & sex_rel != sex_occ) |
        (!is.na(sex_rel) & !is.na(sex_name) & sex_rel != sex_name),
      FALSE
    )
  )

# 4. natal location 정리 -----------------------------------------------


natal_rules_selftest()

# 4-1. person 단위 요약 3종
birth  <- person_birth_year(data)
first  <- person_first_obs(data)
parent <- parent_myeon_at_birth(data, birth)

# 부모 링크 보유 여부 (어느 식년에서든 father_id/mother_id 가 있으면 TRUE)
haspar <- data %>%
  filter(!is.na(person_id)) %>%
  group_by(person_id) %>%
  summarise(has_parent = any(!is.na(father_id) | !is.na(mother_id)),
            .groups = "drop")

# 개인별 sex (행마다 흔들릴 수 있으므로 최빈값)
psex <- data %>%
  filter(!is.na(person_id), !is.na(sex)) %>%
  count(person_id, sex) %>%
  arrange(person_id, desc(n)) %>%
  distinct(person_id, .keep_all = TRUE) %>%
  select(person_id, sex_person = sex)

# 4-2. 조합
natal <- first %>%
  select(-has_parent) %>%
  left_join(haspar, by = "person_id") %>%
  left_join(birth,  by = "person_id") %>%
  left_join(parent, by = "person_id") %>%
  left_join(psex,   by = "person_id") %>%
  mutate(
    has_parent   = coalesce(has_parent, FALSE),
    natal_status = natal_status(has_parent, first_age, first_rel,
                                first_movement, sex_person),
    natal_myeon  = natal_myeon_of(natal_status, natal_myeon_parent, first_myeon),
    natal_conf   = natal_conf(natal_status, parent_conf)
  )

# 4-3. 행 단위 데이터에 부착
data <- data %>%
  left_join(
    natal %>% select(person_id, birth_year, birth_year_src,
                     natal_status, natal_myeon, natal_conf,
                     parent_side, parent_gap),
    by = "person_id"
  )



# 5. family  정리 ---------------------------------



# 5. first-dispersal event  정리 ---------------------------------








# 4. 가구원 명단 만들기 ------------------------------------------

household_members <- data %>%
  filter(
    !is.na(person_id),
    !is.na(household_wave_id)
  ) %>%
  distinct(
    register_year,
    household_wave_id,
    member_id = person_id
  )


# 5. 부모의 동일 가구 내 존재 여부 -------------------------------

father_lookup <- household_members %>%
  transmute(
    register_year,
    household_wave_id,
    father_id = member_id,
    father_match = 1L
  )

mother_lookup <- household_members %>%
  transmute(
    register_year,
    household_wave_id,
    mother_id = member_id,
    mother_match = 1L
  )

data <- data %>%
  left_join(
    father_lookup,
    by = c("register_year", "household_wave_id", "father_id"),
    na_matches = "never"
  ) %>%
  left_join(
    mother_lookup,
    by = c("register_year", "household_wave_id", "mother_id"),
    na_matches = "never"
  ) %>%
  mutate(
    father_present = case_when(
      is.na(father_id) ~ NA_integer_,
      father_match == 1L ~ 1L,
      TRUE ~ 0L
    ),
    mother_present = case_when(
      is.na(mother_id) ~ NA_integer_,
      mother_match == 1L ~ 1L,
      TRUE ~ 0L
    )
  ) %>%
  select(-father_match, -mother_match)


# 6. 가구규모 ----------------------------------------------------

household_sizes <- data %>%
  filter(!is.na(household_wave_id)) %>%
  count(
    register_year,
    household_wave_id,
    name = "household_size"
  )

analysis_data <- data %>%
  left_join(
    household_sizes,
    by = c("register_year", "household_wave_id")
  )


# 7. 친부모 ID 정리 ---------------------------------------------

analysis_data <- analysis_data %>%
  mutate(
    natal_relation = replace_na(
      str_detect(
        relation_norm,
        "(子|女|兄|弟|妹|孫子|孫女|侄|姪)$"
      ) |
        relation_norm %in% c(
          "자", "녀", "형", "제", "매",
          "손자", "손녀", "질자", "질녀"
        ),
      FALSE
    ),
    
    father_id_candidate = case_when(
      is.na(father_id) ~ NA_character_,
      
      # 남성의 father_id는 친부 후보로 사용
      sex == "male" & !sex_conflict ~ father_id,
      
      # 혼인 전 관측
      marital_status == "unmarried" ~ father_id,
      
      # 자녀·형제 관계로 기록된 관측
      natal_relation ~ father_id,
      
      TRUE ~ NA_character_
    )
  )


unique_id_or_na <- function(x) {
  candidates <- unique(na.omit(x))
  
  if (length(candidates) == 1) {
    candidates
  } else {
    NA_character_
  }
}

natal_parent_ids <- analysis_data %>%
  filter(!is.na(person_id)) %>%
  group_by(person_id) %>%
  summarise(
    natal_father_id =
      unique_id_or_na(father_id_candidate),
    
    natal_father_candidates =
      n_distinct(
        father_id_candidate,
        na.rm = TRUE
      ),
    
    natal_mother_id =
      unique_id_or_na(mother_id),
    
    natal_mother_candidates =
      n_distinct(
        mother_id,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  mutate(
    natal_father_conflict =
      natal_father_candidates > 1,
    
    natal_mother_conflict =
      natal_mother_candidates > 1
  )

analysis_data <- analysis_data %>%
  left_join(
    natal_parent_ids,
    by = "person_id",
    na_matches = "never",
    relationship = "many-to-one"
  )


# 8. 친부모의 동일 가구 존재 여부 -------------------------------

natal_father_lookup <- household_members %>%
  transmute(
    register_year,
    household_wave_id,
    natal_father_id = member_id,
    natal_father_present = 1L
  )

natal_mother_lookup <- household_members %>%
  transmute(
    register_year,
    household_wave_id,
    natal_mother_id = member_id,
    natal_mother_present = 1L
  )

analysis_data <- analysis_data %>%
  left_join(
    natal_father_lookup,
    by = c(
      "register_year",
      "household_wave_id",
      "natal_father_id"
    ),
    na_matches = "never",
    relationship = "many-to-one"
  ) %>%
  left_join(
    natal_mother_lookup,
    by = c(
      "register_year",
      "household_wave_id",
      "natal_mother_id"
    ),
    na_matches = "never",
    relationship = "many-to-one"
  ) %>%
  mutate(
    natal_father_present = case_when(
      is.na(natal_father_id) ~ NA_integer_,
      natal_father_present == 1L ~ 1L,
      TRUE ~ 0L
    ),
    
    natal_mother_present = case_when(
      is.na(natal_mother_id) ~ NA_integer_,
      natal_mother_present == 1L ~ 1L,
      TRUE ~ 0L
    ),
    
    natal_parent_coresident = case_when(
      natal_father_present == 1L |
        natal_mother_present == 1L ~ 1L,
      
      is.na(natal_father_id) &
        is.na(natal_mother_id) ~ NA_integer_,
      
      TRUE ~ 0L
    ),
    
    natal_household_status = case_when(
      natal_father_present == 1L &
        natal_mother_present == 1L ~
        "confirmed_both_parents",
      
      natal_father_present == 1L ~
        "confirmed_father",
      
      natal_mother_present == 1L ~
        "confirmed_mother",
      
      natal_parent_coresident == 0L ~
        "not_confirmed",
      
      TRUE ~ "unknown_parent_ids"
    )
  )



# 8. 결과 확인 ---------------------------------------------------

analysis_data %>%
  summarise(
    unique_persons =
      n_distinct(person_id, na.rm = TRUE),
    
    father_identified_persons =
      n_distinct(
        person_id[!is.na(natal_father_id)],
        na.rm = TRUE
      ),
    
    father_conflict_persons =
      n_distinct(
        person_id[natal_father_conflict %in% TRUE],
        na.rm = TRUE
      ),
    
    mother_identified_persons =
      n_distinct(
        person_id[!is.na(natal_mother_id)],
        na.rm = TRUE
      ),
    
    mother_conflict_persons =
      n_distinct(
        person_id[natal_mother_conflict %in% TRUE],
        na.rm = TRUE
      ),
    
    confirmed_natal_observations =
      sum(natal_parent_coresident == 1L, na.rm = TRUE),
    
    not_confirmed_observations =
      sum(natal_parent_coresident == 0L, na.rm = TRUE),
    
    unknown_parent_observations =
      sum(is.na(natal_parent_coresident))
  )

analysis_data %>%
  count(
    natal_household_status,
    sort = TRUE
  )


duplicate_person_year <- analysis_data %>%
  filter(!is.na(person_id)) %>%
  count(
    person_id,
    register_year,
    name = "n"
  ) %>%
  filter(n > 1)

duplicate_person_year %>%
  summarise(
    duplicate_person_years = n(),
    affected_persons =
      n_distinct(person_id),
    duplicate_rows =
      sum(n),
    extra_rows =
      sum(n - 1)
  )

duplicate_person_year_detail <- analysis_data %>%
  semi_join(
    duplicate_person_year,
    by = c(
      "person_id",
      "register_year"
    )
  ) %>%
  group_by(
    person_id,
    register_year
  ) %>%
  summarise(
    observations = n(),
    
    households =
      n_distinct(
        household_wave_id,
        na.rm = TRUE
      ),
    
    household_list =
      str_c(
        unique(
          na.omit(household_wave_id)
        ),
        collapse = " | "
      ),
    
    relation_list =
      str_c(
        unique(
          na.omit(relation_norm)
        ),
        collapse = " | "
      ),
    
    .groups = "drop"
  ) %>%
  arrange(
    desc(households),
    desc(observations)
  )

duplicate_person_year_detail %>%
  count(
    households,
    sort = TRUE
  )

duplicate_person_year_detail %>%
  filter(households > 1) %>%
  print(n = 30)


# 9. 중복 개인 ID 표시 ------------------------------------------

duplicate_person_ids <- duplicate_person_year %>%
  distinct(person_id)

analysis_data <- analysis_data %>%
  mutate(
    person_link_ambiguous =
      !is.na(person_id) &
      person_id %in% duplicate_person_ids$person_id
  )


analysis_data %>%
  summarise(
    ambiguous_persons =
      n_distinct(
        person_id[person_link_ambiguous],
        na.rm = TRUE
      ),
    
    ambiguous_observations =
      sum(person_link_ambiguous),
    
    ambiguous_natal_observations =
      sum(
        person_link_ambiguous &
          natal_parent_coresident == 1L,
        na.rm = TRUE
      )
  )

analysis_data %>%
  filter(person_link_ambiguous) %>%
  count(
    relation_to_head,
    sort = TRUE
  ) %>%
  as_tibble() %>%
  print(n = 30)


analysis_base <- analysis_data %>%
  filter(
    !person_link_ambiguous
  )

remaining_duplicates <- analysis_base %>%
  filter(!is.na(person_id)) %>%
  count(
    person_id,
    register_year
  ) %>%
  filter(n > 1)

if (nrow(remaining_duplicates) > 0) {
  stop("중복 개인-연도가 남아 있습니다.")
}


analysis_base %>%
  summarise(
    observations = n(),
    
    unique_persons =
      n_distinct(person_id, na.rm = TRUE),
    
    confirmed_natal_observations =
      sum(
        natal_parent_coresident == 1L,
        na.rm = TRUE
      )
  )

nrow(remaining_duplicates)


# 10. 호적 파동 만들기 ------------------------------------------

panel_base <- analysis_base %>%
  filter(!is.na(person_id)) %>%
  mutate(
    wave_year = as.integer(
      str_extract(
        source_file,
        "^[0-9]{4}"
      )
    )
  )

wave_lookup <- panel_base %>%
  distinct(wave_year) %>%
  filter(!is.na(wave_year)) %>%
  arrange(wave_year) %>%
  mutate(
    wave_index = row_number()
  )

panel_base <- panel_base %>%
  left_join(
    wave_lookup,
    by = "wave_year",
    relationship = "many-to-one"
  )

wave_lookup


duplicate_person_wave <- panel_base %>%
  count(
    person_id,
    wave_year
  ) %>%
  filter(n > 1)

if (nrow(duplicate_person_wave) > 0) {
  stop("파일연도 기준 중복 개인-파동이 있습니다.")
}


# 11. 개인의 다음 관측 연결 -------------------------------------

person_panel <- panel_base %>%
  arrange(
    person_id,
    wave_index
  ) %>%
  group_by(person_id) %>%
  mutate(
    next_observation_year =
      lead(wave_year),
    
    next_observation_wave_index =
      lead(wave_index),
    
    next_household_wave_id =
      lead(household_wave_id),
    
    interval_years =
      next_observation_year - wave_year,
    
    # 바로 다음 호적 파동에도 개인이 관측되는지
    next_wave_observed =
      next_observation_wave_index ==
      wave_index + 1L
  ) %>%
  ungroup() %>%
  mutate(
    next_wave_observed =
      replace_na(
        next_wave_observed,
        FALSE
      )
  )

# 12. 파동별 개인 위치 -------------------------------------------

person_locations <- panel_base %>%
  distinct(
    wave_year,
    person_id,
    household_wave_id
  )

father_location_next <- person_locations %>%
  transmute(
    next_observation_year = wave_year,
    natal_father_id = person_id,
    next_father_household = household_wave_id
  )

mother_location_next <- person_locations %>%
  transmute(
    next_observation_year = wave_year,
    natal_mother_id = person_id,
    next_mother_household = household_wave_id
  )

person_panel <- person_panel %>%
  left_join(
    father_location_next,
    by = c(
      "next_observation_year",
      "natal_father_id"
    ),
    na_matches = "never",
    relationship = "many-to-one"
  ) %>%
  left_join(
    mother_location_next,
    by = c(
      "next_observation_year",
      "natal_mother_id"
    ),
    na_matches = "never",
    relationship = "many-to-one"
  )

# 13. 부모의 다음 시점 관측 여부 --------------------------------

person_panel <- person_panel %>%
  mutate(
    father_known =
      !is.na(natal_father_id),
    
    mother_known =
      !is.na(natal_mother_id),
    
    father_observed_next =
      father_known &
      !is.na(next_father_household),
    
    mother_observed_next =
      mother_known &
      !is.na(next_mother_household),
    
    # 다음 시점에도 친부 또는 친모와 같은 가구인지
    with_parent_next =
      coalesce(
        next_household_wave_id ==
          next_father_household,
        FALSE
      ) |
      coalesce(
        next_household_wave_id ==
          next_mother_household,
        FALSE
      ),
    
    # 알고 있는 모든 부모가 다음 시점에도 관측되는지
    all_known_parents_observed_next =
      (father_known | mother_known) &
      
      (!father_known |
         father_observed_next) &
      
      (!mother_known |
         mother_observed_next)
  )

# 14. 출생가구 이탈 후보 판정 ----------------------------------

person_panel <- person_panel %>%
  mutate(
    exit_candidate = case_when(
      # 현재 출생가구에 있지 않으면 위험집단이 아님
      is.na(natal_parent_coresident) |
        natal_parent_coresident != 1L ~
        NA_integer_,
      
      # 개인이 다음 파동에 관측되지 않음
      !next_wave_observed ~
        NA_integer_,
      
      # 호적 사이가 3년보다 긴 경우
      interval_years != 3L ~
        NA_integer_,
      
      # 다음 시점에도 부모와 동거
      with_parent_next ~
        0L,
      
      # 부모의 다음 위치가 충분히 확인되지 않음
      !all_known_parents_observed_next ~
        NA_integer_,
      
      # 개인과 부모가 모두 관측되지만 서로 다른 가구
      TRUE ~ 1L
    ),
    
    censor_reason = case_when(
      is.na(natal_parent_coresident) |
        natal_parent_coresident != 1L ~
        "not_at_risk",
      
      is.na(next_observation_year) ~
        "no_next_observation",
      
      !next_wave_observed ~
        "person_missing_next_wave",
      
      interval_years != 3L ~
        "long_register_gap",
      
      with_parent_next ~
        "observed_stay",
      
      !all_known_parents_observed_next ~
        "parent_not_fully_observed_next",
      
      TRUE ~ "observed_exit"
    )
  )

# 15. 최초 이탈 이후 관측 제외 ----------------------------------

person_panel <- person_panel %>%
  arrange(
    person_id,
    wave_index
  ) %>%
  group_by(person_id) %>%
  mutate(
    exited_before = lag(
      cummax(
        replace_na(
          exit_candidate,
          0L
        )
      ),
      default = 0L
    ),
    
    exit = case_when(
      exited_before == 1L ~ NA_integer_,
      TRUE ~ exit_candidate
    )
  ) %>%
  ungroup() %>%
  mutate(
    censor_reason = if_else(
      exited_before == 1L,
      "after_first_exit",
      censor_reason
    )
  )


person_panel %>%
  count(
    censor_reason,
    sort = TRUE
  )

person_panel %>%
  summarise(
    risk_intervals =
      sum(!is.na(exit)),
    
    stayed =
      sum(exit == 0L, na.rm = TRUE),
    
    exited =
      sum(exit == 1L, na.rm = TRUE),
    
    persons_at_risk =
      n_distinct(
        person_id[!is.na(exit)],
        na.rm = TRUE
      ),
    
    persons_exited =
      n_distinct(
        person_id[exit == 1L],
        na.rm = TRUE
      ),
    
    exit_rate =
      mean(exit, na.rm = TRUE)
  )

exit_panel <- person_panel %>%
  filter(!is.na(exit))



exit_panel %>%
  group_by(exit) %>%
  summarise(
    observations = n(),
    persons = n_distinct(person_id),
    mean_age = mean(age, na.rm = TRUE),
    median_age = median(age, na.rm = TRUE),
    min_age = min(age, na.rm = TRUE),
    max_age = max(age, na.rm = TRUE),
    .groups = "drop"
  )

exit_panel %>%
  mutate(
    sex_analysis = case_when(
      sex_conflict ~ "conflict",
      is.na(sex) ~ "unknown",
      TRUE ~ sex
    )
  ) %>%
  count(
    sex_analysis,
    exit
  ) %>%
  group_by(sex_analysis) %>%
  mutate(
    exit_rate = n[exit == 1L] / sum(n)
  ) %>%
  ungroup()

exit_panel %>%
  count(
    wave_year,
    exit
  ) %>%
  group_by(wave_year) %>%
  mutate(
    exit_rate = n[exit == 1L] / sum(n)
  ) %>%
  ungroup()

exit_panel %>%
  filter(!is.na(age)) %>%
  mutate(
    age_group = cut(
      age,
      breaks = c(
        0, 14, 19, 24, 29,
        34, 39, 49, Inf
      ),
      labels = c(
        "0-14", "15-19", "20-24",
        "25-29", "30-34", "35-39",
        "40-49", "50+"
      )
    )
  ) %>%
  group_by(age_group) %>%
  summarise(
    intervals = n(),
    exits = sum(exit),
    exit_rate = mean(exit),
    .groups = "drop"
  )


# 17. 성인 위험구간 만들기 --------------------------------------

adult_panel <- person_panel %>%
  filter(
    !is.na(age),
    between(age, 15L, 60L),
    !sex_conflict
  ) %>%
  arrange(
    person_id,
    wave_index
  ) %>%
  group_by(person_id) %>%
  mutate(
    exited_before_adult = lag(
      cummax(
        replace_na(
          exit_candidate,
          0L
        )
      ),
      default = 0L
    ),
    
    exit_adult = case_when(
      exited_before_adult == 1L ~ NA_integer_,
      TRUE ~ exit_candidate
    )
  ) %>%
  ungroup()


adult_exit_panel <- adult_panel %>%
  filter(!is.na(exit_adult))


adult_exit_panel %>%
  summarise(
    intervals = n(),
    
    persons =
      n_distinct(person_id),
    
    exits =
      sum(exit_adult),
    
    exit_rate =
      mean(exit_adult),
    
    mean_age =
      mean(age),
    
    min_age =
      min(age),
    
    max_age =
      max(age)
  )

adult_exit_panel %>%
  mutate(
    sex_analysis = replace_na(
      sex,
      "unknown"
    )
  ) %>%
  count(
    sex_analysis,
    exit_adult
  ) %>%
  group_by(sex_analysis) %>%
  summarise(
    intervals = sum(n),
    exits = sum(n[exit_adult == 1L]),
    exit_rate = exits / intervals,
    .groups = "drop"
  )


adult_exit_panel %>%
  mutate(
    age_group = cut(
      age,
      breaks = c(
        14, 19, 24, 29,
        34, 39, 49, 60
      ),
      labels = c(
        "15-19", "20-24", "25-29",
        "30-34", "35-39",
        "40-49", "50-60"
      ),
      include.lowest = TRUE
    )
  ) %>%
  group_by(age_group) %>%
  summarise(
    intervals = n(),
    exits = sum(exit_adult),
    exit_rate = mean(exit_adult),
    .groups = "drop"
  )

model_data <- adult_exit_panel %>%
  filter(!is.na(sex)) %>%
  mutate(
    exit = exit_adult,
    
    sex = factor(
      sex,
      levels = c("male", "female")
    ),
    
    wave_year = factor(wave_year),
    
    parent_state = factor(
      natal_household_status,
      levels = c(
        "confirmed_both_parents",
        "confirmed_father",
        "confirmed_mother"
      )
    ),
    
    age_centered = age - 25
  )





library(sandwich)
library(lmtest)
library(broom)

# 18. 모형용 자료 ------------------------------------------------

model_data <- adult_exit_panel %>%
  filter(
    !is.na(sex),
    !sex_conflict,
    !is.na(household_size),
    natal_household_status %in% c(
      "confirmed_both_parents",
      "confirmed_father",
      "confirmed_mother"
    )
  ) %>%
  mutate(
    exit = exit_adult,
    
    sex = factor(
      sex,
      levels = c("male", "female")
    ),
    
    parent_state = factor(
      natal_household_status,
      levels = c(
        "confirmed_both_parents",
        "confirmed_father",
        "confirmed_mother"
      )
    ),
    
    married_observed = factor(
      married_observed,
      levels = c(FALSE, TRUE)
    ),
    
    wave_year = factor(wave_year),
    
    age_centered = age - 25,
    
    household_size_centered =
      household_size -
      mean(household_size)
  )


model_data %>%
  summarise(
    intervals = n(),
    persons = n_distinct(person_id),
    exits = sum(exit),
    exit_rate = mean(exit)
  )

# 19. 모형 실행 --------------------------------------------------

# 연령의 비선형 효과
model_1 <- glm(
  exit ~
    age_centered +
    I(age_centered^2) +
    wave_year,
  data = model_data,
  family = binomial()
)

# 성별 추가
model_2 <- glm(
  exit ~
    age_centered +
    I(age_centered^2) +
    sex +
    wave_year,
  data = model_data,
  family = binomial()
)

# 부모상태, 가구규모, 혼인상태 추가
model_3 <- glm(
  exit ~
    age_centered +
    I(age_centered^2) +
    sex +
    parent_state +
    household_size_centered +
    married_observed +
    wave_year,
  data = model_data,
  family = binomial()
)

stopifnot(
  model_1$converged,
  model_2$converged,
  model_3$converged
)


tidy_cluster <- function(model, cluster, model_name) {
  
  robust_vcov <- sandwich::vcovCL(
    model,
    cluster = cluster,
    type = "HC1"
  )
  
  robust_test <- lmtest::coeftest(
    model,
    vcov. = robust_vcov
  )
  
  broom::tidy(
    robust_test,
    conf.int = TRUE
  ) %>%
    mutate(
      model = model_name,
      odds_ratio = exp(estimate),
      or_conf_low = exp(conf.low),
      or_conf_high = exp(conf.high)
    )
}

model_results <- bind_rows(
  tidy_cluster(
    model_1,
    model_data$person_id,
    "Model 1: age"
  ),
  
  tidy_cluster(
    model_2,
    model_data$person_id,
    "Model 2: + sex"
  ),
  
  tidy_cluster(
    model_3,
    model_data$person_id,
    "Model 3: + household state"
  )
)

model_results %>%
  filter(
    term != "(Intercept)",
    !str_starts(term, "wave_year")
  ) %>%
  select(
    model,
    term,
    odds_ratio,
    or_conf_low,
    or_conf_high,
    p.value
  ) %>%
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 3)
    )
  )

model_fit <- tibble(
  model = c(
    "Model 1",
    "Model 2",
    "Model 3"
  ),
  
  observations = c(
    nobs(model_1),
    nobs(model_2),
    nobs(model_3)
  ),
  
  events = c(
    sum(model.response(model.frame(model_1))),
    sum(model.response(model.frame(model_2))),
    sum(model.response(model.frame(model_3)))
  ),
  
  AIC = c(
    AIC(model_1),
    AIC(model_2),
    AIC(model_3)
  )
)

model_fit

# 20. 기술통계 그래프 -------------------------------------------

age_plot_data <- adult_exit_panel %>%
  mutate(
    age_group = cut(
      age,
      breaks = c(
        14, 19, 24, 29,
        34, 39, 49, 60
      ),
      labels = c(
        "15–19", "20–24", "25–29",
        "30–34", "35–39",
        "40–49", "50–60"
      ),
      include.lowest = TRUE
    )
  ) %>%
  group_by(age_group) %>%
  summarise(
    intervals = n(),
    exits = sum(exit_adult),
    exit_rate = mean(exit_adult),
    .groups = "drop"
  ) %>%
  mutate(
    lower = map2_dbl(
      exits,
      intervals,
      ~ binom.test(.x, .y)$conf.int[1]
    ),
    
    upper = map2_dbl(
      exits,
      intervals,
      ~ binom.test(.x, .y)$conf.int[2]
    )
  )

percent_label <- function(x) {
  paste0(
    format(
      round(x * 100, 1),
      nsmall = 1
    ),
    "%"
  )
}

p_age_raw <- ggplot(
  age_plot_data,
  aes(
    x = age_group,
    y = exit_rate,
    group = 1
  )
) +
  geom_line(
    linewidth = 0.8,
    color = "#275D8C"
  ) +
  geom_point(
    size = 2.8,
    color = "#275D8C"
  ) +
  geom_errorbar(
    aes(
      ymin = lower,
      ymax = upper
    ),
    width = 0.15,
    color = "#275D8C"
  ) +
  scale_y_continuous(
    labels = percent_label
  ) +
  labs(
    title = "연령집단별 출생가구 이탈률",
    subtitle = "연속 3년 관측구간, 95% 이항 신뢰구간",
    x = "연령집단",
    y = "3년 이탈률"
  ) +
  theme_minimal(base_size = 12)

p_age_raw

# 21. 모형 예측확률 그래프 --------------------------------------

prediction_data <- expand_grid(
  age = 15:60,
  sex = c("male", "female")
) %>%
  mutate(
    age_centered = age - 25,
    
    sex = factor(
      sex,
      levels = levels(model_data$sex)
    ),
    
    parent_state = factor(
      "confirmed_both_parents",
      levels = levels(model_data$parent_state)
    ),
    
    household_size_centered = 0,
    
    married_observed = factor(
      FALSE,
      levels = levels(model_data$married_observed)
    ),
    
    wave_year = factor(
      levels(model_data$wave_year)[1],
      levels = levels(model_data$wave_year)
    )
  )



robust_vcov_3 <- sandwich::vcovCL(
  model_3,
  cluster = model_data$person_id,
  type = "HC1"
)

prediction_matrix <- model.matrix(
  delete.response(
    terms(model_3)
  ),
  prediction_data
)

prediction_matrix <- prediction_matrix[
  ,
  names(coef(model_3)),
  drop = FALSE
]

prediction_data <- prediction_data %>%
  mutate(
    linear_prediction = as.vector(
      prediction_matrix %*%
        coef(model_3)
    ),
    
    prediction_se = sqrt(
      rowSums(
        (prediction_matrix %*%
           robust_vcov_3) *
          prediction_matrix
      )
    ),
    
    predicted_probability =
      plogis(linear_prediction),
    
    lower =
      plogis(
        linear_prediction -
          1.96 * prediction_se
      ),
    
    upper =
      plogis(
        linear_prediction +
          1.96 * prediction_se
      ),
    
    sex_label = recode(
      as.character(sex),
      male = "남성",
      female = "여성"
    )
  )

p_age_sex <- ggplot(
  prediction_data,
  aes(
    x = age,
    y = predicted_probability,
    color = sex_label,
    fill = sex_label
  )
) +
  geom_ribbon(
    aes(
      ymin = lower,
      ymax = upper
    ),
    alpha = 0.15,
    color = NA
  ) +
  geom_line(
    linewidth = 1
  ) +
  scale_y_continuous(
    labels = percent_label
  ) +
  scale_color_manual(
    values = c(
      "남성" = "#275D8C",
      "여성" = "#B54A62"
    )
  ) +
  scale_fill_manual(
    values = c(
      "남성" = "#275D8C",
      "여성" = "#B54A62"
    )
  ) +
  labs(
    title = "연령과 성별에 따른 출생가구 이탈 예측확률",
    subtitle = "부모 모두 동거, 평균 가구규모 및 기준 파동으로 고정",
    x = "연령",
    y = "조정된 3년 이탈확률",
    color = "성별",
    fill = "성별"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top"
  )

p_age_sex


dir.create(
  "outputs",
  showWarnings = FALSE
)

write_csv(
  model_results,
  "outputs/pilot-model-results.csv"
)

ggsave(
  "outputs/age-group-exit-rate.png",
  p_age_raw,
  width = 7,
  height = 5,
  dpi = 300
)

ggsave(
  "outputs/predicted-exit-by-age-sex.png",
  p_age_sex,
  width = 7,
  height = 5,
  dpi = 300
)


# 22. 동거 성인 형제자매 판별 ----------------------------------

focal_parent_keys <- panel_base %>%
  select(
    wave_year,
    household_wave_id,
    person_id,
    natal_father_id,
    natal_mother_id
  )

adult_member_candidates <- panel_base %>%
  filter(
    !is.na(age),
    between(age, 15L, 100L)
  ) %>%
  select(
    wave_year,
    household_wave_id,
    sibling_id = person_id,
    sibling_father_id = natal_father_id,
    sibling_mother_id = natal_mother_id,
    sibling_age = age
  )

sibling_pairs <- focal_parent_keys %>%
  inner_join(
    adult_member_candidates,
    by = c(
      "wave_year",
      "household_wave_id"
    ),
    relationship = "many-to-many"
  ) %>%
  filter(
    person_id != sibling_id
  ) %>%
  mutate(
    shared_father =
      !is.na(natal_father_id) &
      !is.na(sibling_father_id) &
      natal_father_id ==
      sibling_father_id,
    
    shared_mother =
      !is.na(natal_mother_id) &
      !is.na(sibling_mother_id) &
      natal_mother_id ==
      sibling_mother_id
  ) %>%
  filter(
    shared_father |
      shared_mother
  ) %>%
  distinct(
    person_id,
    wave_year,
    household_wave_id,
    sibling_id,
    .keep_all = TRUE
  )

# 23. 성인 형제자매 수 ------------------------------------------

adult_sibling_counts <- sibling_pairs %>%
  group_by(
    person_id,
    wave_year
  ) %>%
  summarise(
    adult_siblings =
      n_distinct(sibling_id),
    
    adult_siblings_two_parent =
      n_distinct(
        sibling_id[
          shared_father &
            shared_mother
        ]
      ),
    
    .groups = "drop"
  )

adult_exit_siblings <- adult_exit_panel %>%
  left_join(
    adult_sibling_counts,
    by = c(
      "person_id",
      "wave_year"
    ),
    relationship = "many-to-one"
  ) %>%
  mutate(
    adult_siblings =
      replace_na(
        adult_siblings,
        0L
      ),
    
    adult_siblings_two_parent =
      replace_na(
        adult_siblings_two_parent,
        0L
      )
  )

adult_exit_siblings %>%
  count(
    adult_siblings,
    sort = FALSE
  )

adult_exit_siblings %>%
  summarise(
    observations = n(),
    
    mean_adult_siblings =
      mean(adult_siblings),
    
    median_adult_siblings =
      median(adult_siblings),
    
    maximum_adult_siblings =
      max(adult_siblings),
    
    observations_with_siblings =
      sum(adult_siblings > 0),
    
    proportion_with_siblings =
      mean(adult_siblings > 0)
  )

adult_exit_siblings %>%
  summarise(
    any_parent_mean =
      mean(adult_siblings),
    
    two_parent_mean =
      mean(adult_siblings_two_parent),
    
    any_parent_available =
      mean(adult_siblings > 0),
    
    two_parent_available =
      mean(
        adult_siblings_two_parent > 0
      )
  )


# 24. 형제자매 모형자료 ------------------------------------------

model_data_siblings <- model_data %>%
  mutate(
    wave_year_number =
      as.integer(
        as.character(wave_year)
      )
  ) %>%
  left_join(
    adult_sibling_counts,
    by = c(
      "person_id",
      "wave_year_number" = "wave_year"
    ),
    relationship = "many-to-one"
  ) %>%
  mutate(
    adult_siblings =
      replace_na(
        adult_siblings,
        0L
      ),
    
    adult_siblings_two_parent =
      replace_na(
        adult_siblings_two_parent,
        0L
      )
  )


stopifnot(
  nrow(model_data_siblings) ==
    nrow(model_data)
)


model_data_siblings %>%
  summarise(
    correlation =
      cor(
        adult_siblings,
        household_size,
        use = "complete.obs"
      )
  )


# 25. 성인 형제자매 모형 ----------------------------------------

model_4a <- glm(
  exit ~
    age_centered +
    I(age_centered^2) +
    sex +
    parent_state +
    married_observed +
    adult_siblings +
    wave_year,
  data = model_data_siblings,
  family = binomial()
)


model_4b <- glm(
  exit ~
    age_centered +
    I(age_centered^2) +
    sex +
    parent_state +
    household_size_centered +
    married_observed +
    adult_siblings +
    wave_year,
  data = model_data_siblings,
  family = binomial()
)

stopifnot(
  model_4a$converged,
  model_4b$converged
)

adult_sibling_results <- bind_rows(
  tidy_cluster(
    model_4a,
    model_data_siblings$person_id,
    "Model 4a: adult siblings"
  ),
  
  tidy_cluster(
    model_4b,
    model_data_siblings$person_id,
    "Model 4b: + household size"
  )
)

adult_sibling_results %>%
  filter(
    term %in% c(
      "adult_siblings",
      "household_size_centered"
    )
  ) %>%
  select(
    model,
    term,
    odds_ratio,
    or_conf_low,
    or_conf_high,
    p.value
  ) %>%
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 3)
    )
  )


tibble(
  model = c(
    "Model 3",
    "Model 4a",
    "Model 4b"
  ),
  
  AIC = c(
    AIC(model_3),
    AIC(model_4a),
    AIC(model_4b)
  )
)

# 26. 성인 형제자매 수별 이탈률 -------------------------------

adult_sibling_plot_data <-
  adult_exit_siblings %>%
  mutate(
    adult_sibling_group = case_when(
      adult_siblings >= 3L ~ "3+",
      TRUE ~ as.character(
        adult_siblings
      )
    ),
    
    adult_sibling_group = factor(
      adult_sibling_group,
      levels = c(
        "0", "1", "2", "3+"
      )
    )
  ) %>%
  group_by(adult_sibling_group) %>%
  summarise(
    intervals = n(),
    exits = sum(exit_adult),
    exit_rate = mean(exit_adult),
    .groups = "drop"
  ) %>%
  mutate(
    lower = map2_dbl(
      exits,
      intervals,
      ~ binom.test(.x, .y)$conf.int[1]
    ),
    
    upper = map2_dbl(
      exits,
      intervals,
      ~ binom.test(.x, .y)$conf.int[2]
    )
  )

p_adult_siblings <- ggplot(
  adult_sibling_plot_data,
  aes(
    x = adult_sibling_group,
    y = exit_rate,
    group = 1
  )
) +
  geom_line(
    linewidth = 0.8,
    color = "#6A4C93"
  ) +
  geom_point(
    size = 3,
    color = "#6A4C93"
  ) +
  geom_errorbar(
    aes(
      ymin = lower,
      ymax = upper
    ),
    width = 0.15,
    color = "#6A4C93"
  ) +
  scale_y_continuous(
    labels = percent_label
  ) +
  labs(
    title = "동거 성인 형제자매 수와 출생가구 이탈률",
    subtitle = "친부 또는 친모를 공유하는 15세 이상 형제자매",
    x = "동거 성인 형제자매 수",
    y = "3년 이탈률"
  ) +
  theme_minimal(base_size = 12)

p_adult_siblings

sibling_or_plot_data <-
  adult_sibling_results %>%
  filter(
    model ==
      "Model 4b: + household size",
    
    term %in% c(
      "sexfemale",
      "parent_stateconfirmed_father",
      "parent_stateconfirmed_mother",
      "household_size_centered",
      "married_observedTRUE",
      "adult_siblings"
    )
  ) %>%
  mutate(
    variable = recode(
      term,
      sexfemale =
        "여성",
      parent_stateconfirmed_father =
        "아버지만 동거",
      parent_stateconfirmed_mother =
        "어머니만 동거",
      household_size_centered =
        "가구원 수",
      married_observedTRUE =
        "혼인 관찰",
      adult_siblings =
        "성인 형제자매 수"
    )
  )

p_sibling_or <- ggplot(
  sibling_or_plot_data,
  aes(
    x = odds_ratio,
    y = reorder(
      variable,
      odds_ratio
    )
  )
) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_errorbarh(
    aes(
      xmin = or_conf_low,
      xmax = or_conf_high
    ),
    height = 0.15,
    color = "#275D8C"
  ) +
  geom_point(
    size = 3,
    color = "#275D8C"
  ) +
  scale_x_log10() +
  labs(
    title = "출생가구 이탈 모형의 조정된 오즈비",
    subtitle = "개인 단위 군집 표준오차, 95% 신뢰구간",
    x = "오즈비(log 척도)",
    y = NULL
  ) +
  theme_minimal(base_size = 12)

p_sibling_or

write_csv(
  adult_sibling_results,
  "outputs/adult-sibling-model-results.csv"
)

ggsave(
  "outputs/adult-siblings-exit-rate.png",
  p_adult_siblings,
  width = 7,
  height = 5,
  dpi = 300
)

ggsave(
  "outputs/adult-siblings-odds-ratio.png",
  p_sibling_or,
  width = 7,
  height = 5,
  dpi = 300
)
