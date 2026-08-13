# =============================================================
# R/natal_rules.R  --  natal_location (면 단위) 추정
#
# sex_rules.R 와 달리 행 단위로 끝나지 않는다. 부모 행·타 식년 행을
# 참조해야 하므로 person 단위 요약 테이블을 만들어 main.R 에서 join 한다.
#
#   [벡터 함수]
#     birth_year_from_age(year, age)
#     ganzhi_index(gz) / snap_to_ganzhi(est, gz_idx)
#   [person 단위 요약 테이블 반환]
#     person_birth_year(df)      person_id, birth_year, birth_year_src
#     person_first_obs(df)       person_id, first_*
#     parent_myeon_at_birth(df, birth)  person_id, natal_myeon_parent, ...
#   [분류]
#     natal_status(...)          native_* / in_married / in_migrant_cand
#
# ※ 중요한 한계
#   person_id 는 면별 블록으로 발급되어 있고(면1:1~13196, 면2:16138~30503 …)
#   여러 면에 걸친 person_id 0건, 면을 넘는 father_id 0건.
#   즉 면 간 이동은 자료 구조상 관측 불가능하며, 면내 출생자의
#   natal_myeon 은 관찰 면과 항상 같다(동어반복). 면 단위에서 실질적인
#   정보는 natal_myeon 이 아니라 natal_status 다.
# =============================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(stringi)
})

# norm_txt() / norm_rel() 를 재사용하므로 sex_rules.R 을 먼저 source 해야 한다
if (!exists("norm_rel")) stop("R/sex_rules.R 을 먼저 source 하세요")

NATAL_RULES <- list(
  gan = c("甲","乙","丙","丁","戊","己","庚","辛","壬","癸"),
  ji  = c("子","丑","寅","卯","辰","巳","午","未","申","酉","戌","亥"),
  ganzhi_window   = 30,   # 간지로 보정할 때 나이 기반 추정치와 허용 오차
  parent_gap_high = 10,   # 부모 기록과 출생연도 간격 → conf
  parent_gap_med  = 25,
  age_infant      = 5,    # 최초 등장 나이 → 출생지로 인정
  age_child       = 15,
  # 혼입 여성 판별용 (natal 이 외부일 가능성이 높아 NA 처리)
  in_married_rel  = "[妻婦妾嫂]$|^(처|부|첩|수|후처|계모|서모)$"
)

# =============================================================
# 벡터 함수
# =============================================================

#' 나이 기반 출생연도 (연령은 세는나이 가정)
birth_year_from_age <- function(register_year, age) {
  as.integer(register_year) - as.integer(age) + 1L
}

#' 간지 → 60주기 인덱스(0~59). 형식이 아니면 NA
ganzhi_index <- function(gz) {
  g <- norm_txt(gz)   # sex_rules.R 의 정규화 재사용
  i <- match(str_sub(g, 1, 1), NATAL_RULES$gan) - 1L
  j <- match(str_sub(g, 2, 2), NATAL_RULES$ji)  - 1L
  k <- (i * 6L - j * 5L) %% 60L      # 중국잉여정리 해
  if_else(is.na(i) | is.na(j) | str_length(g) != 2L, NA_integer_, k)
}

#' 간지로 나이 기반 추정치를 보정.
#' 추정치 ±window 안에서 간지가 맞는 해로 스냅한다.
snap_to_ganzhi <- function(est, gz_idx, window = NATAL_RULES$ganzhi_window) {
  base <- (est - 4L) %% 60L
  d    <- (gz_idx - base) %% 60L
  cand_up   <- est + d            # 간지가 맞는 가장 가까운 이후 연도
  cand_down <- cand_up - 60L
  best <- if_else(abs(cand_up - est) <= abs(cand_down - est), cand_up, cand_down)
  if_else(is.na(gz_idx) | is.na(est) | abs(best - est) > window, est, best)
}

# =============================================================
# person 단위 요약
# =============================================================

#' 개인별 출생연도.
#' 여러 식년의 (등록년 - 나이 + 1) 중앙값을 잡고, 간지가 있으면 스냅한다.
person_birth_year <- function(df) {
  df %>%
    mutate(
      .y  = as.integer(register_year),
      .a  = as.integer(age),
      .by_est = birth_year_from_age(.y, .a),
      .gz = ganzhi_index(birth_ganzhi)
    ) %>%
    filter(!is.na(person_id)) %>%
    group_by(person_id) %>%
    summarise(
      .est = if (all(is.na(.by_est))) NA_integer_
      else as.integer(median(.by_est, na.rm = TRUE)),
      .gz  = if (all(is.na(.gz))) NA_integer_
      else as.integer(names(sort(table(.gz), decreasing = TRUE))[1]),
      .groups = "drop"
    ) %>%
    mutate(
      birth_year = snap_to_ganzhi(.est, .gz),
      birth_year_src = case_when(
        is.na(birth_year)                ~ NA_character_,
        is.na(.gz)                       ~ "age",
        birth_year == .est               ~ "age+ganzhi",
        TRUE                             ~ "ganzhi_adj"
      )
    ) %>%
    select(person_id, birth_year, birth_year_src)
}

#' 개인이 처음 관찰된 식년의 정보
person_first_obs <- function(df) {
  df %>%
    filter(!is.na(person_id), !is.na(register_year)) %>%
    mutate(.y = as.integer(register_year)) %>%
    arrange(person_id, .y) %>%
    group_by(person_id) %>%
    slice_head(n = 1) %>%
    ungroup() %>%
    transmute(
      person_id,
      first_year     = .y,
      first_age      = as.integer(age),
      first_myeon    = as.character(myeon_code),
      first_village  = as.character(village_name_raw),
      first_rel      = norm_rel(relation_to_head),
      first_entry    = norm_txt(entry_status),
      first_movement = norm_txt(movement),
      has_parent     = FALSE   # 아래에서 갱신
    )
}

#' 추정 출생연도에 가장 가까운 부모 기록의 면.
#' 부모도 이사하므로 '부모의 아무 기록'이 아니라 시점을 맞춘다.
#' 부(父) 우선, 없으면 모(母).
parent_myeon_at_birth <- function(df, birth) {
  link <- df %>%
    filter(!is.na(person_id)) %>%
    select(person_id, father_id, mother_id) %>%
    pivot_longer(c(father_id, mother_id),
                 names_to = "side", values_to = "parent_id") %>%
    filter(!is.na(parent_id)) %>%
    distinct(person_id, side, parent_id)
  
  parent_obs <- df %>%
    filter(!is.na(person_id), !is.na(myeon_code), !is.na(register_year)) %>%
    transmute(parent_id = person_id,
              p_year    = as.integer(register_year),
              p_myeon   = as.character(myeon_code)) %>%
    distinct()
  
  link %>%
    inner_join(birth %>% filter(!is.na(birth_year)), by = "person_id") %>%
    inner_join(parent_obs, by = "parent_id", relationship = "many-to-many") %>%
    mutate(gap       = abs(p_year - birth_year),
           side_rank = if_else(side == "father_id", 1L, 2L)) %>%
    arrange(person_id, side_rank, gap) %>%
    distinct(person_id, .keep_all = TRUE) %>%
    transmute(
      person_id,
      natal_myeon_parent = p_myeon,
      parent_side = if_else(side == "father_id", "father", "mother"),
      parent_gap  = gap,
      parent_conf = case_when(
        gap <= NATAL_RULES$parent_gap_high ~ "high",
        gap <= NATAL_RULES$parent_gap_med  ~ "medium",
        TRUE                               ~ "low"
      )
    )
}

# =============================================================
# 분류
# =============================================================

#' 출생지 지위. 벡터 in / 벡터 out
#'   native_parent   부모 기록으로 확인
#'   native_infant   0~5세에 등장
#'   native_child    6~15세에 등장
#'   native_outmarry 出嫁 기록 → 현재 호가 natal
#'   in_married      성인 혼입 여성 → natal 은 외부, 관측 불가
#'   in_migrant_cand 성인으로 처음 등장 → 유입 후보, 관측 불가
natal_status <- function(has_parent, first_age, first_rel, first_movement, sex) {
  R <- NATAL_RULES
  case_when(
    has_parent                                    ~ "native_parent",
    !is.na(first_age) & first_age <= R$age_infant ~ "native_infant",
    !is.na(first_age) & first_age <= R$age_child  ~ "native_child",
    first_movement == "出嫁"                      ~ "native_outmarry",
    !is.na(first_rel) &
      str_detect(first_rel, R$in_married_rel) &
      coalesce(sex, "") == "female"               ~ "in_married",
    TRUE                                          ~ "in_migrant_cand"
  )
}

#' natal_status 로부터 면을 확정.
#' 유입 후보·혼입 여성은 관찰 면을 베끼지 않고 NA 로 둔다.
#' myeon_code 가 정수로 읽힌 경우에도 동작하도록 문자로 고정한다
#' (case_when 은 모든 분기의 타입이 같아야 한다)
natal_myeon_of <- function(status, natal_myeon_parent, first_myeon) {
  p <- as.character(natal_myeon_parent)
  f <- as.character(first_myeon)
  case_when(
    status == "native_parent"    ~ coalesce(p, f),
    str_starts(status, "native") ~ f,
    TRUE                         ~ NA_character_
  )
}

natal_conf <- function(status, parent_conf) {
  case_when(
    status == "native_parent"   ~ coalesce(parent_conf, "medium"),
    status == "native_infant"   ~ "high",
    status == "native_child"    ~ "medium",
    status == "native_outmarry" ~ "medium",
    TRUE                        ~ NA_character_
  )
}

# =============================================================
# 회귀 테스트
# =============================================================
natal_rules_selftest <- function() {
  chk <- c(
    ganzhi_index("辛卯") == 27L,                       # 1651·1711·1771
    is.na(ganzhi_index("")),
    birth_year_from_age(1717L, 67L) == 1651L,
    snap_to_ganzhi(1650L, 27L) == 1651L,               # 가장 가까운 辛卯
    snap_to_ganzhi(1682L, 27L) == 1711L,               # 1651(31) 보다 1711(29)
    snap_to_ganzhi(1650L, NA_integer_) == 1650L,       # 간지 없으면 원값
    natal_status(TRUE,  40L, "妻", NA, "female") == "native_parent",
    natal_status(FALSE,  3L, "女", NA, "female") == "native_infant",
    natal_status(FALSE, 30L, "妻", NA, "female") == "in_married",
    natal_status(FALSE, 30L, "雇工", NA, "male")  == "in_migrant_cand",
    is.na(natal_myeon_of("in_married", NA, "5")),
    natal_myeon_of("native_infant", NA, 5L) == "5",   # 정수 myeon_code 도 처리
    natal_myeon_of("native_parent", 3L, 5L) == "3"
  )
  if (all(chk)) cat("natal_rules selftest: 통과 (", length(chk), "건 )\n")
  else cat("natal_rules selftest: 실패 -", which(!chk), "\n")
  invisible(which(!chk))
}