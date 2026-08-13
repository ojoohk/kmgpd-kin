# =============================================================
# scripts/sex_rules.R  --  KMGPD 성별(sex) 추정 규칙
#
#
#   norm_txt(x) / norm_rel(x)      정규화
#   relation_class(rel)            kin/head/slave/labor/unusable 범주
#   sex_from_relation(rel)         2단계
#   relation_rule(rel)             어느 규칙이 발동했는지
#   sex_from_occupation(occ)       3단계
#   sex_from_name(name)            4단계
#   sex_confidence(sex, rel, src)  근거 강도
#
# 규칙 수정은 SEX_RULES 안에서만.
# =============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(stringi)   # tidyverse 가 attach 하지 않으므로 명시적으로 필요
})

SEX_RULES <- list(
  
  # ---- 정규화 -------------------------------------------------
  variant_map = c(
    "侄" = "姪", "婿" = "壻", "胥" = "壻", "姉" = "姊",
    "后" = "後", "仪" = "儀", "蘖" = "孼", "村" = "寸", "媤" = "侍"
  ),
  
  # ---- 2단계: relation_to_head --------------------------------
  # 성별 정보가 없는 범주. 결측이 아니라 '3단계로 넘김'
  class_head  = c("主戶", "주호", "호주"),
  class_slave = c("奴婢", "노비"),
  class_labor = c("雇工", "고공", "雇", "雇公", "率人", "솔인", "率", "同居"),
  # 판독불가 마스킹 / 컬럼 밀림 / 제3자 기준 기술 / 절단
  unusable = c("x", "xx", "口",
               "소사", "악지", "석재", "환", "萬碩妻",
               "女+男", "雇工/奴", "儀"),
  
  # 한글은 접미 규칙이 위험하므로 전량 룩업
  #   '부' = 婦(며느리, 여) 263 vs 父·夫(남) 4  → 여성
  #   그러나 처부·시부·계부·매부·종조부·비부 = 남성 → 접미 규칙 금지
  ko_female = c(
    "녀","처","모","부","매","수","첩",
    "손녀","시모","처모","제수","질녀","형수","조모","노처","후처","숙모",
    "계모","처제","손부","서모","과수","자부","의녀","종조모","처숙모",
    "고모","빙모","시조모","시숙모","외손녀","서녀","외조모","서매","종매",
    "여동생","부실","자처","봉모","동생녀","쌍생녀","제매","동생매","형처",
    "종수","사촌처","과제수","과녀","전처","과부","제부","질부","질손녀",
    "외질녀","서숙모"
  ),
  ko_male = c(
    "자","제","형","손","서","조","숙","질",
    "손자","질자","처남","매부","종제","생질","처부","계부","종조부",
    "백삼촌","시부","서숙","삼촌숙","서자","후처자","여서","종형","얼삼촌",
    "계조","동성숙","종질","처삼촌","적동생","비부"
  ),
  ko_ambig = c("사촌", "동성사촌", "처사촌", "동생"),
  
  # 접미 규칙으로 틀리는 한자 예외 (규칙보다 먼저 적용)
  exc_female = c("女孫",                     # 손녀 (孫$ → 남 오분류 방지)
                 "妻弟", "妻兄",             # 처제/처형: 弟·兄 이지만 여성 우세
                 "娣", "別室", "側室", "副室",
                 "妹/寡妹", "束伍保妻"),
  exc_male   = c("女孫子", "子孫", "三寸", "庶", "家夫", "家翁",
                 "婢夫雇工", "雇工婢夫"),
  exc_na     = c("同生", "四寸", "再從", "同姓", "妻同生"),
  
  # 접미(마지막 글자) 규칙.
  # 奴婢·노비는 class_slave 에서 먼저 걸러야 婢$ 에 잡히지 않음
  han_f = "[妻母女婦嫂妾妹姑姊娣室婢]$",
  han_m = "[父夫子兄弟祖叔壻姪甥男娚孫奴翁]$",
  ko_f  = "[녀처첩수매모비]$",   # 미등록 한글값 안전망 ('부' 제외)
  ko_m  = "[자제형손숙남서]$",
  
  # ---- 3단계: occupation --------------------------------------
  # 적용 순서가 중요: 남성예외 → 여성 → 남성
  #   驛婢·驛女·寡女私婢 는 남성 키워드(驛)와 겹치므로 여성 우선
  #   단 婢夫·鰥夫·大夫·醫女保 는 여성 글자를 포함하나 남성 → 최우선 예외
  occ_m_exc = "鰥夫|婢夫|巫夫|大夫|婢父|醫女保",
  occ_f = paste0("夫人|婦人|婢|寡女|寡婦|良女|驛女|巫女|醫女|獨女|召史|女$|",
                 "비$|^사비|^과녀|^과부|^양녀|^소사"),
  occ_m = paste0("奴|幼學|業|武|軍|兵|保|吏|匠|衛|郞|閑良|校生|貢生|忠義|",
                 "通德|折衝|嘉善|通政|僧|驛|烽燧|牧子|束伍|居士|律生|日守|",
                 "木手|老除|水手|^노|사노|유학|업무|업유|속오|수군|역리|",
                 "보$|군$|장$|한량|교생|목수|거사"),
  # 신분만 나타내고 성별은 알 수 없음 (良人: 남 103 vs 여 34 로 혼재)
  occ_neutral = c("良人", "양인", "病人", "병인", "x", "xx"),
  
  # ---- 4단계: full_name_raw -----------------------------------
  # 召史 = 기혼 평민 여성 존칭, 氏 = 사족 여성
  name_female = "(召史|소사|氏|씨)$",
  
  # ---- 근거 강도가 낮은 라벨 ----------------------------------
  low_conf = c("妻弟", "妻兄", "처제", "庶", "女孫子", "子孫", "적동생", "질")
)

# =============================================================
# 1단계. 정규화
# =============================================================
# NFKC : 호환한자 女(U+F981)·六(U+F9D1)·良(U+F97C) → 정자
#        (안 하면 女 / 女壻 / 女孫 이 서로 다른 값으로 쪼개짐)
# 공백·개행 전면 제거 : "妻娚\n", "甥\n姪", "妻娚 妻"
norm_txt <- function(x) {
  x %>%
    as.character() %>%
    stri_trans_nfkc() %>%
    str_replace_all("\\s+", "") %>%
    na_if("")
}

# 이체자까지 통합. 멱등이므로 이미 정규화된 벡터를 넣어도 무방
norm_rel <- function(x) {
  norm_txt(x) %>% str_replace_all(SEX_RULES$variant_map)
}

# =============================================================
# 2단계. relation_to_head
# =============================================================

#' 관계어의 범주. 성별 판정 대상은 "kin" 뿐이고
#' head/slave/labor 는 3단계(occupation)로 넘어간다.
relation_class <- function(rel) {
  r <- norm_rel(rel)
  case_when(
    is.na(r)                        ~ "head_blank",   # 공란 = 호주
    r %in% SEX_RULES$class_head     ~ "head",
    r %in% SEX_RULES$class_slave    ~ "slave",
    r %in% SEX_RULES$class_labor    ~ "labor",
    r %in% SEX_RULES$unusable       ~ "unusable",
    TRUE                            ~ "kin"
  )
}

#' 관계어 → "female" / "male" / NA
sex_from_relation <- function(rel) {
  r  <- norm_rel(rel)
  R  <- SEX_RULES
  case_when(
    relation_class(r) != "kin"           ~ NA_character_,
    r %in% R$exc_female                  ~ "female",
    r %in% R$exc_male                    ~ "male",
    r %in% c(R$exc_na, R$ko_ambig)       ~ NA_character_,
    r %in% R$ko_female                   ~ "female",
    r %in% R$ko_male                     ~ "male",
    str_detect(r, R$han_f)               ~ "female",
    str_detect(r, R$han_m)               ~ "male",
    str_detect(r, R$ko_f)                ~ "female",
    str_detect(r, R$ko_m)                ~ "male",
    TRUE                                 ~ NA_character_
  )
}

#' 어느 규칙이 발동했는지 (sex_source 용)
relation_rule <- function(rel) {
  r <- norm_rel(rel)
  R <- SEX_RULES
  cls <- relation_class(r)
  case_when(
    cls != "kin"                              ~ paste0("class:", cls),
    r %in% c(R$exc_female, R$exc_male)        ~ "rel_exception",
    r %in% c(R$exc_na, R$ko_ambig)            ~ "rel_ambiguous",
    r %in% c(R$ko_female, R$ko_male)          ~ "rel_ko_lookup",
    str_detect(r, R$han_f) |
      str_detect(r, R$han_m)                  ~ "rel_han_suffix",
    str_detect(r, R$ko_f) |
      str_detect(r, R$ko_m)                   ~ "rel_ko_suffix",
    TRUE                                      ~ "rel_unresolved"
  )
}

# =============================================================
# 3단계. occupation
# =============================================================
sex_from_occupation <- function(occ) {
  o <- norm_txt(occ)
  R <- SEX_RULES
  case_when(
    is.na(o) | o %in% R$occ_neutral   ~ NA_character_,
    str_detect(o, R$occ_m_exc)        ~ "male",
    str_detect(o, R$occ_f)            ~ "female",
    str_detect(o, R$occ_m)            ~ "male",
    TRUE                              ~ NA_character_
  )
}

# =============================================================
# 4단계. full_name_raw — 召史(소사)·氏 접미
# =============================================================
# note 는 쓰지 않는다. '奴婢秩'(명부 구획), '…幼學李滿肇戶下去'(전입해 온 호의
# 호주) 처럼 남성 키워드 대부분이 본인이 아닌 제3자를 가리켜 허위 신호가 된다.
sex_from_name <- function(name) {
  n <- norm_txt(name)
  if_else(!is.na(n) & str_detect(n, SEX_RULES$name_female),
          "female", NA_character_)
}

# =============================================================
# 부가. 근거 강도
# =============================================================
sex_confidence <- function(sex, rel, source) {
  r <- norm_rel(rel)
  case_when(
    is.na(sex)                   ~ NA_character_,
    r %in% SEX_RULES$low_conf    ~ "low",
    source == "rel_ko_suffix"    ~ "low",
    TRUE                         ~ "high"
  )
}

# =============================================================
# 회귀 테스트 : 규칙을 수정한 뒤 반드시 실행
#   순서 의존성(驛女 여성우선 / 婢夫 남성예외 / 奴婢가 婢$ 에 안 걸리기)을 고정
# =============================================================
sex_rules_selftest <- function() {
  tc <- tibble::tribble(
    ~rel,       ~occ,     ~name,     ~expect,
    "妻",       NA,       NA,        "female",
    "子",       NA,       NA,        "male",
    "妻弟",     NA,       NA,        "female",  # 妻弟 = 처제
    "妻娚",     NA,       NA,        "male",    # 妻娚 = 처남
    "부",       NA,       NA,        "female",  # 婦(며느리)
    "처부",     NA,       NA,        "male",    # 妻父
    "매부",     NA,       NA,        "male",
    "女孫",     NA,       NA,        "female",  # 손녀
    "別室",     NA,       NA,        "female",
    "院婢",     NA,       NA,        "female",
    "妻娚\n",   NA,       NA,        "male",    # 개행 제거
    "奴婢",     "私婢",   NA,        "female",  # 3단계로 이관
    "奴婢",     "私奴",   NA,        "male",
    "主戶",     "幼學",   NA,        "male",
    "主戶",     "寡女",   NA,        "female",
    "主戶",     "驛女",   NA,        "female",  # 여성 우선
    "主戶",     "婢夫",   NA,        "male",    # 남성 예외 우선
    "主戶",     "良人",   "金召史",  "female",  # 4단계로 이관
    "主戶",     "良人",   NA,        NA,        # 미분류
    "x",        NA,       NA,        NA
  )
  
  got <- coalesce(sex_from_relation(tc$rel),
                  sex_from_occupation(tc$occ),
                  sex_from_name(tc$name))
  bad <- which(!((is.na(got) & is.na(tc$expect)) |
                   (!is.na(got) & !is.na(tc$expect) & got == tc$expect)))
  
  if (length(bad) == 0) {
    cat("sex_rules selftest: 통과 (", nrow(tc), "건 )\n")
  } else {
    cat("sex_rules selftest: 실패", length(bad), "건\n")
    print(tc[bad, ] %>% mutate(got = got[bad]))
  }
  invisible(bad)
}