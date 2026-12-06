# ==============================================================================
# 0. 라이브러리 및 데이터 준비
# ==============================================================================
library(shiny)
library(plotly)   # Data 2 (인터랙티브 그래프)
library(dplyr)
library(tidyr)    # Data 2 (pivot, complete)
library(ggplot2)

# PCA 탭에서 사진 전처리에 사용 (설치되어 있지 않으면 PCA 탭에만 안내 문구가 표시됨)
pca_pkgs_ok <- requireNamespace("magick", quietly = TRUE) && requireNamespace("png", quietly = TRUE)
if (pca_pkgs_ok) {
  library(magick)
  library(png)
}

# 추가 패키지 로드 (미설치 시 안전 처리)
has_maps    <- requireNamespace("maps", quietly = TRUE)
has_sf      <- requireNamespace("sf", quietly = TRUE) && requireNamespace("geodata", quietly = TRUE)
has_ggrepel <- requireNamespace("ggrepel", quietly = TRUE)

if (has_maps) {
  library(maps)
}

# 팀 이름 (상단 로고·브라우저 탭·푸터에 모두 반영됩니다)
team_name <- "빅데시" # 팀 이름으로 수정하세요

# 이화그린 기반 컬러 팔레트 (UI와 그래프에서 함께 사용)
ewha <- list(
  g900 = "#00462A", # 이화그린 (메인)
  g700 = "#0E6B47",
  g600 = "#177F57",
  g300 = "#8CC5A9",
  g100 = "#E1EFE7",
  ink  = "#14241C",
  ink2 = "#3F5148",
  mute = "#6A7B72",
  grid = "#E6EEE9",
  amber = "#C98A2E",
  amber_d = "#9A5F0F",
  red  = "#B3261E"
)

# 데이터 불러오기
df <- read.csv(
  "(병합)매출+기온.csv",
  fileEncoding = "UTF-8-BOM",
  check.names = FALSE
)

# 원본 CSV의 크기 (데이터셋 미리보기에 표시)
raw_n_rows <- nrow(df)
raw_n_cols <- ncol(df)

# 전처리 및 파생변수 생성
df <- df %>%
  mutate(
    연도 = ym %/% 100,
    월 = ym %% 100
  ) %>%
  filter(!is.na(생수매출), !is.na(생수비중), 생수매출 > 0) %>%
  group_by(시도) %>%
  mutate(
    # 지역별 평년 대비 상대적 생수 소비 지수 및 상대매장지수 (지역 간 규모 편향 제거)
    지역평균매출 = mean(생수매출, na.rm = TRUE),
    지역평균비중 = mean(생수비중, na.rm = TRUE),
    지역평균매장수 = mean(매장수, na.rm = TRUE),
    상대소비지수 = (생수매출 / 지역평균매출) * 100,
    상대매장지수 = 매장수 / 지역평균매장수,
    음수부족여부 = factor(
      if_else(상대소비지수 <= quantile(상대소비지수, 0.30, na.rm = TRUE), "음수부족(저소비)", "정상소비"),
      levels = c("정상소비", "음수부족(저소비)")
    )
  ) %>%
  ungroup()

# 결측·0 매출 행을 제외한 뒤 실제 분석에 사용되는 행 수
used_n_rows <- nrow(df)

# 전국 17개 시도 영문 매칭명 및 라벨 좌표
korea_meta <- data.frame(
  시도 = c(
    "서울특별시", "부산광역시", "대구광역시", "인천광역시", "광주광역시",
    "대전광역시", "울산광역시", "세종특별시", "경기도", "강원도",
    "충청북도", "충청남도", "전라북도", "전라남도", "경상북도",
    "경상남도", "제주특별자치도"
  ),
  단축명 = c(
    "서울", "부산", "대구", "인천", "광주",
    "대전", "울산", "세종", "경기", "강원",
    "충북", "충남", "전북", "전남", "경북",
    "경남", "제주"
  ),
  eng_name = c(
    "Seoul", "Busan", "Daegu", "Incheon", "Gwangju",
    "Daejeon", "Ulsan", "Sejong", "Gyeonggi-do", "Gangwon-do",
    "Chungcheongbuk-do", "Chungcheongnam-do", "Jeollabuk-do", "Jeollanam-do",
    "Gyeongsangbuk-do", "Gyeongsangnam-do", "Jeju"
  ),
  lat = c(
    37.5665, 35.1796, 35.8714, 37.4563, 35.1595,
    36.3504, 35.5384, 36.4800, 37.2750, 37.8228,
    36.6357, 36.6588, 35.8202, 34.8161, 36.5760,
    35.2383, 33.4996
  ),
  lon = c(
    126.9780, 129.0756, 128.6014, 126.7052, 126.8526,
    127.3845, 129.3114, 127.2890, 127.0095, 128.1555,
    127.4912, 126.6728, 127.1088, 126.4629, 128.5056,
    128.6922, 126.5312
  ),
  label_lon = c(
    126.98, 129.22, 128.60, 126.15, 126.82,
    127.38, 129.52, 127.12, 127.42, 128.25,
    127.78, 126.52, 127.12, 126.65, 128.68,
    128.28, 126.53
  ),
  label_lat = c(
    37.66, 35.02, 35.88, 37.45, 35.18,
    36.22, 35.56, 36.58, 37.18, 37.82,
    36.85, 36.62, 35.82, 34.72, 36.55,
    35.25, 33.48
  ),
  stringsAsFactors = FALSE
)

# 대한민국 17개 시도 행정구역 경계 폴리곤 생성 함수
get_korea_boundary_sf <- function() {
  if (has_sf) {
    try_gadm <- tryCatch({
      gadm_vect <- geodata::gadm(country = "KOR", level = 1, path = tempdir())
      gadm_sf <- sf::st_as_sf(gadm_vect)
      gadm_sf$시도 <- korea_meta$시도[match(gadm_sf$NAME_1, korea_meta$eng_name)]
      gadm_sf$시도[grepl("Seoul", gadm_sf$NAME_1, ignore.case = TRUE)] <- "서울특별시"
      gadm_sf$시도[grepl("Busan|Pusan", gadm_sf$NAME_1, ignore.case = TRUE)] <- "부산광역시"
      gadm_sf$시도[grepl("Daegu|Taegu", gadm_sf$NAME_1, ignore.case = TRUE)] <- "대구광역시"
      gadm_sf$시도[grepl("Incheon|Inch'on", gadm_sf$NAME_1, ignore.case = TRUE)] <- "인천광역시"
      gadm_sf$시도[grepl("Gwangju|Kwangju", gadm_sf$NAME_1, ignore.case = TRUE)] <- "광주광역시"
      gadm_sf$시도[grepl("Daejeon|Taejon", gadm_sf$NAME_1, ignore.case = TRUE)] <- "대전광역시"
      gadm_sf$시도[grepl("Ulsan", gadm_sf$NAME_1, ignore.case = TRUE)] <- "울산광역시"
      gadm_sf$시도[grepl("Sejong", gadm_sf$NAME_1, ignore.case = TRUE)] <- "세종특별시"
      gadm_sf$시도[grepl("Gyeonggi|Kyonggi", gadm_sf$NAME_1, ignore.case = TRUE)] <- "경기도"
      gadm_sf$시도[grepl("Gangwon|Kang-won", gadm_sf$NAME_1, ignore.case = TRUE)] <- "강원도"
      gadm_sf$시도[grepl("Chungcheongbuk|Ch'ungch'ongbuk", gadm_sf$NAME_1, ignore.case = TRUE)] <- "충청북도"
      gadm_sf$시도[grepl("Chungcheongnam|Ch'ungch'ongnam", gadm_sf$NAME_1, ignore.case = TRUE)] <- "충청남도"
      gadm_sf$시도[grepl("Jeollabuk|Chollabuk", gadm_sf$NAME_1, ignore.case = TRUE)] <- "전라북도"
      gadm_sf$시도[grepl("Jeollanam|Chollanam", gadm_sf$NAME_1, ignore.case = TRUE)] <- "전라남도"
      gadm_sf$시도[grepl("Gyeongsangbuk|Kyongsangbuk", gadm_sf$NAME_1, ignore.case = TRUE)] <- "경상북도"
      gadm_sf$시도[grepl("Gyeongsangnam|Kyongsangnam", gadm_sf$NAME_1, ignore.case = TRUE)] <- "경상남도"
      gadm_sf$시도[grepl("Jeju|Cheju", gadm_sf$NAME_1, ignore.case = TRUE)] <- "제주특별자치도"
      gadm_sf %>% filter(!is.na(시도))
    }, error = function(e) NULL)
    
    if (!is.null(try_gadm) && nrow(try_gadm) >= 15) {
      return(list(type = "sf", data = try_gadm))
    }
  }
  
  if (has_maps) {
    k_map <- map_data("world", region = "South Korea")
    lon_seq <- seq(125.9, 129.7, by = 0.04)
    lat_seq <- seq(33.1, 38.6, by = 0.04)
    grid_df <- expand.grid(lon = lon_seq, lat = lat_seq)
    
    in_korea <- rep(FALSE, nrow(grid_df))
    for (g in unique(k_map$group)) {
      sub_p <- k_map[k_map$group == g, ]
      if (nrow(sub_p) >= 3) {
        n_v <- nrow(sub_p)
        inside <- rep(FALSE, nrow(grid_df))
        j <- n_v
        for (i in seq_len(n_v)) {
          xi <- sub_p$long[i]; yi <- sub_p$lat[i]
          xj <- sub_p$long[j]; yj <- sub_p$lat[j]
          intersect <- ((yi > grid_df$lat) != (yj > grid_df$lat)) &
            (grid_df$lon < (xj - xi) * (grid_df$lat - yi) / (yj - yi + 1e-12) + xi)
          inside <- xor(inside, intersect)
          j <- i
        }
        in_korea <- in_korea | inside
      }
    }
    
    korea_grid <- grid_df[in_korea, ]
    dist_mat <- outer(korea_grid$lon, korea_meta$lon, "-")^2 +
      outer(korea_grid$lat, korea_meta$lat, "-")^2
    korea_grid$시도 <- korea_meta$시도[max.col(-dist_mat)]
    
    return(list(type = "grid", data = korea_grid, outline = k_map))
  }
  
  NULL
}

korea_geo <- get_korea_boundary_sf()

# ==============================================================================
# 0-1. UI 헬퍼 (그래프 테마 / 인사이트 박스 / 페이지 구성 요소)
# ==============================================================================

# 모든 그래프에 공통으로 쓰는 이화그린 톤 테마
theme_ewha <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      text = element_text(color = ewha$ink),
      plot.background = element_rect(fill = "white", color = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = ewha$grid, linewidth = 0.4),
      axis.text = element_text(color = ewha$ink2),
      axis.title = element_text(color = ewha$mute, size = base_size - 1),
      plot.title = element_text(face = "bold", color = ewha$g900),
      plot.subtitle = element_text(color = ewha$mute, size = base_size - 1.5, margin = margin(b = 8)),
      legend.title = element_text(face = "bold", color = ewha$ink2),
      plot.margin = margin(8, 14, 8, 8)
    )
}

# 기존 "• 항목<br>" 형태의 인사이트 문자열을 카드형 목록으로 변환
# - 첫 줄은 제목, "•"로 시작하는 줄은 항목, "→"로 시작하는 줄은 다음 단계 링크
render_insight <- function(title, body, next_goto = NULL) {
  parts <- trimws(strsplit(body, "<br>", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  
  rows <- list()
  next_row <- NULL
  for (p in parts) {
    if (startsWith(p, "<b>→")) {
      next_row <- p
    } else if (startsWith(p, "•")) {
      rows[[length(rows) + 1]] <- trimws(sub("^•", "", p))
    } else if (length(rows) > 0) {
      # 이어지는 문장은 직전 항목에 줄바꿈으로 붙임
      rows[[length(rows)]] <- paste0(rows[[length(rows)]], "<br>", p)
    } else {
      rows[[length(rows) + 1]] <- p
    }
  }
  
  items <- vapply(seq_along(rows), function(i) {
    sprintf(
      "<div class='insight-row' style='--i:%d'><span class='insight-dot'></span><div>%s</div></div>",
      i, rows[[i]]
    )
  }, character(1))
  
  nxt <- ""
  if (!is.null(next_row)) {
    goto_attr <- if (!is.null(next_goto)) sprintf(" data-goto='%s'", next_goto) else ""
    nxt <- sprintf(
      "<div class='insight-next'%s style='--i:%d' role='button' tabindex='0'>%s</div>",
      goto_attr, length(rows) + 1, next_row
    )
  }
  
  HTML(paste0("<span class='insight-title'>", title, "</span>", paste(items, collapse = ""), nxt))
}

# Data 1 하위 단계 탭 제목 (번호 원 + 라벨)
step_tab_title <- function(no, label) {
  tags$span(class = "step-tab", tags$span(class = "step-no", no), tags$span(class = "step-label", label))
}

# 물결 SVG (히어로 하단 애니메이션)
wave_svg <- function(cls) {
  HTML(sprintf(
    "<svg class='wave %s' viewBox='0 0 2880 120' preserveAspectRatio='none' aria-hidden='true'><path d='M0,60 C180,20 540,100 720,60 C900,20 1260,100 1440,60 C1620,20 1980,100 2160,60 C2340,20 2700,100 2880,60 V120 H0 Z'/></svg>",
    cls
  ))
}

# ------------------------------------------------------------------------------
# 0-2. Data 2 모듈 (국민건강영양조사 2022-2024, 65세 이상 수분 섭취)
#  - 분석(PCA, glmnet, CV)은 prepare_data2.R에서 미리 실행해 data2_cache.rds로 저장해 두고,
#    앱은 그 집계 결과만 읽습니다. (앱 실행에 SAS 원자료는 필요하지 않습니다.)
# ------------------------------------------------------------------------------
# 시리즈 구분 색 (이화그린 톤에 맞춰 조정)
D2_GREEN <- "#177F57"; D2_ORANGE <- "#D2691E"; D2_BLUE <- "#2F6F94"
D2_AGE <- c("65–69","70–74","75–79","80+")
D2_FONT <- "Pretendard Variable, Pretendard, -apple-system, BlinkMacSystemFont, Apple SD Gothic Neo, Malgun Gothic, Noto Sans KR, sans-serif"

data2Load <- function(path="data2_cache.rds") {
  if (!file.exists(path)) return(NULL)
  x <- readRDS(path)
  if (!identical(x$version,1L)) stop("Data 2 cache version mismatch. Run prepare_data2.R again.")
  x
}
# 캐시를 못 읽어도 Data 1 등 나머지 화면은 정상 동작하도록 오류를 잡아 둡니다.
d2_cache_error <- NULL
d2 <- tryCatch(data2Load("data2_cache.rds"), error = function(e) { d2_cache_error <<- conditionMessage(e); NULL })

# 상단 핵심 수치 한 칸 (Data 1, Data 2 공통)
kpi_item <- function(key = NULL, label, value = NULL, unit = NULL, sub = NULL, decimals = 0, pre = NULL, text = NULL) {
  div(
    class = "kpi",
    div(class = "kpi-label", label),
    div(
      class = "kpi-value",
      if (!is.null(pre)) span(class = "kpi-pre", pre),
      if (!is.null(text)) {
        span(class = "kpi-text", text)
      } else {
        span(
          class = "countup", `data-key` = key, `data-target` = value, `data-decimals` = decimals,
          formatC(value, format = "f", digits = decimals, big.mark = ",")
        )
      },
      if (!is.null(unit)) span(class = "kpi-unit", unit)
    ),
    div(class = "kpi-sub", sub)
  )
}

d2_panel <- function(title,...,note=NULL) tags$section(class="d2-panel",h4(title),...,if(!is.null(note)) p(class="help-block",note))
d2_details <- function(title,...) tags$details(class="d2-details",tags$summary(title),div(class="d2-detail-body",...))
d2_why <- function(q,why) div(class="d2-why",h3(q),p(why))
d2_plot <- function(id,height="350px") plotlyOutput(id,height=height)
d2_table <- function(id) div(class="table-responsive",tableOutput(id))
d2_row <- function(...) {
  items <- list(...)
  fluidRow(lapply(items,function(item) column(12 / length(items),item)))
}

# 1205 박제연 추가(insight트 표시용)
d2_insight <- function(text) p(
  style = "font-size:16px; font-weight:600; color:#00462A; margin:10px 0 4px;",
  HTML(text)
)

data2UI <- function(id) {
  ns <- NS(id)
  div(
    class = "app-shell d2-root",
    style = "grid-template-columns:1fr",
    # 오른쪽: 본문
    div(
      class = "app-main",
      uiOutput(ns("status")),
      tabsetPanel(id=ns("section"),type="tabs",
        tabPanel(title=step_tab_title("1","데이터·EDA"),value="d2_eda",
          d2_why("총수분 AI 미달은 어느 집단에서 흔한가?","수분 섭취 분포와 성별·연령대별 AI 미달 비율을 비교합니다."),
          d2_panel("분석 대상과 기준",
            p("65세 이상 노인의 24시간 회상법(24RC) 자료를 분석합니다."),
            tags$ul(
              tags$li(strong("저섭취(AI 미달): "),"하루 총수분이 남성 2,100 mL / 여성 1,800 mL 미만(충분섭취량 기준)."),
              tags$li(strong("총수분(mL): "),"물(컵 × 200) + 식품 수분."),
              tags$li(strong("보조 회귀: "),"식이 정보로 물 섭취량(컵)을 설명하며, AI 미달 여부는 예측하지 않습니다.")),
            textOutput(ns("sample_note")),
            d2_details("데이터 정제와 연도별 표본·변수 수",
              p("개인 × 식품 행렬을 구성해 연도별로 고차원 분석을 반복합니다."),
              tags$ol(tags$li("65세 이상 중 물 섭취량과 24RC 응답이 있는 개인을 선정합니다."),
                tags$li("음식코드는 뒤 4자리로 통합하고, 2명 이상 섭취한 재료·음식을 남깁니다."),
                tags$li("개인 × 재료·음식 행렬에 log1p(g)를 적용합니다. 미섭취는 0, 분산이 0인 변수는 제외합니다.")),
              d2_table(ns("dim_table")),
              p(class="help-block","p는 재료(f_)와 음식(d_) 변수 수입니다. 식품군(g_)은 별도 보조 분석에 사용합니다."),
              p(class="help-block","AI 기준: 보건복지부·한국영양학회, 2020 한국인 영양소 섭취기준. 65–74세·75세 이상 모두 남성 2,100 / 여성 1,800 mL/일. ",
                tags$a("2020 KDRIs 공개자료",href="https://kns.or.kr/FileRoom/FileRoom_view.asp?BoardID=Kdr&idx=108",target="_blank",rel="noopener noreferrer")," · ",
                tags$a("성별·연령별 수분 기준표 확인",href="https://uemc.ac.kr/cancer/info/info_pg03_01.jsp?board_code=BOARD_1&board_sequence=19095&dept=&find=&search=&str_page=1",target="_blank",rel="noopener noreferrer")),
              p(class="help-block","물(N_WAT_C)에는 보리차·결명자차·옥수수차 등이 포함됩니다. 중복 가능한 차류·물 기록은 식품 수분과 모델 입력에서 제외했으며, 조리수도 미포함입니다."),
              p(class="help-block","회귀는 식품 수분과의 직접적인 중복을 줄이기 위해 총수분 대신 물 섭취량을 사용합니다.")),
            note="AI 미달은 하루 관측 섭취량의 기준 비교이며, 실제 수분 부족이나 탈수를 진단하지 않습니다."),
          d2_panel("1. 하루 물 섭취량 분포",d2_plot(ns("water_hist")),
            d2_insight("1. 노인의 <b>절반은 하루에 물을 5컵(1 L), 또는 그보다 덜</b> 마심."),
            d2_insight("2. 5컵, 10컵과 같은 어림수에 응답이 몰려있음. → 자기보고 설문의 한계를 인식하고, AI 기준(음식 포함 총수분)에 맞춰 음식으로 섭취하는 수분까지 고려함. 이를 통해 어림수 응답의 영향도 일부 완화됨.")),
          d2_panel("2. 성별 총수분 섭취량 분포",d2_plot(ns("total_hist"),"390px"),
            d2_insight("노인 수분 섭취 부족 실태 확인: 음식 수분까지 더해도 65세 이상 노인의 61.1%가 총수분 기준(AI)에 못 미침."),
            note="막대: 성별 내 비율(비가중) · 점선: 성별 AI 기준. 두 패널은 같은 축 범위이며, 5명 미만 구간은 제외합니다."),
          d2_panel("3. 성별·연령대별 AI 미달 비율",
            textOutput(ns("age_view_note")),d2_plot(ns("low_age")),
            d2_table(ns("age_table")),
            d2_insight("노인 안에서도 나이에 따라 미달 비율이 크게 다름. 65–69세는 충분섭취량(AI) 미달 비율이 약 절반(남 54%·여 47%)이지만, <b>80세 이상은 10명 중 8명(남 81%·여 80%)</b>이 미달임."),
            note="AI 미달 비율·평균 총수분은 영양조사 가중치를 적용했습니다."),
          d2_panel("EDA 결론",
                   d2_insight("<b>노인의 절반 이상(61.1%)이 총수분 기준에 못 미친다.</b> 이러한 경향은 노인 분포 안에서도 나이가 많을 수록 뚜렷해져서 <b>80세 이상 10명 중 8명은 충분섭취량 미달</b>로 나타나는데, <b>나이 변수가 음수량과 뚜렷한 연관</b>을 가지고 있음을 파악했다."))),
        tabPanel(title=step_tab_title("2","PCA"),value="d2_pca",
          d2_why("AI 미달 집단의 식이패턴은 어떻게 다른가?","PCA로 식품 변수를 요약합니다. Loading으로 축의 의미를 읽고, 집단별 평균 score를 비교합니다."),
          d2_panel("1. Scree plot: 주성분별 설명률",d2_plot(ns("scree"),"320px"),textOutput(ns("scree_note")),
            d2_insight("1. 앞쪽 PC 몇 개가 크게 설명하다 뚝 떨어지는 양상이 나타나지 않고, PC1은 0.8%, 20개를 합쳐도 8.7%로 저조함. → 노인의 식단이 <b>뚜렷한 공통된 패턴으로 나타나지 않고</b>, PC1–3은 식단 전체가 아닌 노인 식단 사이 '가장 두드러지는 차이 몇 가지'로 해석함."),
            note="설명률은 표준화된 전체 식품 변수의 분산 기준입니다. 물 섭취량의 예측 정확도를 뜻하지 않습니다."),
          d2_panel("2. PC별 주요 식품 loading",
            radioButtons(ns("pc"),"주성분",choices=paste0("PC",1:3),selected="PC1",inline=TRUE),
            d2_plot(ns("loading"),"430px"),
            d2_insight("PC1은 <b>양식 재료</b>(치즈·크림·파스타), PC2는 <b>한식 양념</b>(간장·마늘·고춧가루) vs 양식, PC3은 <b>해산물</b>(해삼·멍게·소라) 방향."),
            d2_insight("PC2는 먹은 식품 가짓수와 r = 0.63으로, <b>양념한 반찬을 여러 가지 먹을수록</b> 높음."),
            note="절댓값 상위 10개 식품. 부호는 PC 내 방향이며 물 섭취와의 관련 방향이 아닙니다. PC 구성·부호는 연도별로 달라집니다. 식품명·코드는 마우스를 올려 확인하세요."),
          d2_details("보조 해석 · 식품군 PCA loading heatmap",d2_plot(ns("group_heat"),"560px"),
            p(class="help-block","재료·음식을 식품군 수준으로 단순화한 별도의 PCA입니다. 위 고차원 PCA의 PC1–PC3와 같은 축이 아닙니다.")),
          d2_panel("3. AI 미달·이상 집단의 식이패턴 비교",
            p("집단 간 score 차이를 위 PC별 식품 loading과 함께 해석하세요."),
            d2_plot(ns("pc_groups"),"360px"),textOutput(ns("pc_group_note")),
            d2_insight("가장 크게 갈리는 축은 <b>PC2</b>(미달 −0.21 vs 이상 +0.32 SD). 수분이 부족한 노인은 한식 반찬도, 양식도 덜 먹는 <b>'간단한 식사'</b> 쪽에 있음."),
            note="Score는 해당 연도 전체 표본의 표준편차(SD) 단위이며, 0은 전체 평균입니다. 집단 평균은 비가중·성별·나이 미보정이며 유의성 검정은 하지 않았습니다. 연도 간 직접 비교는 불가합니다."),
          p(class="help-block",strong("해석 주의: "),"총수분과 식이 변수는 식품 수분 정보를 공유합니다. Score 차이는 집단의 기술적 특성이며, 원인이나 분류 성능을 뜻하지 않습니다."),
          d2_details("보조 확인 · 식이패턴과 물 섭취량의 상관",
            uiOutput(ns("cor_note")),
            d2_table(ns("cor_table")),textOutput(ns("item_cor")),
            p(class="help-block","Pearson r은 −1~1이며, 0에 가까울수록 선형 관련성이 작습니다. 섭취 식품 변수 수는 섭취량이 0보다 큰 재료·음식 변수 수로, 실제 반찬 가짓수와 다릅니다. 상관은 인과관계를 뜻하지 않습니다.")),
          d2_panel("PCA 결론",
                   d2_insight("노인의 식단은 몇 개 유형으로 요약되지 않을 만큼 다양하지만, 수분이 부족한 노인은 <b>반찬 가짓수가 적은 '간단한 식사'</b> 쪽에 있음 (PC2: 미달 −0.21 vs 이상 +0.32 SD)."),
                   d2_insight("→ 그렇다면 노인의 식단을 통해 <b>물을 얼마나 마시는지</b>도 알 수 있을까? 음식 수분을 뺀 <b>마시는 물</b>로 다음 탭에서 확인함."))),
        tabPanel(title=step_tab_title("3","보조 회귀"),value="d2_models",
          d2_why("식단으로 마시는 물의 양을 설명할 수 있을까?","음식 수분을 뺀 마시는 물(컵)을 식품 변수 약 2,200개로 예측합니다. 변수가 사람보다 많아(p > n) 일반 회귀 대신 PCR·Ridge·LASSO·Elastic net을 10-fold CV로 비교합니다."),
          p(class="help-block",strong("분석 범위: "),"물 섭취량 예측을 위한 보조 분석입니다. AI 미달 집단의 특성이나 분류 정확도를 평가하지 않습니다."),
          d2_panel("1. PCR: PC 개수별 CV MSE",d2_plot(ns("pcr")),
            d2_insight("PC 39개일 때 오차가 가장 작지만(7.52), 모든 사람을 평균으로 찍는 것(7.78)보다 <b>겨우 0.26 낮음</b>. 이는 한 스푼의 물 양 정도로, 식이패턴으로만 음수량을 파악하기 어려움을 시사함."),
            note="점선은 CV MSE가 가장 작은 PC 개수입니다. MSE가 작을수록 예측 오차가 작습니다."),
          d2_panel("2. 모델별 CV MSE 비교",d2_table(ns("cv_table")),textOutput(ns("cv_note")),
            d2_insight("식품 변수를 다 써도 최고 모델(PCR)이 평균 예측 대비 <b>3.4% 개선</b>에 그침. 성별·나이 2개만 쓴 모델(2.7%)과 비슷한 수준 → <b>식단으로는 마시는 물이 거의 설명되지 않음</b>."),
            note="Null: 평균 예측 · Demographics: 성별·나이 기준선. 식이 모델은 성별·나이를 포함하지 않아 식이 정보의 추가 기여는 평가할 수 없습니다. MSE 단위는 컵²이며, 같은 CV로 튜닝·비교한 탐색 결과입니다."),
          d2_panel("3. 모델이 남긴 식품·음식",
            d2_details("모델·표시 개수 변경 (기본: LASSO)",
              d2_row(selectInput(ns("model"),"모델",choices=c("LASSO","Elastic net")),
                conditionalPanel("output.food_count > 0",ns=ns,
                  sliderInput(ns("food_n"),"표시할 최대 식품 수",min=5,max=30,value=20,step=5)))),
            textOutput(ns("selection_note")),
            p(class="help-block",textOutput(ns("one_se_note"),inline=TRUE)),
            d2_insight("최소 오차 기준으로는 17개 식품이 남지만, 조금 더 엄격한 <b>1-SE 기준에서는 0개</b> → 물 섭취와 뚜렷하게 연결된 식품은 없음."),
            uiOutput(ns("food_result"))),
          d2_panel("회귀 결론",
              d2_insight("식단을 다 써도 마시는 물은 거의 설명되지 않음(최고 3.4% 개선, 예측 오차 약 10 mL 감소). <b>마시는 물은 식단과 따로 움직임.</b>"),
              d2_insight("→ 그나마 2024년에 보인 약한 관계도 우연일 수 있음. <b>다른 해에도 반복되는지</b> 다음 탭에서 확인함."))),
        tabPanel(title=step_tab_title("4","3개년 검증"),value="d2_validation",
          d2_why("2024년 결과는 다른 해에도 반복될까?","2022·2023년에도 같은 분석을 따로 반복해, 모델 성능 → 선택된 식품 → PC 방향이 해마다 일관된지 확인합니다."),
          d2_panel("1. 연도별 모델 개선율",d2_plot(ns("stability_cv"),"380px"),
            d2_insight("식단 모델의 개선율은 해마다 오락가락하고, 2022·2023년에는 평균 예측보다 못한 경우(음수)도 있음. → <b>'식단으로 마시는 물을 거의 못 맞힌다'는 결과는 3년 내내 같음</b>."),
            note="평균 예측 대비 CV MSE 개선율입니다. 양수는 개선, 음수는 악화이며 모델의 우열이 해마다 반복되는지 살펴봅니다."),
          d2_panel("2. LASSO 선택 식품의 안정성",textOutput(ns("stability_note")),d2_table(ns("stable_table")),
            d2_insight("LASSO가 고른 식품 33개 중 <b>28개가 한 해에만</b> 선택됐고, 3년 모두 선택된 건 마늘 하나. → 특정 식품이 물 섭취와 관련 있다고 말하기 어려움."),
            note="최소 CV 오차 기준으로 2개 연도 이상 선택된 식품입니다. 후보연도수는 해당 식품이 실제 분석 변수에 포함된 연도 수입니다."),
          d2_panel("3. 식품군별 물 섭취량과의 관련성",d2_plot(ns("group_fit"),"700px"),
            d2_insight("식품군 단위로는 채소류·난류·종실류(+), <b>음료류(−)</b>가 3년 내내 같은 방향. 음료가 물을 대신할 가능성은 <b>단서</b> 수준임(다중비교 보정 전)."),
            note="성별·나이와 모든 식품군을 함께 포함한 비가중 OLS 계수 및 탐색적 95% 신뢰구간입니다. 복합표본·다중비교 보정은 적용하지 않았습니다."),
          d2_panel("검증 결론",
              d2_insight("식단으로 마시는 물을 설명하기 어렵다는 결론은 <b>3개년 모두 반복</b>됨. 반면 개별 식품의 선택은 해마다 바뀌어 믿기 어려운 것을 확인함."))),
        tabPanel(title=step_tab_title("5","결론"),value="d2_conclusion",
            d2_why("수분 섭취가 적은 노인은 어떤 특성으로 구분할 수 있는가?","앞의 네 단계를 정리합니다."),
          uiOutput(ns("conclusion")),
          d2_panel("최종 결론",
            d2_insight("수분 섭취가 적은 노인은 <b>나이</b>로 가장 뚜렷하게 구분됨(80세 이상 10명 중 8명 미달). 식생활로 보면 반찬 가짓수가 적은 간단한 식사 쪽에 있지만, <b>마시는 물의 양은 식단으로 거의 설명되지 않음</b>. → 고령 노인의 물 섭취는 식사와 별개로 확인해야 함.")),
          d2_panel("제언",tags$ul(
            tags$li(strong("고령층 우선: "),"75세 이상, 특히 80세 이상의 수분 섭취 확인·안내를 우선합니다."),
            tags$li(strong("섭취 습관 확인: "),"간단히 식사하는 노인의 물 섭취도 살펴봅니다. 반찬 수 증가의 효과는 확인되지 않았습니다."),
            tags$li(strong("물·음료 구분: "),"음료도 수분에 기여하므로 각각 확인합니다. 물과 음료의 대체 효과는 단정할 수 없습니다."))),
          d2_details("분석의 한계와 해석 범위",tags$ul(
            tags$li("24RC 하루 기록과 자기보고 물은 장기적인 평소 섭취를 완전히 반영하지 않습니다."),
            tags$li("횡단면 자료이므로 인과관계를 판단할 수 없습니다. AI 미달은 실제 부족·탈수 유병률이 아닙니다."),
            tags$li("물과 겹칠 수 있는 차류를 제외하고 조리수도 포함하지 않아 총수분은 과소 추정될 수 있습니다."),
            tags$li("고차원 모델은 비가중 탐색 분석이며 CV 튜닝과 평가가 분리되지 않았습니다."),
            tags$li("희귀 식품, 재료·음식의 중복 표현, 복합표본 및 미측정 교란변수에 유의해야 합니다.")),
            p(class="help-block","자료: 국민건강영양조사 KNHANES 2022–2024, 65세 이상. 총수분 AI 기준: 2020 한국인 영양소 섭취기준. 상세 출처는 데이터·EDA의 정제 상세에 있습니다.")))
      )
    )
  )
}

# 그래프 공통 레이아웃 (여백·라벨 유지, 폰트·배경·격자색을 앱 디자인에 맞춤)
d2_layout <- function(p,x="",y="",percent=FALSE,legend=TRUE,left=65,bottom=65) {
  axis_style <- list(automargin=TRUE,fixedrange=TRUE,gridcolor="#E6EEE9",zerolinecolor="#C9D6CE",linecolor="#C9D6CE",
                     tickfont=list(color="#3F5148"))
  p |> layout(showlegend=legend,dragmode=FALSE,
    font=list(family=D2_FONT,color="#3F5148",size=12),
    paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)",
    hoverlabel=list(bgcolor="#00462A",bordercolor="#00462A",font=list(family=D2_FONT,color="#FFFFFF")),
    margin=list(l=left,r=22,t=12,b=bottom),
    xaxis=c(list(title=x),axis_style),
    yaxis=c(list(title=y,tickformat=if(percent) ".0%" else NULL),axis_style),
    legend=list(orientation="h",x=0,y=-.22)) |>
    config(displayModeBar=FALSE,scrollZoom=FALSE,doubleClick=FALSE,responsive=TRUE)
}
d2_empty <- function(message) { plot_ly() |> layout(xaxis=list(visible=FALSE),yaxis=list(visible=FALSE),annotations=list(list(text=message,x=.5,y=.5,xref="paper",yref="paper",showarrow=FALSE))) |> config(displayModeBar=FALSE) }
d2_pct <- function(x) ifelse(is.finite(x),sprintf("%.1f%%",100*x),"—")
d2_num <- function(x,digits=0) ifelse(is.finite(x),formatC(x,format="f",digits=digits,big.mark=","),"—")
# Scores in the cache are divided by the full-year PC standard deviation.
# These are descriptive group means, not adjusted effects or classification scores.
d2_pc_group_text <- function(d,pc,year) {
  pair <- d[d$pc==pc,]
  low <- pair[pair$group=="AI 미달",]
  above <- pair[pair$group=="AI 이상",]
  if(nrow(low)!=1L || nrow(above)!=1L) return("해당 PC의 집단 비교 자료가 없습니다.")
  paste0(year,"년 ",pc,": AI 미달 ",d2_num(low$mean_score,2)," SD (n=",d2_num(low$n),
    "), AI 이상 ",d2_num(above$mean_score,2)," SD (n=",d2_num(above$n),
    "). 평균 차이(미달 − 이상)는 ",sprintf("%+.2f",low$mean_score-above$mean_score)," SD입니다.")
}

# Each reactive reads small aggregate tables. No SAS, PCA, glmnet or CV in server.
data2Server <- function(id,cache) {
  moduleServer(id,function(input,output,session) {
    available <- reactive({shiny::validate(shiny::need(!is.null(cache),"data2_cache.rds가 없습니다. prepare_data2.R을 먼저 실행하세요.")); cache})
    output$status <- renderUI({
      if(is.null(cache)) return(div(class="d2-alert",strong("분석 캐시(data2_cache.rds)를 불러오지 못했습니다. "),
        if(!is.null(d2_cache_error)) d2_cache_error else "app.R과 같은 폴더에 data2_cache.rds가 있는지 확인하고, 없다면 prepare_data2.R로 만든 뒤 앱을 다시 실행하세요."))
      if(!isTRUE(cache$water_reviewed) || !identical(cache$water_review$method,"exclude_water_like_records_v1")) return(div(class="d2-alert","수분 계산 기준을 적용하기 전의 캐시입니다. prepare_data2.R을 실행한 뒤 앱을 다시 시작하세요."))
      NULL
    })
    stats_all <- reactive(available()$eda$stats |> filter(period=="All"))
    old_rate <- reactive({d<-available()$eda$age5 |> filter(period=="All",age_band=="80+"); paste(paste(d$sex_lab,d2_pct(d$low_rate)),collapse=" / ")})
    ann <- function(yr) available()$annual[[as.character(yr)]]
    insights <- reactive({
      c <- available(); st <- stats_all(); cv <- c$cv_all |> filter(!model %in% c("Null","Demographics")); stab <- c$stability
      gf <- c$group_fit |> group_by(name) |> summarise(n_years=n_distinct(year),same=all(is.finite(estimate)) && n_distinct(sign(estimate))==1,sign=sign(first(estimate)),sig=sum(p_value<.05,na.rm=TRUE),.groups="drop") |> filter(n_years==length(c$years),same,sig>=2)
      pos <- paste(gf$name[gf$sign>0],collapse=", "); neg <- paste(gf$name[gf$sign<0],collapse=", ")
      list(a=paste0("3개년 표본의 AI 미달 가중 비율은 ",d2_pct(st$low_rate),"이며 80세 이상에서는 ",old_rate(),"입니다."),
           b=paste0("식이 변수 모델의 평균 기준선 대비 CV MSE 개선율은 연도·모델에 따라 ",d2_pct(min(cv$improve))," ~ ",d2_pct(max(cv$improve)),"입니다."),
           c=paste0("LASSO 선택 식품 ",nrow(stab),"개 중 ",sum(stab$n_years==1),"개는 한 해에만 선택됐습니다."),
           d=paste0("3개년 방향 일치 및 2개년 이상 명목 p<0.05인 식품군: 양(+) ",if(nzchar(pos)) pos else "없음"," / 음(−) ",if(nzchar(neg)) neg else "없음","."))
    })
    output$conclusion <- renderUI({
      c <- available(); i <- insights()
      years <- sort(c$years); latest <- as.character(max(years))
      age <- c$eda$age5 |> filter(period=="All")
      youngest <- age |> filter(age_band=="65–69") |> select(sex_lab,younger_mean=mean_total,younger_low=low_rate)
      oldest <- age |> filter(age_band=="80+") |> left_join(youngest,by="sex_lab")
      age_rates <- paste(vapply(c("남성","여성"),function(sex) {
        d <- age |> filter(as.character(sex_lab)==sex) |> arrange(match(as.character(age_band),D2_AGE))
        paste0(sex," ",paste(d2_pct(d$low_rate),collapse=" → "))
      },character(1)),collapse=" / ")
      age_gap <- paste(paste0(oldest$sex_lab," ",d2_num(oldest$younger_mean-oldest$mean_total)," mL"),collapse=" / ")
      demo <- c$annual[[latest]]$demo_coef
      pcr <- c$cv_all |> filter(model=="PCR") |> arrange(year)
      pcr_results <- paste(paste0(pcr$year,"년 ",sprintf("%+.1f%%",100*pcr$improve)),collapse=", ")
      demographic_wins <- c$cv_all |> filter(model!="Null") |> group_by(year) |>
        summarise(demo_mse=mse[model=="Demographics"],best_diet_mse=min(mse[model!="Demographics"]),.groups="drop") |>
        filter(demo_mse<best_diet_mse) |>
        pull(year)
      baseline_note <- if(length(demographic_wins))
        paste0(paste(demographic_wins,collapse="·"),"년에는 성별·나이 기준선이 모든 식이 모델보다 오차가 작았습니다. 예측력 비교이며 인과적 영향력의 순위는 아닙니다.") else
        "모델별 예측 오차 비교는 요인의 인과적 영향력 순위를 뜻하지 않습니다."
      conservative <- c$selection_all |> filter(rule=="lambda.1se")
      conservative_note <- if(nrow(conservative)>0 && all(conservative$n==0))
        "보수적인 1-SE 기준에서는 모든 연도의 LASSO·Elastic net이 식품을 하나도 선택하지 않았습니다." else
        "선택 식품 수는 규제 강도에 따라 달라집니다. 최소 오차·1-SE 기준을 함께 확인하세요."
      groups <- c$group_fit |> group_by(name) |>
        summarise(n_years=n_distinct(year),positive=all(is.finite(estimate) & estimate>0),
          sig_years=paste(year[is.finite(p_value) & p_value<.05],collapse="·"),sig=sum(p_value<.05,na.rm=TRUE),.groups="drop") |>
        filter(n_years==length(years),positive,sig>=2)
      positive_note <- if(nrow(groups)) paste0(
        paste(groups$name,collapse="·"),
        ": 3개년 모두 물 섭취량과 양의 관련(성별·나이·다른 식품군 보정). 명목 p<0.05: ",
        paste(paste0(groups$name," ",groups$sig_years,"년"),collapse=", "),
        ". 다중비교 미보정 탐색 결과입니다.") else
        "3개년 모두 양의 방향이고 2개년 이상 명목 p<0.05인 식품군은 없었습니다."
      stable <- c$stability |> filter(n_years>=2,same_sign)
      stable_note <- paste0("개별 식품에서는 ",paste(paste0(stable$name," (",stable$n_years,"개년, ",
        ifelse(stable$mean_coef>0,"+","−"),")"),collapse=", "),
        "가 반복 선택됐습니다. 식품군 회귀와 개별 식품 LASSO는 서로 다른 분석입니다.")
      beverage <- c$group_fit |> filter(name=="음료류") |> arrange(year)
      beverage_note <- if(nrow(beverage)==length(years) && all(beverage$estimate<0)) paste0(
        "음료류는 3개년 모두 음의 방향이지만, 명목 p<0.05인 연도는 ",
        if(any(beverage$p_value<.05)) paste0(paste(beverage$year[beverage$p_value<.05],collapse="·"),"년") else "없음",
        "입니다. 실제 대체 효과가 확인된 것은 아닙니다.") else
        "음료류의 관련 방향과 불확실성은 연도별 결과에서 함께 확인해야 합니다."
      pc2 <- c$annual[[latest]]$cor |> filter(pc=="PC2")
      diversity_note <- paste0(latest,"년 비영 식품 변수 수와의 상관: PC2 r=",d2_num(pc2$items,2),
        ", 물 섭취량 r=",d2_num(c$annual[[latest]]$item_water_cor,2),
        ". 재료·음식을 함께 센 값이므로 실제 반찬 가짓수나 '한식 식사'를 뜻하지 않습니다.")
      group_note <- d2_pc_group_text(c$annual[[latest]]$pc_groups,"PC2",latest)
      tagList(
        d2_panel("1. 고령층일수록 AI 미달 비율이 높다",
          tags$ul(
            tags$li(strong("AI 미달 비율(가중): "),"65세 이상 전체 ",strong(d2_pct(stats_all()$low_rate))," · 80세 이상 ",old_rate(),"."),
            tags$li(strong("총수분 격차: "),"80세 이상은 65–69세보다 하루 ",age_gap," 적습니다(성별 내 가중 평균).")),
          d2_details("세부 연령대·보정 결과",p("65–69 → 70–74 → 75–79 → 80+의 AI 미달 비율: ",age_rates),
            p(latest,"년 보정 LASSO: 나이 1세당 ",sprintf("%+.2f",demo["age"]),"컵/일 · 여성은 남성 대비 ",sprintf("%+.2f",demo["sex"]),"컵/일. 인과효과나 개인의 노화에 따른 변화는 아닙니다."))),
        d2_panel("2. AI 미달 집단의 식이 특성은 PCA로 비교한다",
          p(strong("집단 차이: "),group_note),
          p("해당 연도의 PC2 loading과 함께 읽으세요. 비가중·미보정 비교이며, 총수분과 식이 변수는 식품 수분 정보를 공유하므로 원인·분류 성능으로 해석하지 않습니다."),
          d2_details("식품 변수 수와 물 섭취량의 관계",p(diversity_note))),
        d2_panel("3. 보조 분석: 식이 정보의 예측력과 반복성을 함께 본다",
          tags$ul(
            tags$li(strong("PCR 개선율(평균 예측 대비): "),pcr_results,". 연도별로 일관되지 않습니다."),
            tags$li(strong("선택의 안정성: "),i$c)),
          p(class="help-block","전체 노인의 물 섭취량 예측 결과이며, AI 미달 여부에 대한 예측은 아닙니다."),
          d2_details("모델 비교 해석",p(baseline_note),p(conservative_note),
            p("식이 모델과 성별·나이 기준선은 별도 모델이므로 식이 정보의 추가 기여는 검증하지 않았습니다.")),
          d2_details("연도별로 반복되는 식품·식품군의 관련성",p(positive_note),p(beverage_note),p(stable_note)))
      )
    })

    output$sample_note <- renderText(paste0("3개년 EDA 표본: ",d2_num(stats_all()$n),"명 · 연도별 내역은 아래 정제 상세 참고."))
    output$water_note <- renderText({
      d <- available()$eda$stats |> filter(period=="All")
      paste0("선택 기간의 하루 물 섭취량 중앙값은 ",d2_num(d$median_cup,1),"컵 (",d2_num(d$median_cup*200)," mL)입니다.")
    })
    cor_data <- reactive({
      req("2024")
      ann("2024")$cor |>
        filter(pc %in% paste0("PC",1:3)) |>
        arrange(match(pc,paste0("PC",1:3)))
    })
    output$cor_note <- renderUI({
      d <- cor_data() |> filter(is.finite(water))
      if(!nrow(d)) return(p("상관계수를 계산할 수 있는 자료가 없습니다."))
      strongest <- d[which.max(abs(d$water)),]
      takeaway <- if(max(abs(d$water))<.2)
        "표시한 PC와 물 섭취량의 선형 관련성은 작습니다." else
        "표시한 PC 중 물 섭취량과 가장 큰 상관을 보이는 축을 확인하세요."
      p(strong(takeaway)," ","2024","년 절댓값이 가장 큰 상관: ",
        strongest$pc,"의 r = ",sprintf("%.3f",strongest$water),".")
    })
    output$cor_table <- renderTable({
      cor_data() |>
        transmute(주성분=pc,`물 섭취량과의 r`=round(water,3),`섭취 식품 변수 수와의 r`=round(items,3))
    },striped=TRUE,spacing="s",digits=3)
    output$stability_note <- renderText({
      d <- available()$stability |> count(n_years,name="n") |> complete(n_years=1:3,fill=list(n=0))
      paste0("선택된 연도 수별 식품: ",paste(paste0(d$n_years,"개년 ",d$n,"개"),collapse=" / "),". 대부분의 식품이 한 해에만 선택되는지 확인합니다.")
    })
    output$dim_table <- renderTable({available()$dims |> transmute(연도=year,개인=n,재료=ingredients,음식=dishes,p=p,`p/n`=round(p/n,2),`0 비율`=d2_pct(sparsity),`p > n`=ifelse(p_gt_n,"Yes","No"))},striped=TRUE,spacing="xs")
    output$age_view_note <- renderText({
      req("All","age5")
      period_label <- if("All"=="All") "2022–2024 통합" else paste0("All","년")
      groups <- if("age5"=="age5") D2_AGE else c("65–74","75+")
      paste0(period_label," · ",length(groups),"개 연령대: ",paste(groups,collapse=" / "))
    })
    period_data <- reactive({available()$eda[["age5"]] |> filter(period=="All") |> mutate(age_band=factor(age_band,levels=if("age5"=="age5") D2_AGE else c("65–74","75+")))})
    output$water_hist <- renderPlotly({d<-available()$eda$water_hist |> filter(period=="All");m<-available()$eda$stats |> filter(period=="All") |> pull(median_cup);shiny::validate(shiny::need(nrow(d)>0,"표시할 자료 없음"));plot_ly(d,x=~bin,y=~n,type="bar",marker=list(color=D2_BLUE),hovertemplate="%{x} 컵<br>n=%{y}<extra></extra>") |> d2_layout("물 (컵/day)","표본 수",legend=FALSE) |> layout(shapes=list(list(type="line",x0=m,x1=m,y0=0,y1=1,yref="paper",line=list(color=D2_ORANGE,dash="dash"))))})
    output$total_hist <- renderPlotly({
      d <- available()$eda$total_hist |> filter(period=="All")
      # Denominators include everyone in each sex, including suppressed bins.
      totals <- available()$eda$trend |>
        filter("All"=="All" | as.character(year)=="All") |>
        group_by(sex_lab) |> summarise(total_n=sum(n),.groups="drop")
      d <- d |> left_join(totals,by="sex_lab") |> mutate(proportion=n/total_n)
      shiny::validate(shiny::need(nrow(d)>0 && all(is.finite(d$proportion)),"표시할 자료 없음"))
      sexes <- c("남성","여성"); thresholds <- c(2100,1800)
      colors <- c(D2_BLUE,D2_GREEN)
      x_range <- c(0,max(d$bin+100,thresholds))
      y_range <- c(0,max(d$proportion)*1.15)
      panels <- lapply(seq_along(sexes),function(i) {
        q <- d |> filter(sex_lab==sexes[i])
        plot_ly(q) |> add_bars(x=~bin,y=~proportion,width=200,
          marker=list(color=colors[i]),name=sexes[i],
          text=~paste0(bin-100,"–",bin+100," mL 미만<br>",n,"명 / ",total_n,"명"),
          hovertemplate="%{text}<br>성별 내 비율: %{y:.1%}<extra></extra>") |>
          add_trace(x=rep(thresholds[i],2),y=y_range,type="scatter",mode="lines",inherit=FALSE,
            line=list(color=colors[i],dash="dash",width=2),hoverinfo="skip",showlegend=FALSE)
      })
      subplot(panels,nrows=1,shareY=TRUE,margin=.06) |>
        d2_layout("총수분 (mL/day)","성별 내 표본 비율",percent=TRUE,legend=FALSE,left=65,bottom=65) |>
        layout(xaxis=list(range=x_range),
          xaxis2=list(title="총수분 (mL/day)",range=x_range,automargin=TRUE,fixedrange=TRUE),
          yaxis=list(range=y_range,tickformat=".0%"),bargap=0,
          margin=list(t=65),
          annotations=c(
            lapply(seq_along(sexes),function(i) list(x=c(.22,.78)[i],y=1.16,xref="paper",yref="paper",
              text=paste0(sexes[i]," (n=",d2_num(totals$total_n[match(sexes[i],totals$sex_lab)]),")"),
              showarrow=FALSE)),
            lapply(seq_along(sexes),function(i) list(x=thresholds[i],y=1,xref=if(i==1) "x" else "x2",yref="paper",
              text=paste0("AI ",format(thresholds[i],big.mark=",")," mL"),
              showarrow=FALSE,yanchor="bottom",yshift=5))))
    })
    age_bar <- function(metric,ylabel,pct=FALSE) {
      d<-period_data();d$value<-d[[metric]]
      plot_ly(d,x=~age_band,y=~value,color=~sex_lab,colors=c(D2_BLUE,D2_GREEN),type="bar",text=~paste0("n=",n),hoverinfo="x+y+text+name") |> d2_layout("연령대",ylabel,percent=pct) |> layout(barmode="group",yaxis=list(rangemode="tozero",range=if(pct)c(0,1)else NULL,tickformat=if(pct)".0%"else NULL))
    }
    output$low_age <- renderPlotly(age_bar("low_rate","AI 미달 비율",TRUE))
    output$age_table <- renderTable({
      period_data() |>
        transmute(성별=sex_lab, 연령대=age_band, 표본=n,
                  `평균 총수분(mL)`=round(mean_total),
                  `AI 미달`=ifelse(as.character(age_band) %in% D2_AGE[c(1,4)],
                                 paste0("<span style='background:#FFE58A; padding:2px 6px; border-radius:4px; font-weight:700;'>",
                                        d2_pct(low_rate), "</span>"),
                                 d2_pct(low_rate)))
    }, striped=TRUE, spacing="xs", sanitize.text.function=function(x) x)
    output$scree_note <- renderText({
      d <- ann("2024")$scree |> arrange(pc)
      paste0("2024","년: PC1은 ",d2_pct(d$variance[d$pc==1]),
        ", PC1–PC2는 합계 ",d2_pct(d$cumulative[d$pc==2]),
        ", 표시한 PC ",max(d$pc),"개는 합계 ",d2_pct(tail(d$cumulative,1)),
        "의 식품 섭취 변동을 설명합니다.")
    })
    output$scree <- renderPlotly({
      d <- ann("2024")$scree |> arrange(pc)
      plot_ly(d,x=~pc,y=~variance,type="scatter",mode="lines+markers",line=list(color=D2_GREEN),
        hovertemplate="PC%{x}<br>개별 설명률: %{y:.2%}<extra></extra>") |>
        d2_layout("주성분 (PC)","개별 설명률",legend=FALSE) |>
        layout(xaxis=list(tickmode="array",tickvals=d$pc),
          yaxis=list(range=c(0,max(d$variance)*1.15),tickformat=".1%"))
    })
    output$loading <- renderPlotly({
      d <- ann("2024")$loading |> filter(pc==input$pc) |>
        slice_max(abs(loading),n=10,with_ties=FALSE) |> arrange(loading)
      # Use feature codes as positions: different foods may share a display name.
      labels <- ifelse(nchar(d$name)>23,paste0(substr(d$name,1,22),"…"),d$name)
      plot_ly(d,x=~loading,y=~factor(var,levels=var),type="bar",orientation="h",
        marker=list(color=ifelse(d$loading<0,D2_ORANGE,D2_GREEN)),
        text=~paste0(name,"<br>코드: ",var),textposition="none",
        hovertemplate="%{text}<br>Loading: %{x:.3f}<extra></extra>") |>
        d2_layout("PC 구성 가중치 (loading)","",legend=FALSE,left=175) |>
        layout(yaxis=list(tickmode="array",tickvals=d$var,ticktext=labels),
          xaxis=list(zeroline=TRUE),title=list(text=input$pc),margin=list(t=40))
    })
    pc_group_data <- reactive({
      req("2024")
      d <- ann("2024")$pc_groups
      shiny::validate(shiny::need(!is.null(d) && nrow(d)>0,"집단 비교 자료가 없습니다. 분석 캐시를 다시 생성하세요."))
      d |> mutate(pc=factor(pc,levels=paste0("PC",1:3)),
                  group=factor(group,levels=c("AI 미달","AI 이상")))
    })
    output$pc_groups <- renderPlotly({
      d <- pc_group_data()
      limit <- max(.5,max(abs(d$mean_score))*1.25)
      plot_ly(d,x=~pc,y=~mean_score,color=~group,colors=c(D2_ORANGE,D2_BLUE),
        type="bar",text=~paste0(group," · ",pc,"<br>n=",format(n,big.mark=",")),textposition="none",
        hovertemplate="%{text}<br>평균 score: %{y:.3f} SD<extra></extra>") |>
        d2_layout("주성분","집단 평균 score (SD)") |>
        layout(barmode="group",yaxis=list(range=c(-limit,limit),zeroline=TRUE,
          zerolinecolor="#888888",tickformat=".2f"))
    })
    output$pc_group_note <- renderText({
      req(input$pc)
      d2_pc_group_text(pc_group_data(),input$pc,"2024")
    })
    output$item_cor <- renderText(paste0("섭취 식품 변수 수와 물 섭취량의 상관: r = ",sprintf("%.3f",ann("2024")$item_water_cor),"."))
    output$group_heat <- renderPlotly({a<-ann("2024");d<-a$group_load |> select(name,pc,loading) |> pivot_wider(names_from=pc,values_from=loading);z<-as.matrix(d[,c("PC1","PC2","PC3")]);labs<-paste0(a$group_var$pc," (",d2_pct(a$group_var$variance),")");plot_ly(x=labs,y=d$name,z=z,type="heatmap",zmid=0,colorscale=list(c(0,D2_ORANGE),c(.5,"#F7F4EC"),c(1,D2_GREEN)),zmin=-max(abs(z)),zmax=max(abs(z)),hovertemplate="%{y}<br>%{x}<br>loading=%{z:.3f}<extra></extra>") |> d2_layout("","",legend=FALSE,left=115)})
    output$pcr <- renderPlotly({d<-ann("2024")$pcr_path;m<-d$m[which.min(d$mse)];plot_ly(d,x=~m,y=~mse,type="scatter",mode="lines+markers",line=list(color=D2_GREEN)) |> d2_layout("PC 개수","CV MSE (컵²)",legend=FALSE) |> layout(shapes=list(list(type="line",x0=m,x1=m,y0=0,y1=1,yref="paper",line=list(color=D2_ORANGE,dash="dash"))))})
    output$cv_table <- renderTable({ann("2024")$cv |> transmute(모델=model,`CV MSE`=round(mse,3),`사용 변수/PC 수`=n_vars,`Null 대비 개선`=d2_pct(improve))},striped=TRUE,spacing="xs")
    output$cv_note <- renderText({d<-ann("2024")$cv |> filter(!model%in%c("Null","Demographics"));b<-d[which.min(d$mse),];paste0("식이 모델 중 최소 CV MSE: ",b$model," · 평균 기준선 대비 개선율 ",d2_pct(b$improve),". 예측력 비교이며 식품·식이패턴의 인과적 중요도를 뜻하지 않습니다.")})
    food_sel <- reactive({
      req("2024",input$model)
      ann("2024")$selected |> filter(model==input$model,rule=="lambda.min") |> arrange(desc(abs(coef)))
    })
    output$food_count <- renderText(nrow(food_sel()))
    outputOptions(output,"food_count",suspendWhenHidden=FALSE)
    output$selection_note <- renderText(paste0(input$model," · 최소 CV 오차 기준 · 모델에 남은 식품: ",nrow(food_sel()),"개 (계수가 0이 아닌 식품)"))
    output$one_se_note <- renderText({
      d <- available()$selection_all |> filter(rule=="lambda.1se",model %in% c("LASSO","Elastic net"))
      if(nrow(d)>0 && all(d$n==0))
        paste0("더 보수적인 1-SE 기준에서는 ",n_distinct(d$year),"개 연도 모두 두 모델에서 남은 식품이 없었습니다.") else {
          req("2024",input$model)
          current <- d |> filter(as.character(year)=="2024",model==input$model)
          if(nrow(current)==1L) paste0("더 보수적인 1-SE 기준에서 이 연도·모델에 남은 식품: ",current$n,"개.")
          else "이 연도·모델의 1-SE 결과가 없습니다."
        }
    })
    output$food_result <- renderUI({
      if(!nrow(food_sel())) return(tagList(
        p(strong("이 모델에 남은 식품이 없습니다.")),
        p(class="help-block","최소 CV 오차 기준에서도 모든 식품 계수가 0입니다. 식품과 물 섭취량이 무관하다는 뜻은 아닙니다.")))
      tagList(
        d2_plot(session$ns("food_coef"),"600px"),
        d2_details("모델에 남은 식품의 코드·계수 보기",d2_table(session$ns("food_table"))),
        p(class="help-block","계수 +/−는 물 섭취량과의 관련 방향이며, AI 미달 위험을 뜻하지 않습니다. 성별·나이 미보정, 단위는 log1p(섭취 g) 1단위당 컵입니다. 희귀·상관 식품의 선택은 불안정할 수 있습니다."))
    })
    output$food_coef <- renderPlotly({req(input$food_n);d<-head(food_sel(),input$food_n);req(nrow(d)>0);d<-arrange(d,coef);d$name<-make.unique(d$name);plot_ly(d,x=~coef,y=~factor(name,levels=name),type="bar",orientation="h",marker=list(color=ifelse(d$coef<0,D2_ORANGE,D2_GREEN))) |> d2_layout("회귀계수 (컵)","",legend=FALSE,left=150)})
    output$food_table <- renderTable({head(food_sel(),input$food_n) |> transmute(코드=var,식품=name,계수=round(coef,4),식품군=ifelse(is.na(fgrp),"—",fgrp))},striped=TRUE,spacing="xs")
    output$stability_cv <- renderPlotly({d<-available()$cv_all |> filter(model!="Null");plot_ly(d,x=~model,y=~improve,color=~factor(year),colors=c(D2_ORANGE,D2_BLUE,D2_GREEN),type="bar") |> d2_layout("","평균 대비 개선율",percent=TRUE,bottom=95) |> layout(barmode="group")})
    output$stable_table <- renderTable({available()$stability |> filter(n_years>=2) |> transmute(식품=name,선택연도=years,후보연도수=eligible_years,방향일치=ifelse(same_sign,"Yes","No"),평균계수=round(mean_coef,4))},striped=TRUE,spacing="xs")
    output$group_fit <- renderPlotly({d<-available()$group_fit;lev<-d |> group_by(name) |> summarise(m=mean(estimate),.groups="drop") |> arrange(m) |> pull(name);d$name<-factor(d$name,levels=lev);p<-plot_ly();for(i in seq_along(sort(unique(d$year)))) {yr<-sort(unique(d$year))[i];q<-d |> filter(year==yr);p<-add_trace(p,data=q,x=~estimate,y=as.numeric(q$name)+(i-2)*.22,type="scatter",mode="markers",name=as.character(yr),marker=list(color=c(D2_ORANGE,D2_BLUE,D2_GREEN)[i],size=7),error_x=list(type="data",symmetric=FALSE,array=q$hi-q$estimate,arrayminus=q$estimate-q$lo,visible=TRUE),text=~as.character(name),hoverinfo="text+x+name")};p |> d2_layout("회귀계수 (컵)","",left=115) |> layout(yaxis=list(tickmode="array",tickvals=seq_along(lev),ticktext=lev),shapes=list(list(type="line",x0=0,x1=0,y0=0,y1=1,yref="paper",line=list(color="#7f7f7f",dash="dash"))))})
  })
}

# ------------------------------------------------------------------------------
# 0-3. PCA 모듈 (신발 이미지: 픽셀 PCA vs 에지 PCA)
#  - app.R과 같은 폴더에 data/ (pca.rds, images.rds, edge.rds, perf.rds), selfcheck/ (+ labels.csv),
#    our_shoes/ (+ our_shoes_meta.csv)가 있어야 합니다.
# ------------------------------------------------------------------------------
# 시리즈 구분 색 (이화그린 UI에 맞춰 조정)
PCA_PIX <- "#2F6F94"; PCA_EDGE <- "#D2691E"
PCA_CAT <- c("#00462A", "#D2691E", "#2F6F94", "#8E5BA8")   # Boots, Sandals, Shoes, Slippers
HOG_CELL <- 8      # 사진을 8x8 칸으로 나눔
HOG_BINS <- 12     # 칸마다 윤곽 방향 12개
hog_cell_id <- local({
  rr <- rep(1:64, times = 64); cc <- rep(1:64, each = 64)   # matrix 열 우선 순서의 행/열 번호
  ((rr - 1) %/% HOG_CELL) * (64 %/% HOG_CELL) + (cc - 1) %/% HOG_CELL + 1
})

# 에지 특징: 윤곽이 칸마다 어느 방향으로 얼마나 센지 센 768개 숫자 (v: 4096 밝기값, 행 우선)
hog_features <- function(v) {
  m <- matrix(v, 64, 64, byrow = TRUE)
  gx <- gy <- matrix(0, 64, 64)
  gx[, 2:63] <- m[, 3:64] - m[, 1:62]                  # 가로 방향 밝기 변화
  gy[2:63, ] <- m[3:64, ] - m[1:62, ]                  # 세로 방향 밝기 변화
  mag <- sqrt(gx^2 + gy^2)                             # 변화의 세기
  bin <- pmin(floor((atan2(gy, gx) %% pi) / pi * HOG_BINS) + 1, HOG_BINS)  # 변화의 방향
  agg <- rowsum(as.vector(mag), (hog_cell_id - 1) * HOG_BINS + as.vector(bin))
  h <- numeric((64 %/% HOG_CELL)^2 * HOG_BINS)
  h[as.integer(rownames(agg))] <- agg[, 1]
  h <- sqrt(h)
  h / sqrt(sum(h^2) + 1e-9)
}

# 가까운 순서의 카테고리 중 가장 많은 것 (동점이면 더 가까운 쪽)
vote <- function(cats) {
  tab <- table(cats)
  best <- names(tab)[tab == max(tab)]
  cats[cats %in% best][1]
}

# magick 이미지 -> 밝기 행렬 [행, 열] (0~255). 카탈로그와 같은 방식(readPNG)으로 읽어 방향이 항상 같음
read_gray <- function(img) {
  tmp <- tempfile(fileext = ".png")
  image_write(img, tmp, format = "png")
  m <- readPNG(tmp)
  unlink(tmp)
  if (length(dim(m)) == 3) m <- m[, , 1]
  m * 255
}

# 사진 파일 -> 64x64 흑백 벡터 (4096개, 0~255, 행 우선)
# 흑백 -> 긴 쪽에 맞춰 여백(가장자리 색) 채워 정사각형 -> 64x64 -> 밝기 0~255로 늘리기
preprocess_photo <- function(path) {
  img <- image_read(path) |>
    image_background("white", flatten = TRUE) |>
    image_convert(colorspace = "gray") |>
    image_resize("512x512>")
  info <- image_info(img)
  s <- max(info$width, info$height)
  m0 <- read_gray(img)
  bg <- as.integer(round(median(c(m0[1, ], m0[nrow(m0), ], m0[, 1], m0[, ncol(m0)]))))
  img <- image_extent(img, paste0(s, "x", s), gravity = "center",
                      color = sprintf("#%02x%02x%02x", bg, bg, bg))
  m <- read_gray(image_resize(img, "64x64!"))
  r <- range(m)
  if (diff(r) > 0) m <- (m - r[1]) / diff(r) * 255
  as.vector(t(m))
}

show_shoe <- function(v, main = "") {                   # 신발 한 장 (밝기 0~255 고정)
  m <- matrix(pmin(pmax(v, 0), 255), 64, 64, byrow = TRUE)
  par(mar = c(0, 0, 2.5, 0), col.main = "#00462A")
  plot(as.raster(m, max = 255), main = main, cex.main = 1.4)
}

show_diff <- function(v, main = "") {                   # 픽셀 eigenshoe (0 기준 대칭, 파랑=음수 / 빨강=양수)
  m <- matrix(v, 64, 64, byrow = TRUE)
  lim <- max(abs(m))
  par(mar = c(0, 0, 2.5, 0), col.main = "#00462A")
  image(1:64, 1:64, t(m)[, 64:1], zlim = c(-lim, lim), asp = 1, axes = FALSE,
        xlab = "", ylab = "", main = main, cex.main = 1.4,
        col = colorRampPalette(c(PCA_PIX, "white", PCA_EDGE))(101))
}

show_cell <- function(v, main = "") {                   # 에지 PC: 8x8 칸마다 반응 크기 (진할수록 그 칸의 윤곽 변화가 큼)
  g <- 64 %/% HOG_CELL
  m <- matrix(sqrt(colSums(matrix(v, HOG_BINS)^2)), g, byrow = TRUE)   # [칸 행, 칸 열]
  par(mar = c(0, 0, 2.5, 0), col.main = "#00462A")
  image(1:g, 1:g, t(m)[, g:1], axes = FALSE, xlab = "", ylab = "", asp = 1, main = main,
        cex.main = 1.4, col = colorRampPalette(c("white", "#00462A"))(50))
}

# PC별 카테고리 구분력: 그 PC 점수의 변동 중 카테고리 차이로 설명되는 비율 (0~1)
eta2 <- function(Sc, cat, n = 20) {
  Sc <- Sc[, 1:n, drop = FALSE]; g <- factor(cat)
  grand <- colMeans(Sc)
  tot <- colSums(sweep(Sc, 2, grand)^2)
  between <- rowSums(sapply(levels(g), function(l) {
    sum(g == l) * (colMeans(Sc[g == l, , drop = FALSE]) - grand)^2
  }))
  between / tot
}

# K 선택 규칙: 최고 정확도에서 표준오차 한 칸 안으로 들어오는 가장 작은 K
rule_of <- function(df) {
  df <- df[order(df$K), ]
  b <- which.max(df$mean)
  i <- which(df$mean >= df$mean[b] - df$se[b])[1]
  list(best_K = df$K[b], best = df$mean[b], best_se = df$se[b], K = df$K[i], acc = df$mean[i])
}

get_truth <- function(file, meta) {                     # 파일 이름으로 정답 카테고리 찾기 (열 순서 무관)
  if (is.null(meta)) return(NA_character_)
  cats <- unique(pcaP$meta$category)
  key <- tools::file_path_sans_ext(file)
  hit <- which(apply(meta, 1, function(r) key %in% tools::file_path_sans_ext(trimws(as.character(r)))))
  is_cat <- sapply(meta, function(col) all(tolower(trimws(as.character(col))) %in% tolower(cats)))
  if (length(hit) == 0 || !any(is_cat)) return(NA_character_)
  v <- trimws(as.character(meta[[which(is_cat)[1]]][hit[1]]))
  cats[match(tolower(v), tolower(cats))]
}

sc_files <- list.files("selfcheck", pattern = "\\.(png|jpe?g)$", ignore.case = TRUE)
os_files <- list.files("our_shoes", pattern = "\\.(png|jpe?g)$", ignore.case = TRUE)
sc_meta <- if (file.exists("selfcheck/labels.csv")) read.csv("selfcheck/labels.csv") else NULL
os_meta <- if (file.exists("our_shoes_meta.csv")) read.csv("our_shoes_meta.csv") else NULL

# 사전 계산 결과 불러오기 (precompute.R 이 이 코드를 source 할 때는 건너뜀)
# data/ 폴더가 없거나 패키지가 없어도 다른 탭은 정상 동작하도록 오류를 잡아 둡니다.
pca_ready <- FALSE
pca_load_error <- NULL
pcaP <- pcaX <- pcaE <- pcaPerf <- NULL
rule_pix <- rule_edge <- list(best_K = NA_integer_, best = NA_real_, best_se = NA_real_, K = NA_integer_, acc = NA_real_)
sep_pix <- sep_edge <- NULL
if (!exists("PCA_PRECOMPUTE")) {
  tryCatch({
    if (!pca_pkgs_ok) stop("magick, png 패키지가 설치되어 있지 않습니다. install.packages(c('magick', 'png')) 후 앱을 다시 실행하세요.")
    need <- c("data/pca.rds", "data/images.rds", "data/edge.rds", "data/perf.rds")
    miss <- need[!file.exists(need)]
    if (length(miss) > 0) stop("다음 파일을 찾을 수 없습니다: ", paste(miss, collapse = ", "), " (app.R과 같은 폴더에 data/ 폴더를 두세요.)")
    pcaP    <- readRDS("data/pca.rds")      # 픽셀 PCA (카탈로그 2000장 전체)
    pcaX    <- readRDS("data/images.rds")   # 카탈로그 2000 x 4096
    pcaE    <- readRDS("data/edge.rds")     # 에지 PCA (카탈로그 2000장 전체)
    pcaPerf <- readRDS("data/perf.rds")     # 누수 없는 교차검증 결과
    rule_pix  <- rule_of(pcaPerf$curve[pcaPerf$curve$method == "픽셀 PCA", ])
    rule_edge <- rule_of(pcaPerf$curve[pcaPerf$curve$method == "에지 PCA", ])
    sep_pix  <- eta2(pcaP$S, pcaP$meta$category)
    sep_edge <- eta2(pcaE$Z, pcaP$meta$category)
    pca_ready <- TRUE
  }, error = function(e) pca_load_error <<- conditionMessage(e))
}
na_k <- function(k) ifelse(is.na(k), ">300", as.character(k))

# 설명 문구 도우미: 그래프 아래에 붙는 짧은 해설 (불릿 목록)
expl <- function(...) {
  items <- lapply(list(...), tags$li)
  tags$ul(class = "expl", items)
}

# 글자 크기 설정: mfrow 를 바꾸면 R 이 글자를 자동으로 줄이므로, 그 뒤에 다시 키움
big_text <- function(cex = 1.15) {
  par(cex = cex, cex.main = 1.3, cex.lab = 1.15, cex.axis = 1.05,
      col.main = "#00462A", col.lab = "#3F5148", col.axis = "#3F5148")
}

## 입력 UI (탭마다 접두사 p 를 달리해서 서로 독립적으로 동작)
# 입력 UI (탭마다 접두사 p 를 달리해서 서로 독립적으로 동작)
srcInputs <- function(ns, p) {
  i <- function(x) ns(paste0(p, "_", x))
  show_if <- function(val) sprintf("input['%s'] == '%s'", i("src"), val)
  tagList(
    radioButtons(i("src"), "입력 방식",
                 c("카탈로그 id" = "catalog", "selfcheck" = "selfcheck",
                   "our_shoes" = "our", "업로드" = "upload")),
    conditionalPanel(show_if("catalog"), numericInput(i("cid"), "id (1~2000)", 1, 1, 2000)),
    conditionalPanel(show_if("selfcheck"), selectInput(i("sc"), "파일", sc_files)),
    conditionalPanel(show_if("our"), selectInput(i("os"), "파일", os_files)),
    conditionalPanel(show_if("upload"),
                     fileInput(i("up"), "JPG / PNG", accept = c(".jpg", ".jpeg", ".png")))
  )
}

# PCA 화면 구성 (왼쪽 분석 조건 + 번호 단계 탭 + 카드). 입력 id와 출력 id는 원본과 동일합니다.
pcaUI <- function(id) {
  ns <- NS(id)
  div(
    class = "app-shell d2-root pca-root",
    
    # 왼쪽: 분석 조건 (선택한 탭에 해당하는 조건만 표시)
    div(
      class = "app-side",
      div(
        class = "control-panel",
        h3(class = "cp-title", "분석 조건"),
        p(class = "cp-sub", "선택한 탭에 해당하는 조건이 표시됩니다."),
        conditionalPanel("input.section === 'pca_k'", ns = ns,
          div(class = "cp-group",
            h4("입력 사진과 K"),
            srcInputs(ns, "k"),
            sliderInput(ns("K"), "K (사용할 PC 수)", 1, 300, 100),
            helpText("파랑 = 픽셀 PCA, 주황 = 에지 PCA. 가로 점선: 누적 설명 분산 80 / 90 / 95%"))),
        conditionalPanel("input.section === 'pca_m'", ns = ns,
          div(class = "cp-group",
            h4("점수 지도에 쓸 사진"),
            srcInputs(ns, "m"),
            helpText("점수 지도의 ★ 위치에 쓰이는 사진입니다."))),
        conditionalPanel("input.section === 'pca_perf'", ns = ns,
          div(class = "cp-group",
            p(class = "cp-hint", "이 탭은 카탈로그 2,000장 전체를 교차검증한 결과를 보여 줍니다. 혼동행렬의 PCA·K 선택과 벤치마크 실행은 본문에서 조절합니다.")))
      )
    ),
    
    # 오른쪽: 본문
    div(
      class = "app-main",
      uiOutput(ns("status")),
      tabsetPanel(
        id = ns("section"), type = "tabs",
        
        ## ① K 선택 (픽셀 PCA + 에지 PCA)
        tabPanel(
          title = step_tab_title("1", "K 선택"), value = "pca_k",
          div(
            class = "d2-why",
            h3("K 선택: PC를 몇 개 쓰면 충분할까?"),
            p(tags$b("핵심: "), "픽셀 PCA: 사진의 밝기(64×64 = 4,096개 숫자)로 만든 PCA. ",
              "에지 PCA: 사진의 윤곽 정보(칸마다 윤곽의 방향과 세기, 768개 숫자)로 만든 PCA.")
          ),
          d2_panel(
            "Scree plot과 누적 설명 분산",
            plotOutput(ns("curves"), height = "340px"),
            textOutput(ns("ktxt")),
            expl(
              "Scree plot: PC마다 설명하는 분산 비율. 앞쪽 몇 개 PC에 분산이 몰리고 이후 급격히 줄어듦.",
              "누적 설명 분산: K개를 쓸 때 원본 정보를 몇 % 보존하는지. 같은 K에서 위에 있는 쪽이 더 많이 보존."
            )
          ),
          d2_panel(
            "원본 vs 픽셀 PCA 복원",
            plotOutput(ns("recon"), height = "300px"),
            expl(
              "K를 늘릴수록 흐릿한 덩어리에서 뚜렷한 신발 모양으로 복원됨 (평균 + 점수 × eigenshoe).",
              "에지 PCA의 입력은 윤곽 방향 숫자라 사진으로 되돌릴 수 없어서, 에지 쪽은 위 그래프의 '남는 정보'로 비교."
            )
          )
        ),
        
        ## ② PC 해석
        tabPanel(
          title = step_tab_title("2", "PC 해석"), value = "pca_m",
          div(
            class = "d2-why",
            h3("PC 해석: PC 축은 무엇을 담을까?"),
            p("픽셀 PCA와 에지 PCA가 각각 어떤 정보를 축으로 삼는지, 그리고 그 축이 카테고리를 얼마나 가르는지 확인합니다.")
          ),
          d2_panel(
            "PC 축은 무엇을 담나: 픽셀 eigenshoe vs 에지 PC",
            plotOutput(ns("eig"), height = "360px"),
            expl(
              "위(픽셀 PC): 어느 위치의 밝기가 함께 변하는지. 파랑/주황은 서로 반대 방향.",
              "아래(에지 PC): 8x8 칸 중 윤곽 변화에 크게 반응하는 칸. 진한 초록일수록 크게 반응 (0 = 흰색).",
              "제목의 %는 그 PC가 설명하는 분산 비율."
            )
          ),
          d2_panel(
            "점수 지도 (★ = 선택한 사진)",
            plotOutput(ns("scoremap"), height = "360px"),
            expl(
              "카탈로그 2,000장을 PC1, PC2 점수로 찍은 지도. 색 = 카테고리, ★ = 선택한 사진.",
              "같은 카테고리가 모여 있을수록 그 PC가 카테고리를 구분하는 데 쓸모가 있음.",
              "두 지도의 축 숫자 크기가 다른 것은 단위가 달라서임 (픽셀 밝기 단위 vs 정규화된 에지 특징 단위)."
            )
          ),
          d2_panel(
            "PC별 분류력: 분산이 큰 PC가 카테고리를 잘 가르는가?",
            plotOutput(ns("sep"), height = "420px"),
            expl(
              "위 두 개: PC가 설명하는 분산 비율 (%). 아래 두 개: 그 PC 점수의 변동 중 카테고리 차이로 설명되는 비율 (%).",
              "카테고리 구분력은 통계학의 에타 제곱으로 정해졌습니다.",
              "에지 PCA는 PC1이 분산은 픽셀보다 작지만 카테고리 구분력은 가장 큼."
            )
          )
        ),
        
        ## ③ 성능 평가
        tabPanel(
          title = step_tab_title("3", "성능 평가"), value = "pca_perf",
          div(
            class = "d2-why",
            h3("성능 평가: 어느 PCA가 카테고리를 더 잘 맞힐까?"),
            p("평가 방법: 2,000장을 5묶음으로 나눠, 훈련 1,600장으로만 PCA를 만들고 시험 400장은 그 PCA에 투영만 해서 ",
              "가장 가까운 5장의 다수결(kNN)로 카테고리를 맞힘. 2번 반복. (시험 사진이 PCA 계산에 들어가지 않음)")
          ),
          div(
            class = "grid-75",
            d2_panel(
              "K(PC 수)별 정확도 (평균 ± 표준오차)",
              plotOutput(ns("accK"), height = "340px"),
              expl(
                "가로축은 로그 눈금: 작은 K 구간(1~30)이 급하게 오르는 모습을 보기 위함.",
                "K가 작을 때는 정보 부족으로 낮다가, 어느 K 이후로는 거의 늘지 않고 평평해짐.",
                "에지 PCA가 모든 K 구간에서 픽셀 PCA보다 높음."
              )
            ),
            d2_panel(
              "K 선택 규칙",
              htmlOutput(ns("rule")),
              expl(
                "정확도 = 시험 사진 중 예측 카테고리가 실제와 같은 사진 수 ÷ 시험 사진 수. (예측 = 가장 가까운 5장의 다수결)",
                "예: 시험 400장 중 336장을 맞히면 336 ÷ 400 = 84%.",
                "시험 묶음 10개(5묶음 × 2회) 각각의 정확도를 구해 평균낸 값입니다. 표준오차(10개 값의 표준편차 ÷ √10)는 묶음이 바뀔 때 이 평균이 흔들리는 정도.",
                "최고 정확도에서 표준오차를 뺀 값(기준선) 이상인 K 중 가장 작은 K를 고릅니다. 예) 에지는 84.2% − 0.5%p = 83.7%이고, 이 이상인 가장 작은 K가 50(84.1%)입니다."
              )
            )
          ),
          div(
            class = "grid-2",
            d2_panel(
              "혼동행렬 (2회 반복 중 첫 번째 반복의 예측만 모았습니다.)",
              radioButtons(ns("cm_m"), "PCA", c("픽셀 PCA", "에지 PCA"), selected = "에지 PCA", inline = TRUE),
              selectInput(ns("cm_k"), "K",
                          choices = if (pca_ready) pcaPerf$G else NULL,
                          selected = if (pca_ready) rule_edge$K else NULL),
              plotOutput(ns("confplot"), height = "320px"),
              expl(
                "행 = 실제 카테고리, 열 = 예측 카테고리. 대각선(진한 칸)이 맞힌 개수.",
                "대각선 밖의 숫자가 어떤 카테고리끼리 헷갈리는지 보여줌 (색은 행 기준 비율).",
                "정확도 = 대각선 합 ÷ 2,000. 2번 반복 중 첫 번째 반복만 모은 표라서, 위 그래프(10개 평균)와 0.1%p 정도 다를 수 있음."
              )
            ),
            d2_panel(
              "속도·메모리",
              actionButton(ns("runbench"), "벤치마크 실행", class = "btn-soft"),
              d2_table(ns("bench")),
              expl(
                "검색 시간: 사진 1장에 대해 가장 가까운 5장을 찾는 평균 시간 (ms).",
                "PCA 없이 4,096차원 그대로 비교하면 느리고 메모리가 큼.(카탈로그 1번 사진 한 장을 기준으로 2,000장 전체와 각각 거리를 재고 거리가 가장 작은 5장을 뽑습니다.)",
                "에지 PCA 시간에는 에지 특징 계산이 포함됨. 두 PCA의 K는 각자 선택된 값이라 서로 다름."
              )
            )
          ),
          d2_panel(
            "결론: 픽셀 PCA vs 에지 PCA",
            tags$ul(
              tags$li(tags$b("분산(정보량)은 픽셀이 더 잘 담는다. "),
                      "K=100에서 누적 설명 분산 픽셀 90.0% > 에지 81.1% (K 선택 탭)."),
              tags$li(tags$b("분류는 에지가 더 잘한다. "),
                      "최고 정확도 에지 84.2% > 픽셀 72.7%, 차이 약 11.5%p는 표준오차의 약 20배. ",
                      "에지 PC1은 분산이 작아도 카테고리 구분력이 약 60%로 가장 큼 (PC 해석 탭)."),
              tags$li(tags$b("그래서 K는 분산이 아니라 정확도로 정한다. "),
                      "분산 90%에 필요한 K는 픽셀 101, 에지 192인데 정확도 기준 K는 20, 50이고, 압축하면 검색이 크게 빨라짐."),
              tags$li(tags$b("틀리는 곳은 비슷하다. "),
                      "Boots는 잘 맞히고 Sandals, Shoes, Slippers끼리 헷갈림.")
            ),
            p(class = "pca-limit", tags$b("한계: "),
              "이 데이터 2,000장·카테고리 4개 안에서의 결과이고, 표준오차는 근사값."),
            p(tags$b("보완 방안: "),
              "다른 신발 사진·더 많은 카테고리로 같은 평가를 반복해 일반화 확인 ")
          )
        )
      )
    )
  )
}

pcaServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    output$status <- renderUI({
      if (!pca_ready) {
        div(class = "d2-alert", strong("PCA 사전 계산 결과를 불러오지 못했습니다. "),
            if (!is.null(pca_load_error)) pca_load_error else "app.R과 같은 폴더에 data/ 폴더(pca.rds, images.rds, edge.rds, perf.rds)가 있는지 확인하세요.")
      }
    })
    if (!pca_ready) return(invisible(NULL))
    
    # p = 접두사("k" 또는 "m"). 사진은 항상 같은 전처리를 거침
    make_query <- function(p) reactive({
      g <- function(x) input[[paste0(p, "_", x)]]
      switch(g("src"),
             catalog = {
               cid <- g("cid"); req(cid, cid >= 1, cid <= nrow(pcaX))
               list(x = as.numeric(pcaX[cid, ]), self = cid, truth = pcaP$meta$category[cid])
             },
             selfcheck = {
               req(g("sc"))
               list(x = preprocess_photo(file.path("selfcheck", g("sc"))), self = NA,
                    truth = get_truth(g("sc"), sc_meta))
             },
             our = {
               req(g("os"))
               list(x = preprocess_photo(file.path("our_shoes", g("os"))), self = NA,
                    truth = get_truth(g("os"), os_meta))
             },
             upload = {
               req(g("up"))
               list(x = preprocess_photo(g("up")$datapath), self = NA, truth = NA_character_)
             })
    })
    query_k <- make_query("k")
    query_m <- make_query("m")
    
    ## ---------- ① K 선택 ----------
    output$curves <- renderPlot({
      K <- input$K; p <- pcaP; e <- pcaE
      par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1)); big_text()
      kk <- 1:30
      plot(kk, p$ve[kk], type = "b", pch = 16, col = PCA_PIX, ylim = c(0, max(p$ve[1], e$ve[1])),
           xlab = "PC 번호", ylab = "설명 분산 비율", main = "Scree plot (앞 30개)")
      lines(kk, e$ve[kk], type = "b", pch = 17, col = PCA_EDGE)
      legend("topright", c("픽셀 PCA", "에지 PCA"), pch = c(16, 17), col = c(PCA_PIX, PCA_EDGE), cex = 1)
      plot(p$cumve, type = "l", lwd = 2, col = PCA_PIX, ylim = c(0, 1), xlab = "사용한 PC 수 K", ylab = "누적 설명 분산",
           main = "누적 설명 분산")
      lines(e$cumve, lwd = 2, col = PCA_EDGE); abline(h = c(.8, .9, .95), lty = 3)
      points(K, p$cumve[K], pch = 19, col = PCA_PIX, cex = 1.8); points(K, e$cumve[K], pch = 19, col = PCA_EDGE, cex = 1.8)

    })
    output$ktxt <- renderText({
      K <- input$K
      sprintf("K = %d : 누적 설명 분산 픽셀 %.1f%% / 에지 %.1f%%   |   90%%에 필요한 K: 픽셀 %s / 에지 %s",
              K, 100 * pcaP$cumve[K], 100 * pcaE$cumve[K], na_k(pcaP$k90), na_k(pcaE$k90))
    })
    output$recon <- renderPlot({
      x <- query_k()$x; K <- input$K
      z <- as.vector((x - pcaP$mu) %*% pcaP$V[, 1:K, drop = FALSE])
      xhat <- pcaP$mu + as.vector(pcaP$V[, 1:K, drop = FALSE] %*% z)   # 평균 + 점수 x eigenshoe
      par(mfrow = c(1, 2), mar = c(0, 0, 2.5, 0))
      show_shoe(x, "원본"); show_shoe(xhat, paste("픽셀 PCA 복원, K =", K))
    })
    
    ## ---------- ② PC 해석 ----------
    output$eig <- renderPlot({
      par(mfrow = c(2, 3), oma = c(0, 4, 0, 0))
      par(cex = 1)
      for (k in 1:3) show_diff(pcaP$V[, k], sprintf("픽셀 PC%d (%.1f%%)", k, 100 * pcaP$ve[k]))
      for (k in 1:3) show_cell(pcaE$V[, k], sprintf("에지 PC%d (%.1f%%)", k, 100 * pcaE$ve[k]))
      mtext("픽셀 PCA", side = 2, outer = TRUE, at = 0.75, line = 1, cex = 1.3, font = 2)
      mtext("에지 PCA", side = 2, outer = TRUE, at = 0.25, line = 1, cex = 1.3, font = 2)
    })
    
    output$scoremap <- renderPlot({
      x <- query_m()$x
      cat_f <- factor(pcaP$meta$category)
      cols <- PCA_CAT             # Boots, Sandals, Shoes, Slippers
      zp <- as.vector((x - pcaP$mu) %*% pcaP$V[, 1:2])
      ze <- as.vector((hog_features(x) - pcaE$mu_h) %*% pcaE$V[, 1:2])
      par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1)); big_text()
      plot(pcaP$S[, 1], pcaP$S[, 2], col = adjustcolor(cols, 0.35)[cat_f], pch = 16, cex = 0.7,
           xlab = "PC1 점수", ylab = "PC2 점수", main = "픽셀 PCA")
      points(zp[1], zp[2], pch = 8, cex = 2.5, lwd = 3)
      legend("topright", levels(cat_f), col = cols, pch = 16, cex = 1)
      plot(pcaE$Z[, 1], pcaE$Z[, 2], col = adjustcolor(cols, 0.35)[cat_f], pch = 16, cex = 0.7,
           xlab = "PC1 점수", ylab = "PC2 점수", main = "에지 PCA")
      points(ze[1], ze[2], pch = 8, cex = 2.5, lwd = 3)
    })
    
    output$sep <- renderPlot({
      n <- 20
      par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1)); big_text(1)
      ylim_v <- c(0, 100 * max(pcaP$ve[1:n], pcaE$ve[1:n])); ylim_s <- c(0, 100 * max(sep_pix, sep_edge))
      barplot(100 * pcaP$ve[1:n], names.arg = 1:n, ylim = ylim_v, col = "#C9D6CE",
              xlab = "PC 번호", ylab = "설명 분산 비율 (%)", main = "픽셀 PCA: 분산 설명")
      barplot(100 * pcaE$ve[1:n], names.arg = 1:n, ylim = ylim_v, col = "#C9D6CE",
              xlab = "PC 번호", ylab = "설명 분산 비율 (%)", main = "에지 PCA: 분산 설명")
      barplot(100 * sep_pix, names.arg = 1:n, ylim = ylim_s, col = "#177F57",
              xlab = "PC 번호", ylab = "카테고리 구분력 (%)", main = "픽셀 PCA: 카테고리 구분력")
      barplot(100 * sep_edge, names.arg = 1:n, ylim = ylim_s, col = "#177F57",
              xlab = "PC 번호", ylab = "카테고리 구분력 (%)", main = "에지 PCA: 카테고리 구분력")
    })
    
    ## ---------- ③ 성능 평가 ----------
    output$accK <- renderPlot({
      cv <- pcaPerf$curve
      par(mar = c(4.5, 4.5, 1, 1)); big_text(1)
      plot(range(cv$K), c(0, 1), type = "n", log = "x", xaxt = "n",
           xlab = "사용한 PC 수 K (로그 눈금)", ylab = "정확도 (kNN, 교차검증)")
      axis(1, at = c(1, 2, 5, 10, 20, 50, 100, 300))
      for (m in c("픽셀 PCA", "에지 PCA")) {
        d <- cv[cv$method == m, ]; col <- if (m == "픽셀 PCA") PCA_PIX else PCA_EDGE
        lines(d$K, d$mean, type = "b", pch = 16, col = col)
        arrows(d$K, d$mean - d$se, d$K, d$mean + d$se, angle = 90, code = 3, length = 0.03, col = col)
      }
      abline(v = c(rule_pix$K, rule_edge$K), lty = 3, col = c(PCA_PIX, PCA_EDGE))
      legend("bottomright", c("픽셀 PCA", "에지 PCA", "점선: 선택된 K"), col = c(PCA_PIX, PCA_EDGE, "grey40"),
             pch = c(16, 16, NA), lty = c(1, 1, 3), cex = 0.95)
    })
    
    output$rule <- renderUI({
      f <- function(nm, r, k90) tagList(
        h5(nm),
        p(sprintf("최고 정확도 %.1f%% (K=%d, 표준오차 %.1f%%p).", 100 * r$best, r$best_K, 100 * r$best_se)),
        p(sprintf("규칙: 최고 − 표준오차 이상인 가장 작은 K = %d (정확도 %.1f%%).", r$K, 100 * r$acc)),
        p(sprintf("참고: 설명 분산 90%%에 필요한 K = %s.", k90)))
      tagList(f("픽셀 PCA", rule_pix, na_k(pcaP$k90)), f("에지 PCA", rule_edge, na_k(pcaE$k90)),
              helpText("표준오차는 반복된 시험 묶음(10개)의 정확도로 구한 근사값입니다."))
    })
    
    observeEvent(input$cm_m, {
      r <- if (input$cm_m == "픽셀 PCA") rule_pix else rule_edge
      updateSelectInput(session, "cm_k", selected = r$K)
    })
    output$confplot <- renderPlot({
      req(input$cm_k)
      key <- if (input$cm_m == "픽셀 PCA") "pixel" else "edge"
      pr <- pcaPerf$preds[[key]][, match(as.integer(input$cm_k), pcaPerf$G)]
      lv <- pcaPerf$lv
      cm <- table(true = factor(pcaP$meta$category, lv), pred = factor(lv[pr], lv))
      pp <- cm / rowSums(cm); nr <- nrow(cm); nc <- ncol(cm)
      par(mar = c(4.5, 7, 2.5, 1)); big_text(1)
      image(1:nc, 1:nr, t(pp)[, nr:1], zlim = c(0, 1), axes = FALSE, xlab = "예측 카테고리", ylab = "",
            col = colorRampPalette(c("white", "#177F57"))(50),
            main = sprintf("%s, K=%s, 정확도 %.1f%%", input$cm_m, input$cm_k, 100 * sum(diag(cm)) / sum(cm)))
      axis(1, 1:nc, colnames(cm)); axis(2, nr:1, rownames(cm), las = 1)
      mtext("실제 카테고리", side = 2, line = 5.5, cex = 1.15)
      for (i in 1:nr) for (j in 1:nc) text(j, nr - i + 1, cm[i, j], cex = 1.2)
    })
    
    bench <- eventReactive(input$runbench, {
      x <- as.numeric(pcaX[1, ]); reps <- 20
      Kp <- rule_pix$K; Ke <- rule_edge$K
      Xd <- pcaX + 0                                      # 픽셀 4,096차원 검색용 실수 행렬
      tm <- function(f) system.time(for (i in 1:reps) f())[["elapsed"]] / reps * 1000
      t_full <- tm(function() order(rowSums(sweep(Xd, 2, x)^2))[1:5])
      t_pix <- tm(function() {
        z <- as.vector((x - pcaP$mu) %*% pcaP$V[, 1:Kp, drop = FALSE])
        order(rowSums(sweep(pcaP$S[, 1:Kp, drop = FALSE], 2, z)^2))[1:5] })
      t_edge <- tm(function() {                           # 에지 특징 계산 시간 포함
        z <- as.vector((hog_features(x) - pcaE$mu_h) %*% pcaE$V[, 1:Ke, drop = FALSE])
        order(rowSums(sweep(pcaE$Z[, 1:Ke, drop = FALSE], 2, z)^2))[1:5] })
      mb <- function(...) round(sum(sapply(list(...), object.size)) / 1e6, 1)
      data.frame(
        방식 = c("픽셀 4,096차원 (PCA 없음)", sprintf("픽셀 PCA (K=%d)", Kp), sprintf("에지 PCA (K=%d, 특징 계산 포함)", Ke)),
        `검색 시간(ms)` = round(c(t_full, t_pix, t_edge), 2),
        `메모리(MB)` = c(mb(Xd), mb(pcaP$S[, 1:Kp], pcaP$V[, 1:Kp], pcaP$mu),
                      mb(pcaE$Z[, 1:Ke], pcaE$V[, 1:Ke], pcaE$mu_h)),
        check.names = FALSE)
    })
    output$bench <- renderTable(bench())
  })
}

# ------------------------------------------------------------------------------
# 0-4. AI 탭 (윤리 서약 / 팀원별 한 일·성찰·기여)
#  ▶ 팀원별 내용은 아래 team_members 에서 수정합니다. (줄바꿈은 문단으로 나뉘어 표시됩니다)
#     work         : What AI did and what you did (한 일)
#     reflection   : Reflection (성찰)
#     contribution : Contribution (기여)
#     **굵게**, `코드` 표시를 쓸 수 있습니다.
#  ▶ 김은성 칸의 "은성1 ~ 은성3" 은 직접 쓰기 전 자리표시자이니 내용으로 바꿔 주세요.
# ------------------------------------------------------------------------------
ai_statement <- "We understand the rules on data and AI use for this project, including following the license and privacy rules of every dataset we used, understanding all of our code, and knowing that presenting AI output as our own work may be academic misconduct. We certify that we have followed all of them. Any violation is our responsibility, and we agree to receive an F in this course if we have not."

team_members <- list(
  
  list(
    name = "박제연",
    work = r"---(Based on our team's topic, I planned the overall direction of the analysis: how to transform the given dataset to meet the conditions set by the professor, and what we aimed to obtain from it. Specifically, I asked AI for the code needed to create each figure, and AI debugged the various errors I encountered while analyzing data in R (e.g., a SAS encoding error). Whenever I came across data science concepts I did not understand, I asked AI and learned them as the project progressed.

For the Python Streamlit app, I proposed my own ideas to make it more advanced than the Shiny version, and AI wrote most of the app code to implement them.)---",
    reflection = r"---(AI implements what I imagine very quickly and quite well, but I felt that it is easy to let AI take away the work of thinking. I spent much of the project on data analysis, and during that process AI sometimes understood what I wanted even more precisely than I did. However, I found that relying on it too much makes it easy to drift away from the main question, because when I use AI actively, my own ideas and the suggestions from AI become mixed together and the core of the work becomes blurred. I learned that I should not hand over the thinking itself to AI, and that I need to lead the work myself.)---",
    contribution = r"---(I was responsible for the data analysis in the Data 2 tab. I set the direction of the analysis to fit our topic with the given dataset, and carried out the overall analysis, covering data cleaning, EDA, PCA, and regression. In the app code, I made simple revisions by adding an insight below each figure and a conclusion to each tab.

I built the Python Streamlit app. Referring to the ideas raised in our meetings, I completed it using AI.)---"
  ),
  
  list(
    name = "이보윤",
    work = r"---(AI wrote the overall UI and the project overview, and wrote out the formulas used for the indicators. AI proposed logistic regression coefficients as the way to show which weather variables matter most in Step 1 and defined the "low-consumption persistence rate" in Step 2.

I revised Step 3. The initial version contradicted the conclusion of Step 1 (consumption falls when temperatures are low), so I restricted the analysis to the cold season and redefined the score. Also I removed unnecessary elements from the UI that the AI had built.)---",
    reflection = r"---(AI was helpful in drafting the UI and the overall outline of the project. Its suggestion to show variable importance with logistic regression coefficients, together with the low-consumption persistence rate indicator, gave us a structure that could answer the question "which regions should we help first?"
However, the AI's initial Step 3 did not fit the overall logic. Step 1 concluded that bottled water consumption falls as temperature falls, yet the initial Step 3 selected regions whose consumption responds weakly when temperature rises. This was a contradiction, so I redesigned Step 3 around the cold season so that Steps 1 to 3 form one consistent line of reasoning.

Through this, I learned that I had to check the whole analysis for logical consistency. I also learned that AI recommends many useful indicators, but deciding which ones are truly necessary is our job.)---",
  contribution = r"---(I was responsible for the Data 1 tab. I found the logical conflict between the Step 1 conclusion (lower temperature means higher risk of low consumption) and the initial Step 3 (intervening in regions with weak consumption response to rising temperature), redesigned Step 3 based on the cold season, and deployed the final app.)---"
  ),
  
  list(
    name = "유이경",
    work = r"---(**What the AI did:** Based on my plan, the AI developed the initial version of the PCA application. It featured three tabs: real-time shoe search (using Edge PCA + SVM), selection of the 'K' value for Pixel PCA, and a performance comparison of three different pipelines. Once I set the direction, the AI wrote the code for the revised tabs. Additionally, the AI optimized the code to reduce computation time, diagnosed the causes of execution errors, explained the computational methods and limitations of each approach, and verified that the intended messaging aligned with the numerical data.

**What I did:** To make this tab deeper than Project 2, I chose the question "what changes when the same PCA receives a different input?" as its theme and structured the tabs around it. I added a "PC Interpretation" tab, which was not present in the initial version, and determined the specific placement and content of the text within the UI.)---",
    reflection = r"---(Initially, I focused solely on achieving a classification accuracy of over 90%. The AI generated the code for that version, and by using Edge PCA combined with an SVM, I reached an accuracy of 88.7%. However, it became clear that surpassing the 90% threshold would be difficult. Consequently, I shifted my objective: instead of fixating on the 90% target, I decided to explore how varying the inputs to the PCA model, while keeping the underlying method constant, would affect the results. Through this, I realized that the PCs that explain the most variance are not necessarily the ones that separate the categories.

The AI helped me develop functional code for this project. When the PCA calculations and the kNN iteration process in `precompute.R` proved too time-consuming, the AI optimized the code to improve its execution speed. However, the AI could not run the code itself, so some problems appeared only when I ran it, such as an "object not found" error caused by a variable left over from an earlier run. This experience taught me that the efficiency of one's work can vary significantly depending on how one utilizes AI.)---",
    contribution = r"---(I took charge of the PCA tab. Using shoe images, I ran `precompute.R`, `pca_tab.R`, and `app.R`, and tested all three tabs by varying the inputs. I also provided feedback to the AI regarding axis labels, font size, and the removal of the "neighboring photos" section.)---"
  ),
  
  list(
    name = "이나경",
    work = r"---(For the Data 2 tab in the R Shiny app, I developed the presentation of our team’s analysis of water intake among older adults using KNHANES data. I organized the content into EDA, PCA, regression, comparisons across three years, and conclusions. I reviewed whether each figure helped answer our research question and decided which visualizations to keep, simplify, or replace. AI helped generate and revise the Shiny code, connect interactive controls, and troubleshoot errors. I guided the revisions, checked the displayed results, and refined the explanations and layout.

For the Python Streamlit app, another team member handled the implementation with AI assistance. My main responsibility was the Data 2 content and presentation in the Shiny version.)---",
    reflection = r"---(AI helped me turn existing analysis results into an interactive app and try different ways of presenting them. It was particularly useful for debugging R code and explaining unfamiliar concepts. However, its initial suggestions sometimes included too many graphs, lengthy explanations, and controls that added little value. For example, I noticed that one PCA scatterplot did not communicate a clear message and that the conservative model-selection option repeatedly produced an empty display. I used these observations to guide further revisions.

Through this process, I learned that a working graph is not necessarily an effective graph. I needed to understand what each figure showed, why it belonged in the app, and how it connected to our question about older adults with low water intake. I also became more careful about distinguishing descriptive patterns from causal claims. AI made implementation faster, but deciding what to emphasize and how to explain the results required my own judgment.)---",
    contribution = r"---(I was responsible for developing and refining the Data 2 tab in the R Shiny app using the team’s analysis results. I organized the sections to follow the analysis report, reviewed the purpose and readability of each figure, and directed revisions to the distributions, PCA plots, and model-result displays. I checked interactive options, identified confusing or unnecessary elements, and simplified the interface for integration with the other tabs. I also refined the explanatory text and conclusions so that the main findings and limitations were easier to understand.)---"
  ),
  
  # 김은성: 은성1 = 한 일, 은성2 = 성찰, 은성3 = 기여 (직접 쓰기 전 자리표시자)
  list(
    name = "김은성",
    work = "I designed the analytical structure to align with our initial research objectives and planned the overall storyline, flowing from data descriptions and definitions of variables and research goals to factor exploration and conclusions. Instead of using the existing sales-based linear regression model, I adopted a binary logistic regression model to fit our goal of classifying groups into high-risk and normal categories, and I resolved unit scale discrepancies by applying a log transformation. Furthermore, I added negative values to the scenario adjustment range to reflect the finding that risk increases as temperatures drop, and I revised all the content and structure displayed in the UI. AI handled all of the overall coding and pointed out an unexpected multicollinearity issue among the weather variables in the regression model used for the final scenario.",
    reflection = "Just as in P2, AI was great at implementing features quickly, but it was up to a human to decide what to keep, what to leave out, and at what level to accept the results. During the analysis, I realized that we could create new indicators to support our findings, and that approaching an analysis with a preconceived (conventional) outcome in mind can create logical gaps in the overall storyline. By carefully reviewing the UI and checking which models were used during the revision process, I was able to organize the equations, clarify how each variable functioned, and deepen both my ability to interpret the model and my understanding of our project.",
    contribution = "I took full responsibility for the Data 1 part alongside Boyoon. Also I led the most of team meetings, organized the files, and determined the UI structure to integrate the Data 1/2, PCA, and AI tabs into a single app.R file. Finally, I compiled my teammates' written sections to complete the final version of the R Shiny app."
  )
)

# **굵게**, `코드` 표시를 적용 (HTML 특수문자는 안전하게 처리)
ai_fmt <- function(x) {
  x <- htmltools::htmlEscape(x)
  x <- gsub("\\*\\*(.+?)\\*\\*", "<b>\\1</b>", x, perl = TRUE)
  x <- gsub("`([^`]+)`", "<code>\\1</code>", x, perl = TRUE)
  HTML(x)
}

# 줄바꿈 기준으로 문단을 나눠 표시 (비어 있으면 안내 문구)
ai_paragraphs <- function(x, empty) {
  if (is.null(x) || !nzchar(trimws(x))) return(p(class = "ai-empty", empty))
  parts <- trimws(strsplit(x, "\n+")[[1]])
  tagList(lapply(parts[nzchar(parts)], function(s) p(ai_fmt(s))))
}
member_head <- function(m) {
  div(class = "member-head", div(class = "avatar", substr(m$name, 1, 1)), div(class = "member-name", m$name))
}

# AI 탭 본문: 서브탭 없이 한 화면에 (윤리 서약 -> 팀원 5명 카드)
ai_page_ui <- function() {
  tagList(
    d2_panel(
      "Ethics",
      tags$blockquote(class = "ai-quote", ai_statement),
      p(
        class = "ai-sign",
        paste(c("김은성", "박제연", "유이경", "이나경", "이보윤"), collapse = ", ")
      )
    ),
    div(
      class = "d2-why", style = "margin-top:30px",
      h3("팀원별 기록"),
      p("팀원마다 한 일, 성찰, 기여를 정리합니다.")
    ),
    div(
      class = "member-stack",
      lapply(seq_along(team_members), function(i) {
        m <- team_members[[i]]
        tags$section(
          class = "member-card", id = paste0("member-", i),
          div(
            class = "member-top",
            member_head(m)
          ),
          div(
            class = "member-body",
            div(
              class = "member-sec",
              h5("한 일", span(class = "en", "What AI did and what I did")),
              div(class = "ai-text", ai_paragraphs(m$work, "아직 작성되지 않았어요."))
            ),
            div(
              class = "member-sec",
              h5("성찰", span(class = "en", "Reflection")),
              div(class = "ai-text", ai_paragraphs(m$reflection, "아직 작성되지 않았어요. AI가 도와준 점, AI가 틀린 곳, 배운 점을 한두 단락으로 적어 주세요."))
            ),
            div(
              class = "member-sec",
              h5("기여", span(class = "en", "Contribution")),
              div(class = "ai-text", ai_paragraphs(m$contribution, "아직 작성되지 않았어요. 본인이 정확히 한 일을 적어 주세요."))
            )
          )
        )
      })
    )
  )
}

# ------------------------------------------------------------------------------
# 스타일 (CSS)
# ------------------------------------------------------------------------------
app_css <- "
:root{
  --g900:#00462A; --g800:#07583A; --g700:#0E6B47; --g600:#177F57; --g500:#2E9A6F;
  --g300:#8CC5A9; --g200:#BFDDCE; --g100:#E1EFE7; --g50:#F2F8F4;
  --ink:#14241C; --ink2:#3F5148; --muted:#6A7B72; --line:#DDE7E1; --bg:#F4F8F5;
  --amber:#C98A2E; --amber-d:#9A5F0F; --amber-50:#FFF6E6; --amber-line:#F0DDB8;
  --ease:cubic-bezier(.2,.7,.2,1);
}
*,*::before,*::after{box-sizing:border-box}
html{scroll-behavior:smooth}
body{
  margin:0; background:var(--bg); color:var(--ink);
  font-family:'Pretendard Variable',Pretendard,-apple-system,BlinkMacSystemFont,'Apple SD Gothic Neo','Malgun Gothic','Noto Sans KR',sans-serif;
  font-size:15px; line-height:1.65; letter-spacing:-0.012em;
  -webkit-font-smoothing:antialiased; text-rendering:optimizeLegibility;
}
body > .container-fluid{padding-left:0; padding-right:0}
body > .container-fluid > .row{margin-left:0; margin-right:0}
a{color:var(--g700)}
h1,h2,h3,h4,h5{color:var(--ink); letter-spacing:-0.025em}
b,strong{font-weight:700}
.wrap{max-width:1400px; margin:0 auto; padding:0 32px; position:relative}
:focus-visible{outline:3px solid rgba(23,127,87,.45); outline-offset:2px}

/* ---------- 상단 GNB ---------- */
nav.navbar{
  background:rgba(255,255,255,.92);
  -webkit-backdrop-filter:saturate(1.4) blur(12px); backdrop-filter:saturate(1.4) blur(12px);
  border:0; border-bottom:1px solid var(--line); border-radius:0; margin:0; min-height:72px;
  position:sticky; top:0; z-index:1030; transition:box-shadow .3s var(--ease);
}
nav.navbar.is-scrolled{box-shadow:0 10px 28px -14px rgba(0,40,24,.28)}
nav.navbar > .container-fluid{max-width:1400px; margin:0 auto; padding:0 32px}
nav.navbar .navbar-brand{
  height:72px; padding:0; margin:0 28px 0 0 !important; display:flex; align-items:center; gap:12px;
  color:var(--g900) !important; font-weight:800; font-size:19px; letter-spacing:-0.035em; line-height:1.1;
}
.brand-mark{
  width:38px; height:38px; border-radius:12px; display:grid; place-items:center; flex:0 0 38px;
  background:linear-gradient(145deg,var(--g600),var(--g900)); box-shadow:0 6px 14px -6px rgba(0,70,42,.7);
}
.brand-mark svg{display:block}
.brand-text{display:flex; flex-direction:column}
.brand-text small{font-size:11.5px; font-weight:500; color:var(--muted); letter-spacing:-0.01em; margin-top:2px}
nav.navbar .navbar-collapse{padding:0; border:0; box-shadow:none}
nav.navbar .navbar-nav > li > a{
  display:flex; align-items:center; height:72px; padding:0 20px; line-height:1.2;
  font-size:15px; font-weight:600; color:var(--ink2); background:transparent !important; position:relative;
  transition:color .25s;
}
nav.navbar .navbar-nav > li > a::after{
  content:''; position:absolute; left:20px; right:20px; bottom:0; height:3px; border-radius:3px 3px 0 0;
  background:var(--g900); transform:scaleX(0); transform-origin:left; transition:transform .4s var(--ease);
}
nav.navbar .navbar-nav > li > a:hover,
nav.navbar .navbar-nav > li > a:focus,
nav.navbar .navbar-nav > li.active > a{color:var(--g900)}
nav.navbar .navbar-nav > li > a:hover::after,
nav.navbar .navbar-nav > li.active > a::after{transform:scaleX(1)}
nav.navbar .navbar-toggle{border-color:var(--line); margin:17px 0; border-radius:10px}
nav.navbar .navbar-toggle .icon-bar{background:var(--g900)}
nav.navbar .navbar-toggle:hover,nav.navbar .navbar-toggle:focus{background:var(--g50)}
@media (min-width:768px){
  nav.navbar > .container-fluid{display:flex; align-items:center}
  nav.navbar > .container-fluid::before,nav.navbar > .container-fluid::after{display:none}
  nav.navbar .navbar-header{float:none}
  nav.navbar .navbar-collapse{flex:1 1 auto}
  nav.navbar .navbar-nav{float:none; display:flex; margin:0}
  nav.navbar .navbar-nav > li{float:none}
}
@media (max-width:767px){
  nav.navbar > .container-fluid{padding:0 18px}
  nav.navbar .navbar-nav{margin:0 -18px}
  nav.navbar .navbar-nav > li > a{height:52px; padding:0 22px}
  nav.navbar .navbar-nav > li > a::after{display:none}
  nav.navbar .navbar-nav > li.active > a{background:var(--g50) !important}
}

/* ---------- 탭 전환 애니메이션 ---------- */
.tab-content > .tab-pane.active{animation:pane .45s var(--ease)}
@keyframes pane{from{opacity:0; transform:translateY(10px)} to{opacity:1; transform:none}}

/* ---------- 히어로 ---------- */
.hero{
  position:relative; overflow:hidden; color:#fff; padding:64px 0 148px;
  background:
    radial-gradient(900px 420px at 88% -10%, rgba(140,197,169,.30), transparent 60%),
    linear-gradient(135deg,#002E1B 0%,#00462A 48%,#0C6A46 100%);
}
.hero .wrap{z-index:3; text-align:center}
.hero .rise{animation:rise .8s var(--ease) both; animation-delay:var(--d,0s)}
@keyframes rise{from{opacity:0; transform:translateY(18px)} to{opacity:1; transform:none}}
.hero-pill{
  display:inline-block; padding:6px 14px; border-radius:999px; font-size:13px; font-weight:600;
  background:rgba(255,255,255,.12); border:1px solid rgba(255,255,255,.22); letter-spacing:-0.01em;
}
.hero h1{
  margin:18px auto 14px; color:#fff; font-weight:700; letter-spacing:-0.04em; line-height:1.25;
  font-size:clamp(26px,3.4vw,42px); max-width:860px; word-break:keep-all; text-wrap:balance;
}
.hero .lead-text{max-width:800px; margin:0 auto 34px; font-size:16px; color:rgba(255,255,255,.84); word-break:keep-all; text-wrap:balance}
.flow{display:grid; grid-template-columns:repeat(3,minmax(0,1fr)); gap:14px; max-width:1100px; margin:0 auto}
.flow-item{
  appearance:none; -webkit-appearance:none; text-align:center; cursor:pointer; color:#fff; font-family:inherit;
  background:rgba(255,255,255,.08); border:1px solid rgba(255,255,255,.2); border-radius:14px; padding:22px 20px;
  display:flex; flex-direction:column; align-items:center; justify-content:center; gap:4px;
  transition:background .25s, transform .3s var(--ease), border-color .25s;
}
.flow-item:hover{background:rgba(255,255,255,.17); transform:translateY(-3px); border-color:rgba(255,255,255,.42)}
.flow-no{
  margin-bottom:8px; width:34px; height:34px; border-radius:50%; background:#fff; color:var(--g900);
  font-weight:800; display:grid; place-items:center; transition:transform .3s var(--ease);
}
.flow-item:hover .flow-no{transform:scale(1.1)}
.flow.five{display:flex; flex-wrap:wrap; justify-content:center; max-width:1240px}
.flow.five .flow-item{flex:1 1 200px; max-width:248px}
.flow-title{font-weight:700; font-size:15.5px; line-height:1.35}
.flow-desc{font-size:13px; color:rgba(255,255,255,.75); line-height:1.4; word-break:keep-all}
.wave{position:absolute; left:0; bottom:-1px; width:200%; height:96px; z-index:1; pointer-events:none}
.wave.back{height:124px; animation:wave 30s linear infinite}
.wave.back path{fill:rgba(255,255,255,.10)}
.wave.front{animation:wave 19s linear infinite reverse}
.wave.front path{fill:var(--bg)}
@keyframes wave{from{transform:translateX(0)} to{transform:translateX(-50%)}}

/* ---------- KPI 바 ---------- */
.kpi-wrap{margin-top:-88px; position:relative; z-index:5}
.kpi-strip{
  display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); background:#fff; border:1px solid var(--line);
  border-radius:20px; overflow:hidden;
  box-shadow:0 26px 50px -26px rgba(0,50,30,.5), 0 2px 6px rgba(0,40,24,.06);
}
.kpi{padding:22px 26px; position:relative}
.kpi + .kpi::before{content:''; position:absolute; left:0; top:22px; bottom:22px; width:1px; background:var(--line)}
.kpi-label{font-size:13px; font-weight:600; color:var(--muted)}
.kpi-value{
  margin-top:6px; font-size:32px; font-weight:700; letter-spacing:-0.03em; line-height:1.1;
  color:var(--g900); font-variant-numeric:tabular-nums;
}
.kpi-pre,.kpi-unit{font-size:15px; font-weight:600; color:var(--ink2); letter-spacing:-0.01em}
.kpi-pre{margin-right:6px}
.kpi-unit{margin-left:4px}
.kpi-text{font-size:22px; font-weight:700; letter-spacing:-0.025em; line-height:1.35}
.kpi-sub{margin-top:6px; font-size:12.5px; color:var(--muted)}

/* ---------- 본문 레이아웃 ---------- */
.app-shell{
  display:grid; grid-template-columns:316px minmax(0,1fr); gap:28px; align-items:start;
  margin-top:36px; padding-bottom:64px;
}
.app-side{position:sticky; top:96px}
.control-panel{
  background:#fff; border:1px solid var(--line); border-radius:20px; padding:24px 22px 20px;
  box-shadow:0 1px 2px rgba(0,40,24,.04), 0 16px 36px -24px rgba(0,40,24,.25);
}
.cp-title{margin:0; font-size:18px; font-weight:700; letter-spacing:-0.03em}
.cp-sub{margin:4px 0 0; font-size:13px; color:var(--muted); line-height:1.5}
.cp-group{margin-top:20px; padding-top:20px; border-top:1px solid var(--line)}
.cp-group h4{margin:0 0 14px; font-size:14px; font-weight:700; color:var(--g900); line-height:1.45}
.control-panel .form-group{margin-bottom:12px}
.control-panel label.control-label{font-size:13.5px; font-weight:500; color:var(--ink2); line-height:1.45}
.btn-ghost{
  width:100%; margin-top:8px; padding:10px 14px; border-radius:12px; font-weight:600; font-size:13.5px;
  color:var(--g900); background:var(--g50); border:1px solid var(--g100); transition:background .25s, border-color .25s;
}
.btn-ghost:hover,.btn-ghost:focus{background:var(--g100); border-color:var(--g200); color:var(--g900)}
.btn-ghost:active{transform:scale(.98)}

/* 슬라이더 */
.irs--shiny .irs-line{height:6px; top:26px; border:0; background:#E3ECE7; border-radius:6px}
.irs--shiny .irs-bar{height:6px; top:26px; border:0; background:linear-gradient(90deg,var(--g600),var(--g900))}
.irs--shiny .irs-handle{
  top:19px; width:20px; height:20px; border:3px solid var(--g900); background:#fff; border-radius:50%;
  box-shadow:0 3px 8px rgba(0,70,42,.35); transition:transform .18s var(--ease), box-shadow .18s;
}
.irs--shiny .irs-handle > i:first-child{display:none}
.irs--shiny .irs-handle:hover,.irs--shiny .irs-handle.state_hover,.irs--shiny .irs-handle:active{
  background:#fff; transform:scale(1.15); box-shadow:0 4px 12px rgba(0,70,42,.45);
}
.irs--shiny .irs-single,.irs--shiny .irs-from,.irs--shiny .irs-to{
  background:var(--g900); font-size:12px; font-weight:600; padding:2px 8px; border-radius:7px; text-shadow:none;
}
.irs--shiny .irs-single:before,.irs--shiny .irs-from:before,.irs--shiny .irs-to:before{border-top-color:var(--g900)}
.irs--shiny .irs-min,.irs--shiny .irs-max{background:transparent; color:var(--muted); font-size:11.5px}
.irs--shiny .irs-grid-text{color:var(--muted)}

/* ---------- 하위 단계 탭 ---------- */
:is(#data1_subtabs,#data2-section,#pca-section){display:flex; gap:4px; margin:0 0 24px; padding:0; border-bottom:1px solid var(--line);
  overflow-x:auto; overflow-y:hidden; scrollbar-width:none; -ms-overflow-style:none}
:is(#data1_subtabs,#data2-section,#pca-section)::-webkit-scrollbar{display:none; width:0; height:0}
:is(#data1_subtabs,#data2-section,#pca-section) > li{float:none; margin:0; flex:0 0 auto}
:is(#data1_subtabs,#data2-section,#pca-section) > li > a,:is(#data1_subtabs,#data2-section,#pca-section) > li > a:hover,:is(#data1_subtabs,#data2-section,#pca-section) > li > a:focus,
:is(#data1_subtabs,#data2-section,#pca-section) > li.active > a,:is(#data1_subtabs,#data2-section,#pca-section) > li.active > a:hover,:is(#data1_subtabs,#data2-section,#pca-section) > li.active > a:focus{
  background:transparent; border:0; border-radius:0; margin:0;
}
:is(#data1_subtabs,#data2-section,#pca-section) > li > a{
  position:relative; padding:14px 20px; color:var(--muted); font-size:14.5px; font-weight:600; transition:color .25s;
}
:is(#data1_subtabs,#data2-section,#pca-section) > li > a:hover,:is(#data1_subtabs,#data2-section,#pca-section) > li.active > a{color:var(--g900)}
:is(#data1_subtabs,#data2-section,#pca-section) > li > a::after{
  content:''; position:absolute; left:12px; right:12px; bottom:0; height:3px; border-radius:3px 3px 0 0;
  background:var(--g900); transform:scaleX(0); transform-origin:left; transition:transform .4s var(--ease);
}
:is(#data1_subtabs,#data2-section,#pca-section) > li.active > a::after{transform:scaleX(1)}
.step-tab{display:flex; align-items:center; gap:10px; white-space:nowrap}
.step-no{
  width:26px; height:26px; border-radius:50%; display:grid; place-items:center; font-size:13px; font-weight:700;
  background:var(--g100); color:var(--g800); transition:background .3s, color .3s, transform .3s var(--ease);
}
:is(#data1_subtabs,#data2-section,#pca-section) > li.active .step-no{background:var(--g900); color:#fff; transform:scale(1.08)}

/* ---------- 카드 / 박스 ---------- */
.step-box{
  background:#fff; border:1px solid var(--line); border-radius:20px; padding:30px 32px 28px;
  box-shadow:0 1px 2px rgba(0,40,24,.04), 0 16px 36px -26px rgba(0,40,24,.25);
}
.step-title{margin:0 0 20px; font-size:22px; font-weight:700; letter-spacing:-0.035em; line-height:1.35; color:var(--g900)}
.sub-title{margin:0 0 12px; font-size:15px; font-weight:700; letter-spacing:-0.02em}
.lead-line{margin:0 0 16px; color:var(--ink2)}
.grid-2{display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:18px; margin-bottom:6px}
.grid-2 > *{min-width:0}
.chart-card{border:1px solid var(--line); border-radius:14px; padding:16px 16px 8px; background:#fff}
.def-box{
  background:var(--g50); border:1px solid var(--g100); border-radius:14px; padding:18px 20px;
  margin-bottom:14px; font-size:14px; line-height:1.7; height:calc(100% - 14px);
}
.def-box h5{margin:0 0 8px; font-size:15px; font-weight:700; color:var(--g900)}
.def-box.warm{background:var(--amber-50); border-color:var(--amber-line)}
.def-box.warm h5{color:var(--amber-d)}
.formula-tag{
  display:inline-block; background:var(--g100); color:var(--g900); font-weight:600; font-size:13px;
  padding:8px 12px; border-radius:10px; margin-top:8px; line-height:1.5;
}
.formula-tag.warm{background:#FBE9C6; color:var(--amber-d)}
.fraction-box{
  display:inline-flex; align-items:center; flex-wrap:wrap; gap:8px; width:100%;
  background:var(--g50); border:1px solid var(--g100); border-radius:14px; padding:14px 18px;
  margin:6px 0 16px; font-size:13px; font-weight:600; color:var(--g800); line-height:1.5;
}
.fraction-box.warm{background:var(--amber-50); border-color:var(--amber-line); color:var(--amber-d)}
.fraction-box .fb-note{width:100%; margin-bottom:2px; font-size:12px; font-weight:600; color:var(--muted)}
.fraction-box .fb-foot{width:100%; margin-top:2px; font-size:12px; font-weight:400; color:var(--muted)}
.fraction{display:inline-flex; flex-direction:column; align-items:center; text-align:center; vertical-align:middle}
.fraction .num{border-bottom:1.5px solid currentColor; padding:0 6px 3px 6px}
.fraction .den{padding:3px 6px 0 6px}
.link-sentence{
  display:flex; gap:10px; align-items:flex-start; background:var(--amber-50); border:1px solid var(--amber-line);
  color:#6B4410; border-radius:12px; padding:12px 16px; margin:0 0 18px; font-size:13.5px; line-height:1.6;
}
.link-sentence::before{content:''; flex:0 0 8px; height:8px; margin-top:.55em; border-radius:50%; background:var(--amber)}
.note-small{font-size:12.5px; color:var(--muted); line-height:1.65; margin-top:10px}

/* 인사이트 박스 */
.insight-callout{margin-top:22px; background:var(--g50); border:1px solid var(--g100); border-radius:16px; padding:20px 24px 16px}
.insight-title{display:block; margin-bottom:10px; font-size:15.5px; font-weight:700; color:var(--g900); letter-spacing:-0.02em}
.insight-row{
  display:flex; gap:12px; padding:5px 0; font-size:14px; line-height:1.75; color:var(--ink2);
  animation:rise .55s var(--ease) both; animation-delay:calc(var(--i,0) * 70ms);
}
.insight-row b{color:var(--ink)}
.insight-dot{flex:0 0 7px; height:7px; margin-top:.78em; border-radius:50%; background:var(--g600)}
.insight-next{
  margin-top:12px; padding-top:12px; border-top:1px dashed var(--g200); font-size:14px; color:var(--g800);
  cursor:pointer; transition:color .2s, padding-left .3s var(--ease);
  animation:rise .55s var(--ease) both; animation-delay:calc(var(--i,0) * 70ms);
}
.insight-next:hover{color:var(--g900); padding-left:6px}

/* 표 */
.table-scroll{overflow-x:auto; overflow-y:hidden}
#random_sample_table table{
  width:100%; margin:0; border-collapse:separate; border-spacing:0; border:1px solid var(--line) !important;
  border-radius:12px; overflow:hidden; font-size:13.5px;
}
#random_sample_table table th{
  background:var(--g50); color:var(--g900); font-weight:700; font-size:13px; white-space:nowrap;
  padding:11px 10px !important; border:0 !important; border-bottom:1px solid var(--g100) !important;
}
#random_sample_table table td{
  padding:11px 10px !important; border:0 !important; border-top:1px solid #EEF3F0 !important;
  font-variant-numeric:tabular-nums; vertical-align:middle !important; background:#fff !important;
}
#random_sample_table table tbody tr:first-child td{border-top:0 !important}
#random_sample_table table tbody tr:hover td{background:var(--g50) !important}
#random_sample_table table tbody tr{animation:rise .5s var(--ease) both}
#random_sample_table table tbody tr:nth-child(2){animation-delay:.07s}
#random_sample_table table tbody tr:nth-child(3){animation-delay:.14s}
#random_sample_table table tbody tr:nth-child(4){animation-delay:.21s}
#random_sample_table table tbody tr:nth-child(5){animation-delay:.28s}
.pill{display:inline-block; padding:3px 10px; border-radius:999px; font-size:12.5px; font-weight:600; white-space:nowrap}
.pill-low{background:#FDEBE9; color:#A3231B}
.pill-ok{background:var(--g100); color:var(--g800)}
.table-head{display:flex; justify-content:space-between; align-items:center; gap:12px; margin:8px 0 12px; flex-wrap:wrap}
.table-head .sub-title{margin:0 0 8px}
.dim-row{display:flex; gap:8px; flex-wrap:wrap}
.dim-chip{
  display:inline-block; padding:3px 11px; border-radius:999px; font-size:12.5px; color:var(--ink2);
  background:var(--g50); border:1px solid var(--g100);
}
.dim-chip b{color:var(--g900); font-variant-numeric:tabular-nums}
.btn-soft{
  display:inline-flex; align-items:center; gap:8px; padding:8px 16px; border-radius:999px; font-size:13px; font-weight:600;
  color:var(--g900); background:#fff; border:1px solid var(--g200); transition:background .25s, border-color .25s, transform .2s;
}
.btn-soft:hover,.btn-soft:focus{background:var(--g50); border-color:var(--g300); color:var(--g900)}
.btn-soft:active{transform:scale(.97)}
.btn-soft svg{transition:transform .6s var(--ease)}
.btn-soft.spin svg{transform:rotate(360deg)}

/* 그래프 */
.shiny-plot-output img{display:block; max-width:100%}
.shiny-plot-output img.plot-in{animation:plotin .5s var(--ease)}
@keyframes plotin{from{opacity:.4; transform:translateY(6px)} to{opacity:1; transform:none}}
.recalculating{opacity:.45 !important; filter:saturate(.7); transition:opacity .2s ease, filter .2s ease}

/* 준비 중 화면 */
.page-block{padding-top:48px; padding-bottom:72px}
.page-head h1{margin:0 0 8px; font-size:clamp(24px,3vw,34px); font-weight:700; letter-spacing:-0.04em; color:var(--g900)}
.page-head p{margin:0 0 28px; color:var(--ink2); font-size:16px}
.empty-state{
  text-align:center; padding:72px 24px; background:#fff; border:1.5px dashed var(--g200); border-radius:20px; color:var(--g600);
}
.empty-state h4{margin:16px 0 6px; font-size:17px; font-weight:700; color:var(--ink)}
.empty-state p{margin:0; color:var(--muted); font-size:14px}
.empty-icon{animation:floaty 4s ease-in-out infinite}
@keyframes floaty{0%,100%{transform:translateY(0)} 50%{transform:translateY(-8px)}}

/* 푸터 */
.site-footer{border-top:1px solid var(--line); background:#fff; padding:28px 0; color:var(--muted); font-size:13px; line-height:1.7}
.site-footer .wrap{display:flex; justify-content:space-between; gap:16px 40px; flex-wrap:wrap}
.site-footer strong{color:var(--g900)}
#step-anchor,.app-main{scroll-margin-top:92px}

/* ---------- Data 2 ---------- */
.d2-root .d2-why{margin:0 0 20px}
.d2-root .d2-why h3{margin:0 0 6px; font-size:22px; font-weight:700; letter-spacing:-0.035em; line-height:1.35; color:var(--g900)}
.d2-root .d2-why p{margin:0; color:var(--ink2)}
.d2-root .d2-panel{
  background:#fff; border:1px solid var(--line); border-radius:20px; padding:26px 28px; margin-bottom:18px;
  box-shadow:0 1px 2px rgba(0,40,24,.04), 0 16px 36px -26px rgba(0,40,24,.25);
}
.d2-root .d2-panel h4{margin:0 0 14px; font-size:16px; font-weight:700; letter-spacing:-0.02em}
.d2-root p,.d2-root li{color:var(--ink2)}
.d2-root ul,.d2-root ol{padding-left:20px}
.d2-root li{margin-bottom:6px}
.d2-root li strong,.d2-root p strong{color:var(--ink)}
.d2-root .help-block{display:block; margin:12px 0 0; font-size:13px; line-height:1.7; color:var(--muted)}
.d2-root .shiny-text-output{margin-top:10px; font-size:14px; color:var(--ink2)}
.d2-root .help-block .shiny-text-output{margin:0}
.d2-root .control-panel .help-block,.cp-hint{margin:8px 0 0; font-size:12.5px; color:var(--muted); line-height:1.6}
.d2-root .d2-alert{
  background:var(--amber-50); border:1px solid var(--amber-line); color:#6B4410; border-radius:14px;
  padding:14px 18px; margin-bottom:18px; font-size:14px;
}
.d2-details{margin:16px 0; border:1px solid var(--g100); border-radius:14px; background:var(--g50)}
.d2-details > summary{
  cursor:pointer; list-style:none; display:flex; align-items:center; justify-content:space-between; gap:12px;
  padding:13px 18px; font-weight:600; font-size:14px; color:var(--g900); border-radius:14px; transition:background .2s;
}
.d2-details > summary::-webkit-details-marker{display:none}
.d2-details > summary::after{
  content:''; flex:0 0 auto; width:8px; height:8px; margin-right:4px; border-right:2px solid var(--g700);
  border-bottom:2px solid var(--g700); transform:rotate(45deg); transition:transform .3s var(--ease);
}
.d2-details[open] > summary::after{transform:rotate(-135deg)}
.d2-details > summary:hover{background:var(--g100)}
.d2-detail-body{padding:4px 20px 18px}
.d2-details[open] .d2-detail-body{animation:rise .45s var(--ease)}
.d2-root .table-responsive{border:0; margin:12px 0; overflow-x:auto}
.d2-root table.table{
  width:100%; margin:0; border-collapse:separate; border-spacing:0; border:1px solid var(--line) !important;
  border-radius:12px; overflow:hidden; font-size:13.5px;
}
.d2-root table.table th{
  background:var(--g50); color:var(--g900); font-weight:700; font-size:13px; white-space:nowrap;
  padding:10px 12px !important; border:0 !important; border-bottom:1px solid var(--g100) !important;
}
.d2-root table.table td{
  padding:10px 12px !important; border:0 !important; border-top:1px solid #EEF3F0 !important;
  font-variant-numeric:tabular-nums; background:#fff !important;
}
.d2-root table.table tbody tr:first-child td{border-top:0 !important}
.d2-root table.table tbody tr:hover td{background:var(--g50) !important}
.d2-root label.control-label{font-size:13.5px; font-weight:600; color:var(--ink2)}
.d2-root .form-control,.d2-root .selectize-input{
  border:1px solid var(--line); border-radius:12px; box-shadow:none; min-height:42px; padding:9px 12px; font-size:14px;
  transition:border-color .2s, box-shadow .2s;
}
.d2-root .selectize-input.focus,.d2-root .form-control:focus{border-color:var(--g500); box-shadow:0 0 0 3px rgba(23,127,87,.18)}
.d2-root .selectize-dropdown{border:1px solid var(--line); border-radius:12px; box-shadow:0 14px 30px -16px rgba(0,40,24,.4)}
.d2-root .selectize-dropdown .active{background:var(--g50); color:var(--g900)}
.d2-root .shiny-options-group{display:flex; flex-wrap:wrap; gap:8px; margin-top:6px}
.d2-root .radio-inline{
  margin:0 !important; padding:7px 16px 7px 36px !important; border:1px solid var(--g200); border-radius:999px; background:#fff;
  font-size:13.5px; font-weight:500; color:var(--ink2); cursor:pointer; position:relative;
  transition:background .2s, color .2s, border-color .2s;
}
.d2-root .radio-inline:hover{background:var(--g50)}
.d2-root .radio-inline input[type=radio]{accent-color:var(--g900)}
@supports selector(:has(*)){
  .d2-root .radio-inline{padding:7px 16px !important}
  .d2-root .radio-inline input[type=radio]{position:absolute; opacity:0; pointer-events:none}
  .d2-root .radio-inline:has(input:checked){background:var(--g900); border-color:var(--g900); color:#fff}
}
.html-widget.plot-in{animation:plotin .5s var(--ease)}
@media (max-width:860px){
  .d2-root .d2-panel{padding:20px 18px}
}

/* ---------- PCA / AI 탭 ---------- */
.d2-root ul.expl{margin:12px 0 0; font-size:14px}
.d2-root p.pca-limit{color:var(--amber-d)}
.d2-root .control-panel .radio{margin:6px 0}
.d2-root .control-panel .radio label{font-size:14px; color:var(--ink2)}
.d2-root input[type=radio]{accent-color:var(--g900)}
.d2-root .control-panel .shiny-input-container{width:100%}
.d2-root .control-panel .help-block{display:block; margin:8px 0 0; font-size:12.5px; color:var(--muted); line-height:1.6}
.d2-root .control-panel .progress{margin:6px 0; border-radius:8px}
.d2-root .control-panel .progress-bar{background:var(--g600)}
.grid-75{display:grid; grid-template-columns:minmax(0,7fr) minmax(0,5fr); gap:18px}
.grid-75 > *{min-width:0}
.d2-root .btn-soft{margin-bottom:6px}
/* AI 탭 */
.ai-quote{
  margin:0; padding:20px 24px; border:0; border-left:4px solid var(--g900); border-radius:0 14px 14px 0;
  background:var(--g50); font-size:16px; line-height:1.85; font-style:italic; color:var(--ink);
}
.d2-root p.ai-sign{margin:18px 0 0; padding-top:14px; border-top:1px solid var(--ink); color:#000; font-size:15px; font-weight:500}
.member-stack{display:grid; gap:22px}
.member-card{
  background:#fff; border:1px solid var(--line); border-radius:20px; padding:24px 28px 28px; scroll-margin-top:92px;
  box-shadow:0 1px 2px rgba(0,40,24,.04), 0 16px 36px -26px rgba(0,40,24,.28);
  animation:rise .55s var(--ease) both;
}
.member-card:nth-child(2){animation-delay:.06s}
.member-card:nth-child(3){animation-delay:.12s}
.member-card:nth-child(4){animation-delay:.18s}
.member-card:nth-child(5){animation-delay:.24s}
.member-top{
  display:flex; align-items:center; gap:16px; flex-wrap:wrap; padding-bottom:18px; margin-bottom:20px;
  border-bottom:1px solid var(--line);
}
.member-head{display:flex; align-items:center; gap:14px}
.member-name{font-size:20px; font-weight:700; letter-spacing:-0.03em}
.avatar{
  width:46px; height:46px; border-radius:50%; display:grid; place-items:center; font-weight:700; font-size:18px;
  color:var(--g900); background:var(--g100);
}
.member-body{display:grid; gap:22px}
.member-sec > h5{margin:0 0 10px; font-size:15px; font-weight:700; letter-spacing:-0.02em; color:var(--g900)}
.member-sec > h5 .en{margin-left:10px; font-size:12.5px; font-weight:500; color:var(--muted); letter-spacing:-0.01em}
.ai-text p{margin:0 0 10px; line-height:1.8}
.ai-text p:last-child{margin-bottom:0}
.d2-root code{padding:1px 6px; border-radius:6px; background:var(--g50); color:var(--g800); font-size:.9em}
.d2-root p.ai-empty{margin:0; color:var(--muted); font-size:13.5px; font-style:italic}
.ai-root{margin-top:36px; padding-bottom:64px}
@media (max-width:1180px){
  .grid-75{grid-template-columns:1fr}
}
@media (max-width:860px){
  .member-card{padding:20px 18px}
}

/* ---------- 반응형 ---------- */
@media (max-width:1180px){
  .grid-2{grid-template-columns:1fr}
}
@media (max-width:1100px){
  .app-shell{grid-template-columns:1fr}
  .app-side{position:static}
}
@media (max-width:860px){
  .wrap{padding:0 18px}
  .hero{padding:44px 0 128px}
  .flow{grid-template-columns:1fr}
  .kpi-strip{grid-template-columns:repeat(2,minmax(0,1fr))}
  .kpi:nth-child(3)::before{display:none}
  .kpi:nth-child(n+3){border-top:1px solid var(--line)}
  .step-box{padding:22px 18px}
}

/* 움직임 줄이기 설정 존중 */
@media (prefers-reduced-motion:reduce){
  *,*::before,*::after{animation-duration:.01ms !important; animation-iteration-count:1 !important; transition-duration:.01ms !important; scroll-behavior:auto !important}
}
"

# ------------------------------------------------------------------------------
# 스크립트 (JS): 숫자 카운트업 / 그래프 등장 / 단계 이동 / 스크롤 효과
# ------------------------------------------------------------------------------
app_js <- "
(function () {
  var reduce = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  var prev = {};

  function fmt(v, d) {
    return Number(v).toLocaleString('ko-KR', { minimumFractionDigits: d, maximumFractionDigits: d });
  }

  // KPI 숫자: 이전 값에서 새 값까지 부드럽게 올라가는 카운트업
  function countUp(root) {
    var els = root.querySelectorAll('.countup');
    Array.prototype.forEach.call(els, function (el) {
      var target = parseFloat(el.getAttribute('data-target'));
      var d = parseInt(el.getAttribute('data-decimals') || '0', 10);
      var key = el.getAttribute('data-key');
      var from = (prev[key] !== undefined) ? prev[key] : 0;
      prev[key] = target;
      if (reduce || !isFinite(target) || from === target) { el.textContent = fmt(target, d); return; }
      var t0 = null, dur = 900;
      function step(ts) {
        if (t0 === null) t0 = ts;
        var p = Math.min((ts - t0) / dur, 1);
        var e = 1 - Math.pow(1 - p, 3);
        el.textContent = fmt(from + (target - from) * e, d);
        if (p < 1) requestAnimationFrame(step);
      }
      requestAnimationFrame(step);
    });
  }

  function replay(el) {
    el.classList.remove('plot-in');
    void el.offsetWidth;
    el.classList.add('plot-in');
  }

  // 출력이 갱신될 때마다 실행
  $(document).on('shiny:recalculated', function (ev) {
    var t = ev.target;
    if (!t) return;
    if (t.id && t.id.indexOf('kpi_strip') !== -1) countUp(t);
    if (t.classList && t.classList.contains('html-widget')) replay(t);
    if (t.classList && t.classList.contains('shiny-plot-output')) {
      var img = t.querySelector('img');
      if (!img) return;
      if (img.complete && img.naturalWidth) { replay(img); }
      else {
        var h = function () { img.removeEventListener('load', h); replay(img); };
        img.addEventListener('load', h);
      }
    }
  });

  // 상단바 그림자 (스크롤 시)
  function onScroll() {
    var nav = document.querySelector('nav.navbar');
    if (nav) nav.classList.toggle('is-scrolled', window.scrollY > 6);
  }
  window.addEventListener('scroll', onScroll, { passive: true });
  document.addEventListener('DOMContentLoaded', onScroll);

  // 히어로 단계 카드 / 인사이트의 다음 단계 클릭 시 해당 Step 탭으로 이동
  function goto(el) {
    var v = el.getAttribute('data-goto');
    var link = document.querySelector('a[data-toggle=tab][data-value=' + v + ']');
    if (!link) return;
    $(link).tab('show');
    var anchor = link.closest('.app-main') || document.getElementById('step-anchor');
    if (anchor) anchor.scrollIntoView({ behavior: reduce ? 'auto' : 'smooth', block: 'start' });
  }
  $(document).on('click', '[data-goto]', function () { goto(this); });
  $(document).on('keydown', '[data-goto]', function (e) {
    if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); goto(this); }
  });

  // 버튼을 누르면 해당 카드(예: 팀원)로 부드럽게 스크롤
  $(document).on('click', '[data-scroll]', function () {
    var el = document.getElementById(this.getAttribute('data-scroll'));
    if (el) el.scrollIntoView({ behavior: reduce ? 'auto' : 'smooth', block: 'start' });
  });

  // 새로고침 아이콘 회전
  $(document).on('click', '#resample_btn', function () {
    var el = this;
    el.classList.remove('spin');
    void el.offsetWidth;
    el.classList.add('spin');
  });
})();
"

# ==============================================================================
# 1. UI 정의
# ==============================================================================
ui <- navbarPage(
  title = div(
    class = "brand",
    span(
      class = "brand-mark",
      HTML("<svg viewBox='0 0 24 24' width='20' height='20' fill='none' stroke='#fff' stroke-width='2' stroke-linecap='round' stroke-linejoin='round' aria-hidden='true'><path d='M12 3.2C12 3.2 5.5 10.2 5.5 14.5a6.5 6.5 0 0 0 13 0C18.5 10.2 12 3.2 12 3.2z'/></svg>")
    ),
    span(class = "brand-text", team_name, tags$small("생수 소비와 기상 데이터 분석"))
  ),
  id = "main_tabs",
  selected = "data1",
  windowTitle = team_name,
  collapsible = TRUE,
  
  header = tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "preconnect", href = "https://cdn.jsdelivr.net", crossorigin = NA),
    tags$link(
      rel = "stylesheet",
      href = "https://cdn.jsdelivr.net/gh/orioncactus/pretendard@v1.3.9/dist/web/variable/pretendardvariable-dynamic-subset.min.css"
    ),
    tags$style(HTML(app_css)),
    tags$script(HTML(app_js))
  ),
  
  footer = tags$footer(
    class = "site-footer",
    div(
      class = "wrap",
      div(HTML(paste0("<strong>", team_name, "</strong><br>&copy; 2026 ", team_name, ". All rights reserved."))),
      div("본 분석은 분석 지역 안에서의 상대 비교 결과이며,", tags$br(), "개인의 탈수나 건강 위험도를 의미하지 않습니다.")
    )
  ),
  
  # 1. PCA 탭
  tabPanel(
    "PCA", value = "pca",
    
    div(
      class = "hero",
      wave_svg("back"),
      wave_svg("front"),
      div(
        class = "wrap",
        span(class = "hero-pill rise", "신발 이미지 PCA"),
        h1(class = "rise", style = "--d:.08s", "같은 PCA인데, 입력만 다르면 무엇이 달라질까?"),
        p(class = "lead-text rise", style = "--d:.16s",
          "신발 사진을 픽셀 밝기와 윤곽 방향, 두 가지 입력으로 PCA에 넣고 K 선택, PC 해석, 성능 평가 순서로 비교합니다."),
        div(
          class = "flow",
          tags$button(
            type = "button", class = "flow-item rise", style = "--d:.26s", `data-goto` = "pca_k",
            span(class = "flow-no", "1"),
            span(class = "flow-title", "K 선택"),
            span(class = "flow-desc", "PC를 몇 개 쓰면 충분할까?")
          ),
          tags$button(
            type = "button", class = "flow-item rise", style = "--d:.34s", `data-goto` = "pca_m",
            span(class = "flow-no", "2"),
            span(class = "flow-title", "PC 해석"),
            span(class = "flow-desc", "PC 축은 무엇을 담을까?")
          ),
          tags$button(
            type = "button", class = "flow-item rise", style = "--d:.42s", `data-goto` = "pca_perf",
            span(class = "flow-no", "3"),
            span(class = "flow-title", "성능 평가"),
            span(class = "flow-desc", "어느 PCA가 더 잘 맞힐까?")
          )
        )
      )
    ),
    
    div(class = "wrap kpi-wrap", uiOutput("pca_kpi_strip")),
    div(class = "wrap", pcaUI("pca"))
  ),
  
  # 2. Data 1 탭
  tabPanel(
    "Data 1", value = "data1",
    
    # 연구 목적 히어로 배너
    div(
      class = "hero",
      wave_svg("back"),
      wave_svg("front"),
      div(
        class = "wrap",
        span(class = "hero-pill rise", "연구 목표"),
        h1(class = "rise", style = "--d:.08s", "물을 덜 마시는 지역과 시기를 찾습니다."),
        p(class = "lead-text rise", style = "--d:.16s",
          "전국 시도별 생수 소비 지수(지역 평년 대비)와 기상 데이터를 결합해, 생수 소비가 평소보다 크게 낮은 상태(저소비)를 '음수량 부족'으로 보고 아래 3단계로 분석합니다."),
        div(
          class = "flow",
          tags$button(
            type = "button", class = "flow-item rise", style = "--d:.26s", `data-goto` = "step1",
            span(class = "flow-no", "1"),
            span(class = "flow-title", "어떤 변수가 중요했을까?"),
            span(class = "flow-desc", "저소비가 생기는 기상 조건 확인")
          ),
          tags$button(
            type = "button", class = "flow-item rise", style = "--d:.34s", `data-goto` = "step2",
            span(class = "flow-no", "2"),
            span(class = "flow-title", "언제·어디서 반복되나?"),
            span(class = "flow-desc", "저소비가 몰리는 달과 이어지는 지역 확인")
          ),
          tags$button(
            type = "button", class = "flow-item rise", style = "--d:.42s", `data-goto` = "step3",
            span(class = "flow-no", "3"),
            span(class = "flow-title", "어디부터 개입할까?"),
            span(class = "flow-desc", "고위험 지역 선정 + 기온 시나리오 점검")
          )
        )
      )
    ),
    
    # 핵심 수치 (슬라이더 조작에 따라 숫자가 바뀝니다)
    div(class = "wrap kpi-wrap", uiOutput("kpi_strip")),
    
    div(
      class = "wrap",
      div(
        class = "app-shell",
        
        # 사이드: 분석 조건
        div(
          class = "app-side",
          div(
            class = "control-panel",
            h3(class = "cp-title", "분석 조건"),
            p(class = "cp-sub", "슬라이더를 조절하면 모든 분석 결과가 바로 갱신됩니다."),
            
            div(
              class = "cp-group",
              h4("1. 저소비(음수부족) 기준 설정"),
              sliderInput(
                "low_cutoff",
                "지역 평년 대비 하위 몇 %를 저소비로 정의할까요?",
                min = 15,
                max = 45,
                value = 30,
                step = 5,
                post = "%"
              )
            ),
            
            div(
              class = "cp-group",
              h4("2. 한랭기 기준 및 기온 시나리오"),
              sliderInput(
                "cold_temp",
                "한랭기 기준 (평균기온이 이 값 미만인 달):",
                min = 5, max = 20, value = 13, step = 1, post = "°C"
              ),
              sliderInput(
                "temp_delta",
                "평균기온 변화폭 (Δ°C):",
                min = -10,
                max = 10,
                value = 2.0,
                step = 0.5,
                post = "°C"
              )
            ),
            
            actionButton("reset_btn", "기본값으로 되돌리기", class = "btn-ghost")
          )
        ),
        
        # 메인: Step 0 ~ Step 3
        div(
          class = "app-main",
          div(id = "step-anchor"),
          
          tabsetPanel(
            id = "data1_subtabs",
            
            # ------------------------------------------------------------------
            # STEP 0 서브탭
            # ------------------------------------------------------------------
            tabPanel(
              title = step_tab_title("0", "데이터 개요 및 분석 기준"), value = "step0",
              div(
                class = "step-box",
                h3(class = "step-title", "Step 0. 데이터 개요 및 분석 기준 정의"),
                div(
                  class = "grid-2",
                  div(
                    class = "def-box",
                    h5("1) 평년 대비 생수 소비 지수란?"),
                    p(style = "margin-bottom: 4px;",
                      "지역마다 인구수와 매장 규모가 달라 생수 매출액(원)을 그대로 비교하면 대도시가 항상 높게 나타납니다. 이를 공정하게 비교하기 위해 각 지역의 전체 기간 평균 매출을 100으로 두고, 특정 연월의 매출이 평소 대비 어느 수준인지 비율로 환산한 지표입니다."),
                    div(class = "formula-tag", "평년 대비 생수 소비 지수 = (해당 월 생수매출 ÷ 지역 전체 평균 매출) × 100")
                  ),
                  div(
                    class = "def-box warm",
                    h5("2) 저소비(음수부족)의 정의"),
                    uiOutput("step0_low_def")
                  )
                ),
                div(
                  class = "table-head",
                  div(
                    h5(class = "sub-title", "0-1. 분석 데이터셋 미리보기 (무작위 5행)"),
                    div(
                      class = "dim-row",
                      span(class = "dim-chip", HTML(sprintf("원본 CSV 총 <b>%s</b>행 × <b>%s</b>열", format(raw_n_rows, big.mark = ","), raw_n_cols))),
                      span(class = "dim-chip", HTML(sprintf("분석에 사용 <b>%s</b>행", format(used_n_rows, big.mark = ","))))
                    )
                  ),
                  actionButton(
                    "resample_btn",
                    label = HTML("<svg viewBox='0 0 24 24' width='16' height='16' fill='none' stroke='currentColor' stroke-width='2' stroke-linecap='round' stroke-linejoin='round' aria-hidden='true'><path d='M21 12a9 9 0 1 1-2.64-6.36'/><path d='M21 3v6h-6'/></svg>다른 랜덤 5행 보기"),
                    class = "btn-soft"
                  )
                ),
                div(class = "table-scroll", tableOutput("random_sample_table"))
              )
            ),
            
            # ------------------------------------------------------------------
            # STEP 1 서브탭
            # ------------------------------------------------------------------
            tabPanel(
              title = step_tab_title("1", "중요 변수 탐색"), value = "step1",
              div(
                class = "step-box",
                h3(class = "step-title", "Step 1. 어떤 변수가 중요했을까?"),
                uiOutput("step1_intro"),
                div(
                  class = "chart-card",
                  h5(class = "sub-title", "1-1. 어떤 기상 요인이 저소비에 가장 큰 영향을 줄까? (로지스틱 회귀계수)"),
                  plotOutput("factor_plot", height = "380px")
                ),
                div(class = "note-small",
                    "읽는 법: 막대가 왼쪽(←)이면 그 요인이 클수록 저소비 위험이 줄고, 오른쪽(→)이면 위험이 커집니다. 지역 내 월별 매장 변동(상대매장지수)을 통제하고 기상 요인을 표준화했기 때문에 막대 길이로 영향의 크기를 비교할 수 있습니다."),
                div(class = "insight-callout", uiOutput("step1_insight"))
              )
            ),
            
            # ------------------------------------------------------------------
            # STEP 2 서브탭
            # ------------------------------------------------------------------
            tabPanel(
              title = step_tab_title("2", "계절성 및 지속성"), value = "step2",
              div(
                class = "step-box",
                h3(class = "step-title", "Step 2. 저소비는 언제 집중되고, 어느 지역에서 오래 가는가?"),
                div(class = "link-sentence",
                    HTML("<div><b>Step 1 → 2 연결:</b> 추운 날씨가 저소비의 핵심 조건이라면, 실제 데이터에서도 추운 달에 저소비가 몰리는지, 그리고 한 번 시작되면 다음 달까지 이어지는 지역은 어디인지 확인합니다.</div>")),
                uiOutput("step2_intro"),
                div(
                  class = "grid-2",
                  div(
                    class = "chart-card",
                    h5(class = "sub-title", "2-1. 언제 많이 생기나? (월별 저소비 발생 비율)"),
                    plotOutput("monthly_low_plot", height = "340px")
                  ),
                  div(
                    class = "chart-card",
                    h5(class = "sub-title", "2-2. 어디서 오래 가나? (지역별 저소비 지속률)"),
                    plotOutput("persistence_plot", height = "340px")
                  )
                ),
                div(class = "insight-callout", uiOutput("step2_insight"))
              )
            ),
            
            # ------------------------------------------------------------------
            # STEP 3 서브탭
            # ------------------------------------------------------------------
            tabPanel(
              title = step_tab_title("3", "개입 우선순위 및 시나리오"), value = "step3",
              div(
                class = "step-box",
                h3(class = "step-title", "Step 3. 어디부터 개입할까? (고위험 지역 선정과 기온 시나리오 점검)"),
                div(class = "link-sentence",
                    HTML("<div><b>Step 2 → 3 연결:</b> 지역 개입 순위는 고정되어 있습니다. 그렇다면 기온이 변했을 때 저소비 위험이 어떻게 달라지는지는 시뮬레이터로 점검합니다.</div>")),
                uiOutput("step3_intro"),
                div(
                  class = "grid-2",
                  div(
                    class = "chart-card",
                    h5(class = "sub-title", "3-1. 결론: 캠페인 개입 우선순위 (위쪽일수록 시급)"),
                    plotOutput("sim_bar_plot", height = "580px")
                  ),
                  div(
                    class = "chart-card",
                    h5(class = "sub-title", "3-2. 점검: 기온 변화 시 지역별 위험 변화는?"),
                    plotOutput("sim_map_plot", height = "580px")
                  )
                ),
                div(class = "insight-callout", uiOutput("step3_insight"))
              )
            )
          )
        )
      )
    )
  ),
  
  # 3. Data 2 탭
  tabPanel(
    "Data 2", value = "data2",
    
    div(
      class = "hero",
      wave_svg("back"),
      wave_svg("front"),
      div(
        class = "wrap",
        span(class = "hero-pill rise", "국민건강영양조사 2022–2024 · 65세 이상"),
        h1(class = "rise", style = "--d:.08s", "수분 섭취량이 적은 노인은 누구인가?"),
        p(class = "lead-text rise", style = "--d:.16s",
          "하루 총수분이 충분섭취량(AI)에 못 미치는 노인 집단의 인구학적·식이 특성을 탐색합니다. 24시간 회상 자료를 바탕으로 현황, 식이패턴(PCA), 보조 회귀, 3개년 검증 순서로 살펴봅니다."),
        div(
          class = "flow five",
          tags$button(
            type = "button", class = "flow-item rise", style = "--d:.26s", `data-goto` = "d2_eda",
            span(class = "flow-no", "1"),
            span(class = "flow-title", "데이터·EDA"),
            span(class = "flow-desc", "AI 미달은 어느 집단에 많을까?")
          ),
          tags$button(
            type = "button", class = "flow-item rise", style = "--d:.32s", `data-goto` = "d2_pca",
            span(class = "flow-no", "2"),
            span(class = "flow-title", "PCA"),
            span(class = "flow-desc", "식이패턴은 어떻게 다를까?")
          ),
          tags$button(
            type = "button", class = "flow-item rise", style = "--d:.38s", `data-goto` = "d2_models",
            span(class = "flow-no", "3"),
            span(class = "flow-title", "보조 회귀"),
            span(class = "flow-desc", "식이만으로 물 섭취를 설명할 수 있을까?")
          ),
          tags$button(
            type = "button", class = "flow-item rise", style = "--d:.44s", `data-goto` = "d2_validation",
            span(class = "flow-no", "4"),
            span(class = "flow-title", "3개년 검증"),
            span(class = "flow-desc", "다른 연도에도 반복될까?")
          ),
          tags$button(
            type = "button", class = "flow-item rise", style = "--d:.50s", `data-goto` = "d2_conclusion",
            span(class = "flow-no", "5"),
            span(class = "flow-title", "결론"),
            span(class = "flow-desc", "누가 저섭취이고 어디까지 설명할까?")
          )
        )
      )
    ),
    
    div(class = "wrap kpi-wrap", uiOutput("d2_kpi_strip")),
    div(class = "wrap", data2UI("data2"))
  ),
  
  # 4. AI 탭
  tabPanel(
    "AI", value = "ai",
    
    div(
      class = "hero",
      wave_svg("back"),
      wave_svg("front"),
      div(
        class = "wrap",
        span(class = "hero-pill rise", "AI Ethics, Contribution & Reflection"),
        h1(class = "rise", style = "--d:.08s", "AI를 어떻게 썼고, 각자 무엇을 했는지 기록합니다"),
        p(class = "lead-text rise", style = "--d:.16s",
          "AI 활용 윤리 서약과 팀원 5명 각자의 한 일, 성찰, 기여를 한 화면에 정리합니다. 이름을 누르면 해당 팀원으로 이동해요."),
        div(
          class = "flow five",
          lapply(seq_along(team_members), function(i) {
            tags$button(
              type = "button", class = "flow-item rise", style = sprintf("--d:%.2fs", 0.26 + 0.06 * (i - 1)),
              `data-scroll` = paste0("member-", i),
              span(class = "flow-no", substr(team_members[[i]]$name, 1, 1)),
              span(class = "flow-title", team_members[[i]]$name),
              span(class = "flow-desc", "한 일 · 성찰 · 기여")
            )
          })
        )
      )
    ),
    
    div(class = "wrap d2-root ai-root", ai_page_ui())
  )
)

# ==============================================================================
# 2. Server 정의
# ==============================================================================
server <- function(input, output, session) {
  
  # 슬라이더 기본값 복원
  observeEvent(input$reset_btn, {
    updateSliderInput(session, "low_cutoff", value = 30)
    updateSliderInput(session, "cold_temp", value = 13)
    updateSliderInput(session, "temp_delta", value = 2)
  })
  
  # PCA: 모듈 + 상단 핵심 수치
  pcaServer("pca")
  
  output$pca_kpi_strip <- renderUI({
    req(pca_ready)
    n_cat <- length(unique(pcaP$meta$category))
    div(
      class = "kpi-strip",
      kpi_item("pca_n", "카탈로그 사진", nrow(pcaX), "장", paste0(n_cat, "개 카테고리 · 64×64 흑백")),
      kpi_item("pca_pix", "픽셀 PCA 최고 정확도", round(100 * rule_pix$best, 1), "%",
               paste0("입력 4,096차원 · K=", rule_pix$best_K), decimals = 1),
      kpi_item("pca_edge", "에지 PCA 최고 정확도", round(100 * rule_edge$best, 1), "%",
               paste0("입력 768차원 · K=", rule_edge$best_K), decimals = 1),
      kpi_item("pca_k90", "분산 90%에 필요한 K",
               text = paste0("픽셀 ", na_k(pcaP$k90), " · 에지 ", na_k(pcaE$k90)), sub = "누적 설명 분산 기준")
    )
  })
  
  # Data 2: 캐시 기반 모듈 + 상단 핵심 수치
  data2Server("data2", d2)
  
  output$d2_kpi_strip <- renderUI({
    req(!is.null(d2))
    st <- d2$eda$stats[d2$eda$stats$period == "All", ]
    old <- d2$eda$age5 %>% filter(period == "All", age_band == "80+")
    latest <- d2$dims[which.max(d2$dims$year), ]
    old_txt <- paste(paste0(substr(as.character(old$sex_lab), 1, 1), " ", sprintf("%.0f%%", 100 * old$low_rate)), collapse = " · ")
    
    div(
      class = "kpi-strip",
      kpi_item("d2_n", "분석 대상 노인", st$n, "명", "2022–2024 통합 · 65세 이상"),
      kpi_item("d2_low", "총수분 AI 미달 비율", round(100 * st$low_rate, 1), "%", "성별 AI 기준 미만 (가중 비율)", decimals = 1),
      kpi_item("d2_old", "80세 이상 AI 미달", text = old_txt, sub = "성별 가중 비율"),
      kpi_item("d2_p", paste0("식품 변수 수 p (", latest$year, "년)"), latest$p, "개",
               paste0("n=", format(latest$n, big.mark = ","), if (isTRUE(latest$p_gt_n)) " · p > n 고차원 자료" else ""))
    )
  })
  
  # 1. 동적 기준이 반영된 분석 데이터셋
  analysis_data <- reactive({
    req(input$low_cutoff)
    cutoff_prob <- input$low_cutoff / 100
    
    df %>%
      group_by(시도) %>%
      mutate(
        지역평균매출 = mean(생수매출, na.rm = TRUE),
        지역평균매장수 = mean(매장수, na.rm = TRUE),
        상대소비지수 = (생수매출 / 지역평균매출) * 100,
        상대매장지수 = 매장수 / 지역평균매장수,
        음수부족여부 = factor(
          if_else(상대소비지수 <= quantile(상대소비지수, cutoff_prob, na.rm = TRUE),
                  "음수부족(저소비)", "정상소비"),
          levels = c("정상소비", "음수부족(저소비)")
        )
      ) %>%
      ungroup()
  })
  
  # 상단 핵심 수치 (기존 summary_badge 텍스트를 KPI 바로 대체)
  output$kpi_strip <- renderUI({
    dat <- analysis_data()
    n_all    <- nrow(dat)
    n_region <- length(unique(dat$시도))
    low_n    <- sum(dat$음수부족여부 == "음수부족(저소비)", na.rm = TRUE)
    low_pct  <- round(low_n / n_all * 100, 1)
    
    kpi <- kpi_item
    
    div(
      class = "kpi-strip",
      kpi("n_all", "분석 표본 수", n_all, "개", "시도별 월 단위 관측치"),
      kpi("n_region", "분석 시도", n_region, "개", paste0("전국 17개 시도 중 ", n_region, "곳")),
      kpi("low_n", "저소비 표본", low_n, "개", paste0("전체 표본의 ", low_pct, "%")),
      kpi("cutoff", "저소비 기준", input$low_cutoff, "% 이하", "지역 평년 대비 소비지수 기준", pre = "하위")
    )
  })
  
  # ----------------------------------------------------------------------------
  # STEP 0: 저소비 정의 및 랜덤 5행 미리보기
  # ----------------------------------------------------------------------------
  output$step0_low_def <- renderUI({
    tagList(
      p(style = "margin-bottom: 4px;",
        HTML(paste0(
          "각 지역별로 계산한 평년 대비 생수 소비 지수를 크기순으로 나열했을 때, ",
          "<b>하위 ", input$low_cutoff, "% 이하</b>에 해당하는 달을 '저소비(음수부족)' 상태로 정의합니다. ",
          "지수 100 미만은 평소 평균보다 생수를 덜 구매한 달을 뜻하며, 하위 ", input$low_cutoff, "% 기준은 평년 대비 소비 위축이 뚜렷한 시기를 걸러내기 위한 기준선입니다."
        ))),
      div(
        class = "formula-tag warm",
        paste0("저소비(음수부족) = 지역별 평년 대비 생수 소비 지수 하위 ", input$low_cutoff, "% 이하인 달")
      )
    )
  })
  
  random_rows <- reactive({
    input$resample_btn
    dat <- analysis_data()
    n_pick <- min(5, nrow(dat))
    dat %>%
      slice_sample(n = n_pick) %>%
      transmute(
        시도 = 시도,
        `연월(ym)` = as.character(ym),
        `평균기온(°C)` = round(평균기온, 2),
        `폭염일수(일)` = round(폭염일수, 1),
        `평균습도(%)` = round(평균습도, 1),
        `생수매출(원)` = format(round(생수매출), big.mark = ","),
        `평년 대비 소비지수` = round(상대소비지수, 1),
        `소비상태 판정` = ifelse(
          음수부족여부 == "음수부족(저소비)",
          "<span class='pill pill-low'>음수부족(저소비)</span>",
          "<span class='pill pill-ok'>정상소비</span>"
        )
      )
  })
  
  output$random_sample_table <- renderTable({
    random_rows()
  }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "s", align = "c",
  sanitize.text.function = function(x) x)
  
  # ----------------------------------------------------------------------------
  # STEP 1: 어떤 변수가 중요했을까? (로지스틱 회귀 요인 비교)
  # ----------------------------------------------------------------------------
  output$step1_intro <- renderUI({
    p(class = "lead-line", HTML("<b>기온, 폭염, 습도 중 어떤 기상 요인이 저소비에 가장 큰 영향을 주는지 확인합니다.</b> (지역별 평년 대비 상대매장지수를 통제변수로 보정)"))
  })
  
  factor_coefs <- reactive({
    dat <- analysis_data()
    req(nrow(dat) >= 20)
    
    # 평균기온과 상관계수 0.994인 최고기온평균은 다중공선성 방지를 위해 제외
    candidate_vars <- intersect(
      c("평균기온", "폭염일수", "평균습도"),
      names(dat)
    )
    req(length(candidate_vars) >= 1)
    
    has_store <- "상대매장지수" %in% names(dat)
    req_cols <- if (has_store) c("음수부족여부", candidate_vars, "상대매장지수") else c("음수부족여부", candidate_vars)
    
    scaled_dat <- dat %>%
      select(all_of(req_cols)) %>%
      na.omit()
    
    if (has_store) {
      scaled_dat <- scaled_dat %>%
        filter(상대매장지수 > 0) %>%
        mutate(log_상대매장지수 = log(상대매장지수)) %>%
        select(-상대매장지수)
    }
    
    scaled_dat <- scaled_dat %>%
      mutate(across(all_of(candidate_vars), ~ as.numeric(scale(.))))
    
    glm_fit <- glm(음수부족여부 ~ ., data = scaled_dat, family = binomial())
    
    coef_all <- coef(glm_fit)[-1]
    coef_weather <- coef_all[names(coef_all) %in% candidate_vars]
    
    data.frame(
      변수 = names(coef_weather),
      효과크기 = unname(coef_weather),
      stringsAsFactors = FALSE
    ) %>%
      filter(!is.na(효과크기)) %>%
      mutate(
        방향 = ifelse(효과크기 < 0, "클수록 위험↓", "클수록 위험↑"),
        라벨 = paste0(변수, "\n(", 방향, ")")
      )
  })
  
  output$factor_plot <- renderPlot({
    coef_df <- factor_coefs()
    req(nrow(coef_df) > 0)
    
    x_lim <- max(abs(coef_df$효과크기), na.rm = TRUE) * 1.35
    if (!is.finite(x_lim) || x_lim <= 0) x_lim <- 1
    
    ggplot(coef_df, aes(x = reorder(라벨, abs(효과크기)), y = 효과크기, fill = 효과크기 > 0)) +
      geom_col(width = 0.6, show.legend = FALSE) +
      geom_text(
        aes(label = sprintf("%+.2f", 효과크기), hjust = ifelse(효과크기 >= 0, -0.2, 1.2)),
        size = 3.6, fontface = "bold", color = ewha$ink
      ) +
      geom_hline(yintercept = 0, linetype = "dashed", color = ewha$mute) +
      coord_flip(ylim = c(-x_lim, x_lim)) +
      scale_fill_manual(values = c("TRUE" = "#D2691E", "FALSE" = ewha$g700)) +
      labs(
        title = "",
        subtitle = "← 왼쪽: 저소비 위험 감소  |  오른쪽: 저소비 위험 증가 →  (막대가 길수록 영향이 큼)",
        x = "",
        y = "영향 크기 (log 로지스틱 회귀계수)"
      ) +
      theme_ewha(base_size = 12) +
      theme(
        panel.grid.major.y = element_blank(),
        axis.text.y = element_text(face = "bold", color = ewha$ink)
      )
  })
  
  output$step1_insight <- renderUI({
    dat <- analysis_data()
    coef_df <- factor_coefs()
    req(nrow(coef_df) > 0)
    
    low_grp  <- dat %>% filter(음수부족여부 == "음수부족(저소비)")
    norm_grp <- dat %>% filter(음수부족여부 == "정상소비")
    
    top <- coef_df[which.max(abs(coef_df$효과크기)), ]
    top_dir <- ifelse(top$효과크기 < 0,
                      "클수록 저소비 위험이 줄어듭니다(= 작을수록 위험이 커집니다)",
                      "클수록 저소비 위험이 커집니다")
    
    cold_rate <- mean(dat$음수부족여부[dat$평균기온 < input$cold_temp] == "음수부족(저소비)", na.rm = TRUE) * 100
    warm_rate <- mean(dat$음수부족여부[dat$평균기온 >= input$cold_temp] == "음수부족(저소비)", na.rm = TRUE) * 100
    cold_line <- if (is.finite(cold_rate) && is.finite(warm_rate)) {
      paste0(
        "• <b>한랭기 기준:</b> 평균기온이 <b>", input$cold_temp, "°C 미만</b>인 달의 저소비 비율은 <b>",
        round(cold_rate, 1), "%</b>, ", input$cold_temp, "°C 이상인 달은 <b>", round(warm_rate, 1),
        "%</b>입니다. Step 3에서는 이 기준 미만을 '한랭기'로 봅니다.<br>"
      )
    } else {
      ""
    }
    
    campaign_line <- ""
    if (top$변수 == "평균기온" && top$효과크기 < 0) {
      campaign_line <- paste0(
        "• <b>시사점:</b> 사람들은 더울 때만 물 부족을 걱정하기 쉽지만, 실제 저소비는 <b>기온이 낮은 시기</b>에 몰립니다. <br>",
        "따라서 음수량 증진 캠페인은 한여름보다 <b>기온 하강기·한랭기</b>에 초점을 맞출 필요가 있습니다.<br>"
      )
    }
    
    render_insight(
      "Step 1 핵심 발견: 어떤 변수가 중요했을까?",
      paste0(
        "• <b>가장 영향이 큰 요인:</b> <b>", top$변수, "</b>입니다. ", top$변수, "이(가) ", top_dir, ".<br>",
        "• <b>실제 평균기온 비교:</b> 저소비 상태의 평균기온은 <b>", round(mean(low_grp$평균기온, na.rm = TRUE), 1),
        "°C</b>, 정상소비 상태는 <b>", round(mean(norm_grp$평균기온, na.rm = TRUE), 1), "°C</b>입니다.<br>",
        cold_line,
        campaign_line,
        "• <b>해석상 유의점:</b> 날씨와 저소비 사이의 <b>연관성</b>을 보여 주는 결과이며, 날씨가 원인이라고 단정하는 것은 아닙니다.<br>지역 생수 매출 기반 지표이므로 개인의 실제 수분 섭취량을 직접 측정한 값도 아닙니다.<br>",
        "<b>→ Step 2:</b> 그렇다면 실제로 저소비는 어느 달에 몰리고, 어느 지역에서 이어질까요?"
      ),
      next_goto = "step2"
    )
  })
  
  # ----------------------------------------------------------------------------
  # STEP 2: 저소비의 계절성 및 지역별 지속성 분석
  # ----------------------------------------------------------------------------
  output$step2_intro <- renderUI({
    tagList(
      p(class = "lead-line", style = "margin-bottom: 6px;",
        HTML("<b>월별 발생 비율</b>로 저소비가 집중되는 시기를, <b>연속 저소비 지속률</b>로 일시적 현상이 아니라 반복되는 지역을 가려냅니다.")),
      div(
        class = "fraction-box",
        span("저소비 지속률 (%) ="),
        div(
          class = "fraction",
          span(class = "num", "이번 달이 저소비이면서, 바로 다음 달도 연속으로 저소비인 개월 수"),
          span(class = "den", "이번 달이 저소비이면서, 바로 다음 달 데이터가 존재하는 개월 수")
        ),
        span("× 100")
      )
    )
  })
  
  # 지역-월 단위 저소비 상태 (같은 지역·월에 여러 행이 있으면 50% 이상이면 저소비 월)
  monthly_region_status <- reactive({
    dat <- analysis_data()
    req(nrow(dat) > 0)
    
    dat %>%
      mutate(
        월순번 = 연도 * 12 + 월,
        저소비값 = as.numeric(음수부족여부 == "음수부족(저소비)")
      ) %>%
      group_by(시도, 연도, 월, 월순번) %>%
      summarise(
        저소비 = mean(저소비값, na.rm = TRUE) >= 0.5,
        .groups = "drop"
      ) %>%
      arrange(시도, 월순번)
  })
  
  # 지역별 지속률 (분모/분자 포함) - Step 2, Step 3에서 공통 사용
  persistence_tbl <- reactive({
    status <- monthly_region_status()
    req(nrow(status) > 0)
    
    next_status <- status %>%
      transmute(시도, 다음월순번 = 월순번, 다음달저소비 = 저소비)
    
    status %>%
      mutate(다음월순번 = 월순번 + 1) %>%
      left_join(next_status, by = c("시도", "다음월순번")) %>%
      group_by(시도) %>%
      summarise(
        분모 = sum(저소비 & !is.na(다음달저소비), na.rm = TRUE),
        분자 = sum(저소비 & !is.na(다음달저소비) & 다음달저소비, na.rm = TRUE),
        지속률 = ifelse(분모 > 0, 분자 / 분모 * 100, NA_real_),
        .groups = "drop"
      )
  })
  
  monthly_tbl <- reactive({
    dat <- analysis_data()
    req(nrow(dat) > 0)
    dat %>%
      group_by(월) %>%
      summarise(
        저소비발생률 = mean(음수부족여부 == "음수부족(저소비)", na.rm = TRUE) * 100,
        .groups = "drop"
      )
  })
  
  # 2-1. 월별 저소비 발생 비율 (가장 높은 달을 진한 이화그린으로 강조)
  output$monthly_low_plot <- renderPlot({
    monthly_df <- monthly_tbl() %>%
      mutate(
        최고 = 저소비발생률 == max(저소비발생률, na.rm = TRUE),
        월 = factor(월, levels = 1:12, labels = paste0(1:12, "월"))
      )
    
    req(nrow(monthly_df) > 0)
    y_max <- max(monthly_df$저소비발생률, na.rm = TRUE)
    if (!is.finite(y_max) || y_max <= 0) y_max <- 1
    
    ggplot(monthly_df, aes(x = 월, y = 저소비발생률, fill = 최고)) +
      geom_col(width = 0.68, show.legend = FALSE) +
      geom_text(aes(label = paste0(round(저소비발생률, 1), "%")),
                vjust = -0.45, size = 3.1, fontface = "bold", color = ewha$ink) +
      scale_fill_manual(values = c("TRUE" = ewha$g900, "FALSE" = ewha$g300)) +
      scale_y_continuous(
        limits = c(0, y_max * 1.2),
        expand = expansion(mult = c(0, 0.02))
      ) +
      labs(
        title = "",
        subtitle = "각 월의 지역·연도 관측치 중 저소비 상태의 비율 (진한 막대: 가장 높은 달)",
        x = "",
        y = "저소비 발생 비율 (%)"
      ) +
      theme_ewha(base_size = 11) +
      theme(panel.grid.major.x = element_blank())
  })
  
  # 2-2. 지역별 지속률 (가장 높은 지역을 진한 색으로 강조)
  output$persistence_plot <- renderPlot({
    persistence_df <- persistence_tbl() %>%
      filter(is.finite(지속률)) %>%
      arrange(지속률) %>%
      mutate(최고 = 지속률 == max(지속률, na.rm = TRUE))
    
    req(nrow(persistence_df) > 0)
    y_max <- max(persistence_df$지속률, na.rm = TRUE)
    if (!is.finite(y_max) || y_max <= 0) y_max <- 1
    
    ggplot(persistence_df, aes(x = reorder(시도, 지속률), y = 지속률, fill = 최고)) +
      geom_col(width = 0.68, show.legend = FALSE) +
      geom_text(aes(label = paste0(round(지속률, 1), "% (", 분자, "/", 분모, "건)")),
                hjust = -0.1, size = 2.9, fontface = "bold", color = ewha$ink) +
      scale_fill_manual(values = c("TRUE" = ewha$amber_d, "FALSE" = "#E3B86E")) +
      coord_flip(ylim = c(0, y_max * 1.4)) +
      labs(
        title = "",
        subtitle = "저소비 월 중 다음 달에도 저소비가 이어진 비율 (괄호: 이어진 건수/전체 건수)",
        x = "",
        y = "다음 달 연속 저소비 비율 (%)"
      ) +
      theme_ewha(base_size = 10.5) +
      theme(panel.grid.major.y = element_blank())
  })
  
  output$step2_insight <- renderUI({
    monthly_df <- monthly_tbl() %>% arrange(desc(저소비발생률))
    persistence_df <- persistence_tbl() %>%
      filter(is.finite(지속률)) %>%
      arrange(desc(지속률))
    
    req(nrow(monthly_df) > 0, nrow(persistence_df) > 0)
    
    peak_month <- monthly_df[1, ]
    persistent_region <- persistence_df[1, ]
    
    render_insight(
      "Step 2 핵심 발견: 저소비가 몰리는 시기와 이어지는 지역",
      paste0(
        "• <b>집중 관리 시기:</b> step1의 발견과 같이 한랭기에 저소비가 몰리는 경향이 있습니다. <br> 그중 <b>", peak_month$월, "월</b>이 <b>",
        round(peak_month$저소비발생률, 1), "%</b>로 가장 높아, 수분 섭취 안내와 생수 접근성 점검의 우선 기간으로 고려할 수 있습니다.<br>",
        "• <b>집중 관리 지역:</b> <b>", persistent_region$시도, "</b>의 다음 달 연속 저소비 지속률이 <b>",
        round(persistent_region$지속률, 1), "%</b>(", persistent_region$분자, "/", persistent_region$분모,
        "건)로 가장 높습니다.<br>",
        "• <b>해석상 유의점:</b> 건수가 적은 지역은 우연의 영향이 클 수 있으므로 괄호와 건수를 확인하세요.<br>",
        "<b>→ Step 3:</b> 한랭기에 저소비가 잦고 오래 이어지는 지역의 개입 우선순위를 정하고, 기온이 변해도 저소비 위험이 잘 줄지 않는 지역을 점검합니다."
      ),
      next_goto = "step3"
    )
  })
  
  # ----------------------------------------------------------------------------
  # STEP 3: 개입 우선순위 + 기온 시나리오 점검
  # ----------------------------------------------------------------------------
  # 개입 우선순위 정의식(좌) + 기온 시나리오 위험 변화 정의식(우) 병렬 배치
  output$step3_intro <- renderUI({
    div(
      class = "grid-2",
      div(
        class = "fraction-box",
        div(class = "fb-note", "① 개입 우선순위 점수 정의식 (3-1 기준)"),
        span("점수 = ( 지속률 정규화 × 0.5 + "),
        div(
          class = "fraction",
          span(class = "num", "저소비 발생 개월 수"),
          span(class = "den", "한랭기 전체 개월 수")
        ),
        span("× 100 정규화 × 0.5 ) × 100")
      ),
      div(
        class = "fraction-box warm",
        div(class = "fb-note", "② 기온 시나리오 위험 변화 정의식 (3-2 기준)"),
        span("위험 변화(%p) = P(저소비 | 기온 + Δ°C) − P(저소비 | 현재 기온)"),
        div(
          class = "fb-foot",
          HTML("※ 예측 확률 P는 <b>ln(P / (1−P)) = β₀ + β₁평균기온 + β₂폭염일수 + β₃평균습도 + β₄ln(상대매장지수)</b> 로 추정")
        )
      )
    )
  })
  
  # (병합)매출+기온.csv 구조에 맞춘 로지스틱 회귀 모형
  # - 평균기온과 상관계수 0.994인 최고기온평균은 다중공선성 방지를 위해 제외
  # - 지역 규모 편향을 제거하면서 월별 매장 증감만 통제하기 위해 log(상대매장지수) 포함
  step1_glm <- reactive({
    dat <- analysis_data()
    req(nrow(dat) >= 20)
    
    weather_vars <- intersect(
      c("평균기온", "폭염일수", "평균습도"),
      names(dat)
    )
    req("평균기온" %in% weather_vars)
    
    has_store <- "상대매장지수" %in% names(dat)
    req_cols <- if (has_store) c(weather_vars, "상대매장지수") else weather_vars
    
    model_dat <- dat[complete.cases(dat[, req_cols, drop = FALSE]), ]
    if (has_store) {
      model_dat <- model_dat %>% filter(상대매장지수 > 0)
    }
    req(nrow(model_dat) >= 20)
    
    rhs_terms <- if (has_store) c(weather_vars, "log(상대매장지수)") else weather_vars
    fit <- glm(
      as.formula(paste("음수부족여부 ~", paste(rhs_terms, collapse = " + "))),
      data = model_dat,
      family = binomial()
    )
    list(fit = fit, vars = weather_vars, data = model_dat)
  })
  
  sim_results <- reactive({
    m <- step1_glm()
    model_dat <- m$data
    
    # 기온 시나리오: 추정된 회귀식에 평균기온만 Δ°C 이동한 값을 대입 (나머지 변수는 기존 값 유지)
    future_dat <- model_dat
    future_dat$평균기온 <- future_dat$평균기온 + input$temp_delta
    
    model_dat$기준확률 <- predict(m$fit, newdata = model_dat, type = "response")
    model_dat$시나리오확률 <- predict(m$fit, newdata = future_dat, type = "response")
    # 한랭기 여부는 변화 전 실제 평균기온으로 판정
    model_dat$한랭기 <- model_dat$평균기온 < input$cold_temp
    
    region_summary <- model_dat %>%
      group_by(시도) %>%
      summarise(
        한랭기관측수 = sum(한랭기, na.rm = TRUE),
        한랭기저소비빈도 = ifelse(
          한랭기관측수 > 0,
          mean(음수부족여부[한랭기] == "음수부족(저소비)") * 100,
          0
        ),
        기준위험 = ifelse(한랭기관측수 > 0, mean(기준확률[한랭기]), mean(기준확률)) * 100,
        시나리오위험 = ifelse(한랭기관측수 > 0, mean(시나리오확률[한랭기]), mean(시나리오확률)) * 100,
        .groups = "drop"
      ) %>%
      mutate(위험감소폭 = round(기준위험 - 시나리오위험, 2))
    
    persistence_summary <- persistence_tbl() %>%
      transmute(시도, 분모, 분자, 저소비지속률 = 지속률)
    
    result <- region_summary %>%
      left_join(persistence_summary, by = "시도") %>%
      mutate(
        저소비지속률 = ifelse(is.na(저소비지속률), 0, 저소비지속률),
        분모 = ifelse(is.na(분모), 0, 분모),
        분자 = ifelse(is.na(분자), 0, 분자)
      )
    
    # 0~1 정규화 (모든 지역 값이 같으면 중립값 0.5)
    scale01 <- function(x) {
      x_range <- range(x, na.rm = TRUE)
      if (!all(is.finite(x_range)) || diff(x_range) == 0) {
        return(rep(0.5, length(x)))
      }
      (x - x_range[1]) / diff(x_range)
    }
    
    result %>%
      mutate(
        지속성점수 = scale01(저소비지속률),
        한랭기점수 = scale01(한랭기저소비빈도),
        # 점수 = 한랭기 저소비 빈도 50% + 지속성 50% (기온 시나리오는 점수에 넣지 않음)
        위험점수 = round((0.50 * 지속성점수 + 0.50 * 한랭기점수) * 100, 1),
        # 기온 변화 시 위험이 상대적으로 덜 줄거나 더 커지는 지역(감소폭 하위 절반)
        위험잔존 = if (input$temp_delta != 0) {
          위험감소폭 <= median(위험감소폭, na.rm = TRUE)
        } else {
          rep(FALSE, n())
        }
      ) %>%
      arrange(desc(위험점수), desc(저소비지속률))
  })
  
  # 3-1. 개입 우선순위 (결론)
  output$sim_bar_plot <- renderPlot({
    sim_df <- sim_results()
    req(nrow(sim_df) > 0)
    
    sim_df <- sim_df %>%
      mutate(
        지역순위 = reorder(시도, 위험점수),
        라벨 = paste0(위험점수, "점")
      )
    
    x_max <- max(sim_df$위험점수, na.rm = TRUE)
    if (!is.finite(x_max) || x_max <= 0) x_max <- 1
    
    ggplot(sim_df, aes(x = 지역순위, y = 위험점수, fill = 위험점수)) +
      geom_col(width = 0.72, show.legend = FALSE) +
      geom_text(aes(label = 라벨), hjust = -0.15, size = 3.3, fontface = "bold", color = ewha$ink) +
      coord_flip(ylim = c(0, x_max * 1.18), clip = "off") +
      scale_fill_gradient(low = "#F3D9A4", high = ewha$red) +
      labs(
        title = "",
        subtitle = "",
        x = "",
        y = "개입 우선순위 점수 (0~100, 지역 간 상대평가)"
      ) +
      theme_ewha(base_size = 11) +
      theme(
        plot.margin = margin(5.5, 24, 5.5, 5.5),
        panel.grid.major.y = element_blank(),
        axis.text.y = element_text(face = "bold", color = ewha$ink)
      )
  })
  
  # 3-2. 기온 시나리오 지도: 기온 변화 시 한랭기 저소비 위험 변화 (점검)
  output$sim_map_plot <- renderPlot({
    sim_df <- sim_results() %>%
      inner_join(korea_meta, by = "시도") %>%
      mutate(
        label_txt = paste0(단축명, "\n", sprintf("%+.1f", -위험감소폭), "%p")
      )
    req(nrow(sim_df) > 0)
    
    delta_str <- sprintf("%+.1f", input$temp_delta)
    title_txt <- paste0("기온 ", delta_str, "°C 시 한랭기 저소비 위험 변화 (%p)")
    subtitle_txt <- if (input$temp_delta >= 0) {
      "빨간색 = 기온이 올라도 위험이 덜 줄어드는 지역 | 초록색 = 기온 상승으로 위험이 크게 줄어드는 지역"
    } else {
      "빨간색 = 기온 하강 시 위험이 크게 늘어나는 지역 | 초록색 = 위험 증가폭이 상대적으로 작은 지역"
    }
    
    fill_scale <- scale_fill_gradient2(
      low = "#B2182B",
      mid = "#FBEBD3",
      high = ewha$g700,
      midpoint = median(sim_df$위험감소폭, na.rm = TRUE),
      name = "위험 감소폭 (%p)"
    )
    
    map_theme <- theme_void(base_size = 12) +
      theme(
        text = element_text(color = ewha$ink),
        plot.background = element_rect(fill = "white", color = NA),
        plot.title = element_text(face = "bold", size = 14, hjust = 0.5, color = ewha$g900, margin = margin(b = 4)),
        plot.subtitle = element_text(size = 9, color = ewha$mute, hjust = 0.5, margin = margin(b = 6)),
        legend.position = "bottom",
        legend.direction = "horizontal",
        legend.key.width = unit(1.4, "cm"),
        legend.key.height = unit(0.35, "cm"),
        legend.title = element_text(size = 10, face = "bold"),
        legend.text = element_text(size = 9.5),
        plot.margin = margin(4, 4, 4, 4)
      )
    
    add_labels <- function(p) {
      if (has_ggrepel) {
        p + ggrepel::geom_label_repel(
          data = sim_df,
          aes(x = lon, y = lat, label = label_txt),
          size = 3.2, fontface = "bold", color = "#111111",
          fill = alpha("white", 0.82),
          label.size = 0.2, label.padding = unit(0.16, "lines"),
          box.padding = 0.28, point.padding = 0.1,
          min.segment.length = 0.2,
          segment.color = "#444444", segment.size = 0.35,
          max.overlaps = Inf, seed = 42
        )
      } else {
        p + geom_label(
          data = sim_df,
          aes(x = label_lon, y = label_lat, label = label_txt),
          size = 3.1, fontface = "bold", color = "#111111",
          fill = alpha("white", 0.80),
          label.size = 0.15, label.padding = unit(0.14, "lines")
        )
      }
    }
    
    if (!is.null(korea_geo) && korea_geo$type == "sf") {
      map_sf <- korea_geo$data %>%
        left_join(sim_df, by = "시도")
      
      p <- ggplot(map_sf) +
        geom_sf(aes(fill = 위험감소폭), color = "#2B3A32", linewidth = 0.45)
      
      add_labels(p) +
        coord_sf(xlim = c(125.6, 129.9), ylim = c(33.1, 38.7), expand = FALSE) +
        fill_scale +
        labs(title = title_txt, subtitle = subtitle_txt) +
        map_theme
      
    } else if (!is.null(korea_geo) && korea_geo$type == "grid") {
      # 격자 데이터(korea_geo$data)에도 lon/lat이 있어 열 이름이 겹치므로 시도 좌표 열은 제외하고 결합
      grid_plot_df <- korea_geo$data %>%
        left_join(select(sim_df, -lon, -lat, -label_lon, -label_lat), by = "시도")
      
      p <- ggplot() +
        geom_tile(data = grid_plot_df, aes(x = lon, y = lat, fill = 위험감소폭), width = 0.042, height = 0.042) +
        geom_polygon(data = korea_geo$outline, aes(x = long, y = lat, group = group),
                     fill = NA, color = "#222222", linewidth = 0.6)
      
      add_labels(p) +
        fill_scale +
        coord_fixed(ratio = 1.2, xlim = c(125.6, 129.9), ylim = c(33.1, 38.7), expand = FALSE) +
        labs(title = title_txt, subtitle = subtitle_txt) +
        map_theme
      
    } else {
      ggplot(sim_df, aes(x = reorder(시도, -위험감소폭), y = 위험감소폭, fill = 위험감소폭)) +
        geom_col() + coord_flip() + fill_scale + theme_ewha()
    }
  })
  
  output$step3_insight <- renderUI({
    sim_df <- sim_results()
    req(nrow(sim_df) >= 1)
    
    top_n <- head(sim_df, 3)
    top_reg <- sim_df[1, ]
    low_reg <- sim_df[nrow(sim_df), ]
    least_drop <- sim_df[which.min(sim_df$위험감소폭), ]
    
    top_txt <- paste0(top_n$시도, "(", top_n$위험점수, "점)", collapse = ", ")
    
    top_persist_txt <- if (top_reg$분모 > 0) {
      paste0("지속률 ", round(top_reg$저소비지속률, 1), "%, ", top_reg$분자, "/", top_reg$분모, "건")
    } else {
      "지속률을 계산할 건수 부족"
    }
    
    resid_top <- top_n %>% filter(위험잔존)
    
    scenario_line <- if (input$temp_delta == 0) {
      "• <b>기온 시나리오:</b> 기온 변화폭이 0°C라 비교할 변화가 없습니다. 사이드바에서 변화폭을 조절해 보세요.<br>"
    } else if (input$temp_delta < 0) {
      paste0(
        "• <b>기온 하강 시나리오 (", sprintf("%+.1f", input$temp_delta), "°C):</b> 기온이 더 떨어지면 한랭기 저소비 위험이 전반적으로 증가합니다. ",
        "특히 위험이 가장 크게 높아지는 지역은 <b>", least_drop$시도,
        "</b>(", sprintf("%+.1f", -least_drop$위험감소폭), "%p)로, 한파·기온 급강하 시 선제적 음수 캠페인이 필요합니다.<br>"
      )
    } else if (nrow(resid_top) > 0) {
      paste0(
        "• <b>기온이 올라도 해결되기 어려운 우선 지역:</b> 상위 3곳 중 <b>", paste(resid_top$시도, collapse = ", "),
        "</b>은(는) 기온이 +", input$temp_delta, "°C 올라도 한랭기 저소비 위험이 상대적으로 덜 줄어듭니다. ",
        "기다려서는 해결되기 어려워 캠페인이 특히 필요합니다. 위험이 가장 덜 줄어드는 지역은 <b>", least_drop$시도,
        "</b>(", sprintf("%+.1f", -least_drop$위험감소폭), "%p)입니다.<br>"
      )
    } else {
      paste0(
        "• <b>기온 시나리오:</b> 상위 3곳은 기온이 +", input$temp_delta,
        "°C 오르면 위험이 상대적으로 크게 줄어드는 편입니다. 그래도 한랭기에는 저소비가 여전히 잦으므로 한랭기 중심 캠페인이 필요합니다. 위험이 가장 덜 줄어드는 지역은 <b>",
        least_drop$시도, "</b>(", sprintf("%+.1f", -least_drop$위험감소폭), "%p)입니다.<br>"
      )
    }
    
    render_insight(
      "Step 3 핵심 결과: 어디부터 개입할까",
      paste0(
        "• <b>우선 개입 지역(상위 3곳):</b> ", top_txt, ". 1위 <b>", top_reg$시도,
        "</b>는 한랭기 저소비 빈도 ", round(top_reg$한랭기저소비빈도, 1), "%, ", top_persist_txt,
        "로 한랭기에 저소비가 잦고 오래 이어지는 지역입니다.<br>",
        scenario_line,
        "• <b>개입 시기:</b> 평균기온 ", input$cold_temp, "°C 미만의 한랭기 중, Step 2에서 저소비가 기준선을 넘어 몰린 달에 집중하는 것이 효율적입니다.<br>",
        "• <b>상대적으로 낮은 우선순위:</b> <b>", low_reg$시도, "</b>(", low_reg$위험점수,
        "점). 분석 지역 안에서의 상대 순위이며 관리가 불필요하다는 뜻은 아닙니다.<br>",
        "• <b>해석상 유의점:</b> 저소비는 지역별 하위 구간으로 정의되어 전국 전체 저소비 비율은 정의상 거의 일정합니다. 따라서 기온 시나리오는 지역 간 <b>상대 비교</b>로 읽어야 합니다. ",
        "시나리오는 Step 1 로지스틱 회귀모형(상대매장지수 통제)에서 평균기온만 Δ°C 이동해 계산했고, 폭염일수·습도·상대매장지수는 그대로 두었습니다. 지속률은 건수가 적은 지역에서 우연의 영향이 클 수 있으며, 점수는 개인의 탈수나 건강 위험도를 의미하지 않습니다."
      )
    )
  })
}

# ==============================================================================
# 3. 앱 실행
# ==============================================================================
shinyApp(ui = ui, server = server)
