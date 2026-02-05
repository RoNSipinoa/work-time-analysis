library(shiny)
library(dplyr)
library(ggplot2)
library(readxl)
library(stringr)
library(purrr)
library(tidyr)
library(RColorBrewer)
library(scales)
library(munsell)
library(showtext)
library(sysfonts)
library(showtextdb)

font_paths("Nanum_Gothic")
font_add("nanum", regular = "NanumGothic-Regular.ttf", bold = "NanumGothic-Bold.ttf")

# UI 설정 ------------
ui <- fluidPage(
  tags$head(tags$style(
    HTML(
      "
      @import url('https://fonts.googleapis.com/css2?family=Nanum+Gothic&display=swap');
      * { font-family: 'Nanum Gothic', sans-serif !important; }
      .container-fluid { max-width: 98%; }
      /* 에러 메시지 스타일 */
      .error-box {
        color: #721c24;
        background-color: #f8d7da;
        border-color: #f5c6cb;
        padding: 10px;
        margin-top: 10px;
        margin-bottom: 10px;
        border: 1px solid transparent;
        border-radius: .25rem;
      }
    "
    )
  )),
  titlePanel("업무시간 분석"),
  mainPanel(
    fileInput(
      "files",
      "엑셀 파일들을 선택하세요 (다중 선택 가능)",
      multiple = TRUE,
      accept = c(".xlsx")
    ),
    helpText("파일명에서 이름을 추출하므로 파일명을 '이름.xlsx'로 끝나도록 설정해주세요."),
    
    # 에러 메시지를 표시할 공간 (문제가 있는 파일이 있을 때만 보임)
    uiOutput("error_display"),
    
    tabsetPanel(
      tabPanel("인원별 작업시간", plotOutput("barPlot1")),
      tabPanel("분류별 상세시간", uiOutput("dynamicPlot2UI")),
      tabPanel("단위 소요시간", uiOutput("dynamicPlot3UI"))
    )
  )
)


# Server 설정 ------------------
server <- function(input, output) {
  showtext_auto()
  
  my_palette <- colorRampPalette(brewer.pal(12, "Paired"))(26)
  
  # 1. 파일 업로드 및 데이터 처리 -----------------
  # 에러 메시지를 저장할 리액티브 값
  upload_errors <- reactiveVal(character(0))
  
  # 데이터를 합치기 전에 리스트 형태로 먼저 처리합니다.
  processed_files <- reactive({
    req(input$files)
    
    # 에러 로그 초기화
    upload_errors(character(0))
    
    input$files %>%
      purrr::pmap(function(datapath, name, ...) {
        user_name <- stringr::str_extract(name, ".{3}(?=\\.xlsx)")
        
        # 1. 파일 읽기 시도 (모두 텍스트로 읽음)
        raw_data <- tryCatch({
          readxl::read_excel(datapath, col_types = "text")
        }, error = function(e) {
          return(NULL)
        })
        
        # 2. 읽기 실패 또는 빈 파일 체크
        if (is.null(raw_data) || nrow(raw_data) == 0) {
          return(list(
            success = FALSE,
            file = name,
            msg = "파일을 읽을 수 없거나 비어있습니다."
          ))
        }
        
        # 3. 필수 컬럼 체크
        required_cols <- c("시간변환", "분류", "비고")
        missing_cols <- setdiff(required_cols, names(raw_data))
        
        if (length(missing_cols) > 0) {
          return(list(
            success = FALSE,
            file = name,
            msg = paste0("필수 컬럼 누락: ", paste(missing_cols, collapse = ", "))
          ))
        }
        
        # 4. 데이터 정제
        processed_df <- raw_data %>%
          select(all_of(required_cols)) %>%
          tidyr::fill(everything(), .direction = "down") %>%
          mutate(
            시간변환 = suppressWarnings(as.numeric(시간변환)),
            시간변환 = ifelse(is.na(시간변환), 0, round(시간변환 * 60, 0)),
            이름 = user_name
          ) %>%
          filter(시간변환 > 0) %>%
          mutate(
            task_count = str_count(분류, "[,/]") + 1,
            # 쉼표가 있으면 여러 업무를 동시에 진행한 것
            시간변환 = round(시간변환 / task_count, 0)
          ) %>%
          tidyr::separate_rows(분류, sep = "[,/]") %>%
          mutate(분류 = str_trim(분류)) %>%
          mutate(
            분류 = case_when(
              str_detect(분류, "회의") ~ "회의",
              str_detect(분류, "최종|여백|싱크|대조") ~ "최종본 작업",
              str_detect(분류, "교재|가안|1검|2검|3검|변환|Ai검") &
                !str_detect(분류, "QnA|Q&A|정오") ~ "교재작업",
              str_detect(분류, "기타|출처|분류") ~ "기타업무",
              str_detect(분류, "총괄") ~ "총괄",
              str_detect(분류, "배정|공지|논의|피드백|소통|시트|인수인계|워터마크") ~ "배정/관리",
              str_detect(분류, "필기") ~ "필기노트",
              str_detect(분류, "Q&A|QnA|질문") ~ "Q&A",
              str_detect(분류, "정오") ~ "정오표",
              str_detect(분류, "일러") ~ "일러스트",
              str_detect(분류, "타임라인") ~ "타임라인",
              TRUE ~ "기타업무"
            )
          )
        
        
        return(list(success = TRUE, data = processed_df))
      })
  })
  
  # 2. 최종 병합 데이터 생성-------------
  combined_data <- reactive({
    req(processed_files())
    
    results <- processed_files()
    
    # 에러가 난 파일들만 추출해서 저장
    errors <- results %>%
      purrr::keep(~ !.x$success) %>%
      purrr::map_chr(~ paste0("⚠️ [", .x$file, "] : ", .x$msg))
    
    upload_errors(errors) # 에러 메시지 업데이트
    
    # 성공한 데이터만 합치기
    results %>%
      purrr::keep(~ .x$success) %>%
      purrr::map_dfr(~ .x$data)
  })
  
  output$error_display <- renderUI({
    errs <- upload_errors()
    if (length(errs) == 0)
      return(NULL) # 에러 없으면 숨김
    
    # 에러가 있으면 빨간 박스에 출력
    div(
      class = "error-box",
      h4("다음 파일들에서 문제가 발생하여 제외되었습니다:", style = "margin-top: 0; font-weight: bold;"),
      HTML(paste(errs, collapse = "<br/>"))
    )
  })
  
  large_theme <- theme_minimal(base_size = 18, base_family = "nanum") +
    theme(text = element_text(family = "nanum"),
          plot.title = element_text(face = "bold", size = 22))
  
  # 3. 인원별 작업시간 그래프 -----------------
  output$barPlot1 <- renderPlot({
    showtext_begin()
    req(combined_data())
    df <- combined_data()
    if (nrow(df) == 0)
      return(NULL)
    
    
    summed_df <- df %>% group_by(분류, 이름) %>% summarize(시간합 = sum(시간변환), .groups = "drop")
    
    p <- ggplot(summed_df, aes(x = 이름, y = 시간합, fill = 분류)) +
      geom_bar(stat = 'identity') +
      geom_text(
        aes(label = 시간합),
        size = 3,
        position = position_stack(vjust = 0.5),
        family = 'nanum'
      ) +
      labs(title = "인원별 작업시간", y = "시간(단위: 분)") +
      scale_fill_brewer(palette = "Paired") +
      large_theme
    
    print(p)
    showtext_end()
  })
  
  # 4. 분류별 인원 작업시간 그래프 --------------
  output$barPlot2 <- renderPlot({
    showtext_begin()
    req(combined_data())
    df <- combined_data()
    if (nrow(df) == 0)
      return(NULL)
    
    summed_df <- df %>% group_by(분류, 이름) %>% summarize(시간합 = sum(시간변환), .groups = "drop")
    
    p <- ggplot(summed_df, aes(
      x = 시간합,
      y = reorder(이름, 시간합),
      label = 시간합,
      fill = 이름
    )) +
      geom_col() +
      geom_text(size = 4,
                hjust = -0.1,
                family = 'nanum') +
      facet_wrap(~ 분류,
                 ncol = 1,
                 axes = "all",
                 axis.labels = "all_x") +
      labs(title = "분류별 인원 작업시간 (단위: 분)", x = '시간(단위: 분)', y = '이름') +
      scale_fill_manual(values = my_palette) +
      large_theme +
      theme(legend.position = "none")
    
    print(p)
    showtext_end()
  })
  
  # 길이가 반응적으로 길어지도록 설정함
  output$dynamicPlot2UI <- renderUI({
    req(combined_data())
    df <- combined_data()
    if (nrow(df) == 0)
      return(NULL)
    
    # 분류 개수 센 다음 하나당 높이 400px씩 배정
    n_categories <- length(unique(combined_data()$분류))
    plot_height <- n_categories * 400
    
    plotOutput("barPlot2", height = paste0(plot_height, "px"))
  })
  
  # 5. 단위 소요시간 히스토그램 ------------
  output$histPlot <- renderPlot({
    req(combined_data())
    df <- combined_data()
    if (nrow(df) == 0)
      return(NULL)
    
    showtext_begin()
    df <- combined_data()
    
    unit_time_df <- df %>%
      filter(str_detect(비고, "\\d문제") & 분류 == "교재작업") %>%
      mutate(문제수 = str_extract_all(비고, "\\d+(?=문제)") %>% map_dbl( ~ sum(as.numeric(.x))),
             단위소요시간 = 시간변환 / 문제수) %>%
      group_by(이름) %>%
      mutate(평균소요시간 = mean(단위소요시간))
    
    # 인원 단위작업시간 histogram
    p <- ggplot(unit_time_df, aes(x = 단위소요시간, fill = 이름)) +
      geom_histogram(bins = 10) +
      geom_vline(aes(xintercept = 평균소요시간), lwd = 1) +
      geom_text(
        aes(
          x = 평균소요시간,
          y = Inf,
          label = paste0("평균: ", round(평균소요시간, 1))
        ),
        # 소수점 1자리 반올림
        size = 6,
        vjust = 2,
        hjust = -0.2,
        family = 'nanum'
      ) +
      labs(title = '1문제당 단위 소요시간', subtitle = "x축: 단위소요시간(단위: 분 / 문제), y축: 빈도", x = "단위소요시간(단위: 분 / 문제)", y = "빈도") +
      scale_fill_manual(values = my_palette) +
      facet_wrap(
        ~ 이름,
        ncol = 1,
        axes = "all",
        axis.labels = "all_x",
        scales = "free"
      ) +
      large_theme +
      theme(
        legend.position = "none",
        strip.background = element_blank(),
        strip.placement = "outside"
      )
    
    print(p)
    showtext_end()
  })
  
  output$dynamicPlot3UI <- renderUI({
    req(combined_data())
    
    df <- combined_data()
    
    if (nrow(df) == 0)
      return(NULL)
    
    # 이름 센 다음 하나당 높이 200px씩 배정
    n_names <- length(unique(combined_data()$이름))
    plot_height <- n_names * 200
    
    plotOutput("histPlot", height = paste0(plot_height, "px"))
  })
}

shinyApp(ui, server)