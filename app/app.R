library(shiny)
library(dplyr)
library(ggplot2)
library(readxl)
library(stringr)
library(purrr)
library(RColorBrewer)
library(scales) 
library(munsell) 

# UI 설정
ui <- fluidPage(
  titlePanel("업무시간 분석"),
    mainPanel(
      fileInput("files", "엑셀 파일들을 선택하세요 (다중 선택 가능)", 
                  multiple = TRUE, accept = c(".xlsx")),
      helpText("파일명에서 이름을 추출하므로 파일명을 '이름.xlsx'로 끝나도록 설정해주세요."),
      tabsetPanel(
        tabPanel("인원별 작업시간", plotOutput("barPlot1")),
        tabPanel("분류별 상세시간", plotOutput("barPlot2")),
        tabPanel("단위 소요시간", plotOutput("histPlot"))
    )
  )
)


# Server 설정
server <- function(input, output) {
  
  # 1. 파일 업로드 및 데이터 병합 로직
  combined_data <- reactive({
    req(input$files)
    
    # 여러 파일을 읽어서 하나로 합침
    input$files %>%
      purrr::pmap_dfr(function(datapath, name, ...) {
        # 파일명에서 확장자 제거하여 이름 추출
        user_name <- stringr::str_extract(name, ".{3}(?=\\.xlsx)")
        
        readxl::read_excel(datapath) %>%
          select(시간변환, 분류, 비고) %>%
          mutate(
            시간변환 = 60 * as.numeric(시간변환),
            이름 = user_name
          ) %>%
          filter(시간변환 > 0)
      })
  })
  
  large_theme <- theme_minimal(base_size = 18) + 
    theme(plot.title = element_text(face = "bold", size = 22),
          axis.title = element_text(face = "bold"),
          strip.text = element_text(size = 16, face = "bold"))
  
  # 2. 인원별 작업시간 그래프
  output$barPlot1 <- renderPlot({
    df <- combined_data()
    summed_df <- df %>% group_by(분류, 이름) %>% summarize(시간합 = sum(시간변환), .groups = "drop")
    
    ggplot(summed_df, aes(x = 이름, y = 시간합, fill = 분류)) +
      geom_bar(stat='identity') +
      geom_text(aes(label = 시간합), size = 3, position = position_stack(vjust = 0.5)) + 
      labs(title = "인원별 작업시간", y = "시간변환(단위: 분)") +
      scale_fill_brewer(palette = "YlGnBu") +
      theme_minimal()
  })
  
  # 3. 분류별 인원 작업시간 그래프
  output$barPlot2 <- renderPlot({
    df <- combined_data()
    summed_df <- df %>% group_by(분류, 이름) %>% summarize(시간합 = sum(시간변환), .groups = "drop")
    
    ggplot(summed_df, aes(x = 시간합, y = 이름, label = 시간합, fill = 이름)) +
      geom_col() +
      geom_text(size = 3, hjust = 0) +
      facet_grid(rows = vars(분류)) +
      labs(title = "분류별 인원 작업시간", x = '시간변환(단위: 분)') +
      scale_fill_brewer(palette = "YlGnBu") +
      theme_minimal() +
      theme(legend.position = "none")
  })
  
  # 4. 단위 소요시간 히스토그램
  output$histPlot <- renderPlot({
    df <- combined_data()
    
    unit_time_df <- df %>% 
      filter(str_detect(비고, "\\d문제") & 분류 == "교재작업") %>%
      mutate(문제수 = str_extract_all(비고, "\\d+(?=문제)") %>% map_dbl(~ sum(as.numeric(.x))), 단위소요시간 = 시간변환 / 문제수) %>%
      group_by(이름) %>%
      mutate(평균소요시간 = mean(단위소요시간))
    
    # 인원 단위작업시간 histogram
    ggplot(unit_time_df, aes(x = 단위소요시간, fill = 이름)) +
      geom_histogram(bins = 10) +
      geom_vline(aes(xintercept = 평균소요시간), lwd = 1) +
      geom_text(aes(x = 평균소요시간, 
                    y = Inf, 
                    label = round(평균소요시간, 1)), # 소수점 1자리 반올림
                vjust = 2,           # 위쪽 끝에서 약간 아래로 내림
                hjust = -0.2) +        # 선의 오른쪽으로 약간 옮김
      labs(title = '1문제당 단위 소요시간', y = "빈도") +
      scale_fill_brewer(palette = "YlGnBu") +
      facet_wrap(~이름) + 
      theme_minimal() +
      theme(legend.position = "none")
  })
}

shinyApp(ui, server)