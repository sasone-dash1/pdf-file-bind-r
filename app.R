library(shiny)
library(pdftools)
library(qpdf)

ui <- fluidPage(
  titlePanel("PDFファイルのページを選んで結合するツール"),
  
  h3("1つ目のPDFファイル"),
  fileInput("file1", "PDFファイルをアップロードしてください", accept = ".pdf"),
  numericInput("st1", "開始ページ", value = 1, min = 1),
  numericInput("en1", "終了ページ", value = 1, min = 1),
  
  h3("2つ目のPDFファイル"),
  fileInput("file2", "PDFファイルをアップロードしてください", accept = ".pdf"),
  numericInput("st2", "開始ページ", value = 1, min = 1),
  numericInput("en2", "終了ページ", value = 1, min = 1),
  
  actionButton("merge", "PDFを結合する"),
  br(), br(),
  uiOutput("download_ui"),
  verbatimTextOutput("status")
)

server <- function(input, output, session) {
  # PDF出力ファイルのパスを保持する reactive 変数
  pdf_output_file <- reactiveVal(NULL)
  
  # PDF1 ページ数を読み取り、max を設定
  observeEvent(input$file1, {
    req(input$file1)
    info1 <- pdf_info(input$file1$datapath)
    updateNumericInput(session, "st1", max = info1$pages, value = 1)
    updateNumericInput(session, "en1", max = info1$pages, value = info1$pages)
  })
  
  # PDF2 ページ数を読み取り、max を設定
  observeEvent(input$file2, {
    req(input$file2)
    info2 <- pdf_info(input$file2$datapath)
    updateNumericInput(session, "st2", max = info2$pages, value = 1)
    updateNumericInput(session, "en2", max = info2$pages, value = info2$pages)
  })
  
  # downloadHandler は先に定義しておく（renderUIより先）
  output$download <- downloadHandler(
    filename = function() {
      paste0("merged_", format(Sys.time(), "%Y%m%dT%H%M"), ".pdf")
    },
    content = function(file) {
      file.copy(pdf_output_file(), file)
    }
  )
  
  # 結合処理
  observeEvent(input$merge, {
    req(input$file1, input$file2)
    
    if (input$st1 > input$en1 || input$st2 > input$en2) {
      output$status <- renderText("開始ページは終了ページ以下にしてください。")
      return()
    }
    
    pages1 <- input$st1:input$en1
    pages2 <- input$st2:input$en2
    
    temp1 <- tempfile(fileext = ".pdf")
    temp2 <- tempfile(fileext = ".pdf")
    output_file <- tempfile(fileext = ".pdf")
    
    tryCatch({
      pdf_subset(input$file1$datapath, pages = pages1, output = temp1)
      pdf_subset(input$file2$datapath, pages = pages2, output = temp2)
      pdf_combine(c(temp1, temp2), output = output_file)
      
      # パスを reactiveVal に保存
      pdf_output_file(output_file)
      
      output$status <- renderText("結合されたファイルを生成しました。")
      output$download_ui <- renderUI({
        downloadButton("download", "ダウンロード")
      })
      
    }, error = function(e) {
      output$status <- renderText(paste("エラー:", e$message))
    })
  })
  
  # セッション終了時にアプリを停止
  session$onSessionEnded(function() {
    stopApp()
  })
}
# アプリ起動
shinyApp(ui=ui,server=server) 
