# Load required libraries
library(shiny)
library(shinydashboard)
library(DT)
library(jsonlite)
library(pdftools)
library(reticulate)
library(gemini.R)

# Helper function to process PDF with Markitup fallback
process_pdf <- function(file_path) {
  tryCatch({
    # Try using Markitup via reticulate
    py_run_string("
import markitup
def extract_pdf_text(file_path):
    return markitup.markitup(file_path)
    ")
    text <- py$extract_pdf_text(file_path)
    return(text)
  }, error = function(e) {
    # Fallback to pdftools
    message("Markitup unavailable, using pdftools fallback")
    text <- pdf_text(file_path)
    return(paste(text, collapse = "\n"))
  })
}

# Helper function to chunk text
chunk_text <- function(text, chunk_size = 500) {
  words <- strsplit(text, "\\s+")[[1]]
  chunks <- list()
  
  for(i in seq(1, length(words), by = chunk_size)) {
    end_idx <- min(i + chunk_size - 1, length(words))
    chunk <- paste(words[i:end_idx], collapse = " ")
    chunks <- append(chunks, chunk)
  }
  
  return(chunks)
}

# Helper function to generate quiz questions via Gemini
generate_quiz_questions <- function(text_chunk) {
  prompt <- paste0(
    "Based on the following text, generate exactly 3 quiz questions in JSON format. ",
    "Include both multiple choice questions (with 4 options each) and true/false questions. ",
    "Format as a JSON array with objects containing: 'question', 'type' ('mcq' or 'tf'), ",
    "'options' (array for mcq, null for tf), 'correct_answer' (index for mcq, boolean for tf). ",
    "Text: ", text_chunk
  )
  
  tryCatch({
    response <- gemini(prompt)
    
    # Extract JSON from response if wrapped in markdown
    json_text <- response
    if(grepl("```json", response)) {
      json_text <- gsub(".*```json\\s*", "", response)
      json_text <- gsub("```.*", "", json_text)
    }
    
    questions <- fromJSON(json_text)
    return(questions)
  }, error = function(e) {
    message("Error generating questions: ", e$message)
    return(NULL)
  })
}

# Helper function to render questions as Shiny UI
render_questions_ui <- function(questions) {
  if(is.null(questions) || length(questions) == 0) {
    return(div("No questions generated."))
  }
  
  ui_elements <- list()
  
  for(i in 1:nrow(questions)) {
    q <- questions[i, ]
    question_id <- paste0("q_", i)
    
    if(q$type == "mcq") {
      choices <- setNames(1:length(q$options[[1]]), q$options[[1]])
      ui_elements[[i]] <- div(
        class = "question-container",
        h4(paste0(i, ". ", q$question)),
        radioButtons(
          inputId = question_id,
          label = NULL,
          choices = choices,
          selected = character(0)
        ),
        tags$input(type = "hidden", id = paste0(question_id, "_correct"), value = q$correct_answer)
      )
    } else if(q$type == "tf") {
      ui_elements[[i]] <- div(
        class = "question-container",
        h4(paste0(i, ". ", q$question)),
        radioButtons(
          inputId = question_id,
          label = NULL,
          choices = list("True" = TRUE, "False" = FALSE),
          selected = character(0)
        ),
        tags$input(type = "hidden", id = paste0(question_id, "_correct"), value = tolower(q$correct_answer))
      )
    }
  }
  
  return(div(ui_elements))
}

# Helper function to generate standalone HTML
generate_standalone_html <- function(questions) {
  if(is.null(questions) || length(questions) == 0) {
    return("<html><body><h1>No questions available</h1></body></html>")
  }
  
  # Generate HTML questions
  html_questions <- ""
  for(i in 1:nrow(questions)) {
    q <- questions[i, ]
    
    if(q$type == "mcq") {
      options_html <- ""
      for(j in 1:length(q$options[[1]])) {
        options_html <- paste0(options_html, sprintf(
          '<label><input type="radio" name="q_%d" value="%d"> %s</label><br>',
          i, j, q$options[[1]][j]
        ))
      }
      html_questions <- paste0(html_questions, sprintf(
        '<div class="question" data-correct="%d"><h3>%d. %s</h3>%s</div>',
        q$correct_answer, i, q$question, options_html
      ))
    } else if(q$type == "tf") {
      html_questions <- paste0(html_questions, sprintf(
        '<div class="question" data-correct="%s">
          <h3>%d. %s</h3>
          <label><input type="radio" name="q_%d" value="true"> True</label><br>
          <label><input type="radio" name="q_%d" value="false"> False</label><br>
        </div>',
        tolower(q$correct_answer), i, q$question, i, i
      ))
    }
  }
  
  html_template <- paste0('
<!DOCTYPE html>
<html>
<head>
    <title>Quiz</title>
    <style>
        body { font-family: Arial, sans-serif; margin: 20px; }
        .question { margin-bottom: 20px; padding: 15px; border: 1px solid #ccc; border-radius: 5px; }
        .question h3 { margin-top: 0; }
        .question label { display: block; margin: 5px 0; cursor: pointer; }
        .question input[type="radio"] { margin-right: 8px; }
        #submit-btn, #reset-btn { 
            background-color: #007bff; color: white; border: none; 
            padding: 10px 20px; margin: 10px 5px 0 0; border-radius: 5px; cursor: pointer; 
        }
        #reset-btn { background-color: #6c757d; }
        #submit-btn:hover { background-color: #0056b3; }
        #reset-btn:hover { background-color: #545b62; }
        #results { margin-top: 20px; padding: 15px; border-radius: 5px; }
        .correct { background-color: #d4edda; border: 1px solid #c3e6cb; }
        .incorrect { background-color: #f8d7da; border: 1px solid #f5c6cb; }
    </style>
</head>
<body>
    <h1>Quiz</h1>
    <form id="quiz-form">
        ', html_questions, '
        <button type="button" id="submit-btn">Submit Quiz</button>
        <button type="button" id="reset-btn">Reset</button>
    </form>
    <div id="results"></div>

    <script>
        document.getElementById("submit-btn").addEventListener("click", function() {
            const questions = document.querySelectorAll(".question");
            let score = 0;
            let total = questions.length;
            let results = "<h2>Results</h2>";
            
            questions.forEach(function(question, index) {
                const correctAnswer = question.dataset.correct;
                const selectedInput = question.querySelector("input[type=radio]:checked");
                const questionNumber = index + 1;
                
                if (selectedInput) {
                    const selectedValue = selectedInput.value;
                    if (selectedValue == correctAnswer) {
                        score++;
                        question.className = "question correct";
                        results += "<p>Question " + questionNumber + ": Correct ✓</p>";
                    } else {
                        question.className = "question incorrect";
                        results += "<p>Question " + questionNumber + ": Incorrect ✗</p>";
                    }
                } else {
                    question.className = "question incorrect";
                    results += "<p>Question " + questionNumber + ": No answer selected ✗</p>";
                }
            });
            
            const percentage = Math.round((score / total) * 100);
            results += "<h3>Score: " + score + "/" + total + " (" + percentage + "%)</h3>";
            document.getElementById("results").innerHTML = results;
        });
        
        document.getElementById("reset-btn").addEventListener("click", function() {
            document.getElementById("quiz-form").reset();
            document.querySelectorAll(".question").forEach(function(q) {
                q.className = "question";
            });
            document.getElementById("results").innerHTML = "";
        });
    </script>
</body>
</html>')
  
  return(html_template)
}

# Define UI
ui <- dashboardPage(
  dashboardHeader(title = "PDF Quiz Generator"),
  dashboardSidebar(disable = TRUE),
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .question-container {
          margin-bottom: 20px;
          padding: 15px;
          border: 1px solid #ddd;
          border-radius: 5px;
          background-color: #f9f9f9;
        }
        .question-container h4 {
          margin-top: 0;
          color: #333;
        }
        .content-wrapper, .right-side {
          background-color: #fff;
        }
      "))
    ),
    
    fluidRow(
      box(
        title = "Upload PDF", status = "primary", solidHeader = TRUE, width = 12,
        fileInput("pdf_file", "Choose PDF File", accept = ".pdf"),
        actionButton("generate_quiz", "Generate Quiz", class = "btn-primary"),
        br(), br(),
        conditionalPanel(
          condition = "output.quiz_generated == true",
          downloadButton("download_quiz", "Download Standalone HTML Quiz", class = "btn-success")
        )
      )
    ),
    
    fluidRow(
      box(
        title = "Quiz Preview", status = "info", solidHeader = TRUE, width = 12,
        uiOutput("quiz_preview")
      )
    )
  )
)

# Define server logic
server <- function(input, output, session) {
  values <- reactiveValues(
    quiz_questions = NULL,
    quiz_generated = FALSE
  )
  
  # Generate quiz when button is clicked
  observeEvent(input$generate_quiz, {
    req(input$pdf_file)
    
    withProgress(message = 'Processing PDF...', value = 0, {
      tryCatch({
        # Process PDF
        incProgress(0.2, detail = "Extracting text from PDF")
        pdf_text <- process_pdf(input$pdf_file$datapath)
        
        if(is.null(pdf_text) || nchar(trimws(pdf_text)) == 0) {
          showNotification("Error: Could not extract text from PDF", type = "error")
          return()
        }
        
        # Chunk text
        incProgress(0.3, detail = "Chunking text")
        text_chunks <- chunk_text(pdf_text)
        
        # Generate questions for each chunk
        all_questions <- data.frame()
        
        for(i in seq_along(text_chunks)) {
          incProgress(0.4 + (0.4 * i / length(text_chunks)), 
                      detail = paste("Generating questions for chunk", i, "of", length(text_chunks)))
          
          chunk_questions <- generate_quiz_questions(text_chunks[i])
          
          if(!is.null(chunk_questions) && nrow(chunk_questions) > 0) {
            all_questions <- rbind(all_questions, chunk_questions)
          }
          
          # Limit to prevent too many API calls
          if(nrow(all_questions) >= 15) break
        }
        
        if(nrow(all_questions) == 0) {
          showNotification("Error: No quiz questions could be generated", type = "error")
          return()
        }
        
        values$quiz_questions <- all_questions
        values$quiz_generated <- TRUE
        
        showNotification(paste("Generated", nrow(all_questions), "quiz questions!"), type = "success")
        
      }, error = function(e) {
        showNotification(paste("Error processing PDF:", e$message), type = "error")
      })
    })
  })
  
  # Render quiz preview
  output$quiz_preview <- renderUI({
    req(values$quiz_questions)
    render_questions_ui(values$quiz_questions)
  })
  
  # Output for conditional panel
  output$quiz_generated <- reactive({
    return(values$quiz_generated)
  })
  outputOptions(output, "quiz_generated", suspendWhenHidden = FALSE)
  
  # Download handler for standalone HTML
  output$download_quiz <- downloadHandler(
    filename = function() {
      paste0("quiz_", Sys.Date(), ".html")
    },
    content = function(file) {
      html_content <- generate_standalone_html(values$quiz_questions)
      writeLines(html_content, file)
    }
  )
}

# Run the application
shinyApp(ui = ui, server = server)