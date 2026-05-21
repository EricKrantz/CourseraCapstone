library(shiny)
library(here)
library(tidyverse)
library(tidytext)
library(fst)
library(waiter)

n1 <- NULL

pred_word <- function(my_words) {
    # my_words: character vector. Function will predict the next word from this input
    # Separate words from input

    thewords <- tail(strsplit(my_words, " ")[[1]], 4)
    nlen <- length(thewords)

    if(nlen == 4) {
        theword1 <- thewords[1]
        theword2 <- thewords[2]
        theword3 <- thewords[3]
        theword4 <- thewords[4]
        res <- subset(n5,
                      word1 == theword1 &
                          word2 == theword2 &
                          word3 == theword3 &
                          word4 == theword4)
        if (nrow(res) > 0) {
            return(res[1, ]) # Highest frequency 5gram
        } else {
            thewords <- thewords[2:4]
            nlen = 3
        }
    }

    if(nlen == 3) {
        theword1 <- thewords[1]
        theword2 <- thewords[2]
        theword3 <- thewords[3]
        res <- subset(n4,
                      word1 == theword1 &
                          word2 == theword2 &
                          word3 == theword3)
        if (nrow(res) > 0) {
            return(res[1, ]) # Highest frequency 4gram
        } else {
            thewords <- thewords[2:3]
            nlen = 2
        }
    }

    if(nlen == 2) {
        theword1 <- thewords[1]
        theword2 <- thewords[2]
        res <- subset(n3,
                      word1 == theword1 &
                          word2 == theword2)
        if (nrow(res) > 0) {
            return(res[1, ]) # Highest frequency 3gram
        } else {
            thewords <- thewords[2]
            nlen = 1
        }
    }

    if(nlen == 1) {
        theword1 <- thewords[1]
        res <- subset(n2,
                      word1 == theword1)
        if (nrow(res) > 0) {
            return(res[1, ]) # Highest frequency 2gram
        } else {
            return(n1[1, ]) # highest frequency single word
        }
    }
}


ui <- fluidPage(
    useWaiter(),
    waiterShowOnLoad(spin_fading_circles()),
    titlePanel("NextWord&reg;"),
    h4("Eric Krantz"),
    h4("May 5, 2026"),
    sidebarLayout(
        sidebarPanel(
            textInput("mywords",
                      "Enter the words to predict from"
                      ),
            actionButton("submit", "Submit")
        ),
        mainPanel(
           tags$strong("Predicted word"),
           textOutput("predword"),
           tags$br(),
           tags$strong("N-gram level of prediction"),
           textOutput("nGram_val"),
           tags$br(),
           tags$strong("Word predicted from"),
           textOutput("predPhrase")
        )
    )
)

server <- function(input, output) {
    if(is.null(n1))({
            n1 <<- read_fst("n1small.fst")
            n2 <<- read_fst("n2small.fst")
            n3 <<- read_fst("n3small.fst")
            n4 <<- read_fst("n4small.fst")
            n5 <<- read_fst("n5small.fst")
        })
    #n <- nrow(n5)
    waiter_hide()
    processed_data <- eventReactive(input$submit, {
        req(input$mywords)
        thewords <- tolower(input$mywords)
        predline <- pred_word(thewords)
        list(
            predicted_word = predline[[length(predline) - 1]],
            ngram = length(predline) - 1,
            fulltext = paste(predline[1:(length(predline) - 2)], collapse = " ")
        )
    })

    output$predword <- renderText({
        processed_data()$predicted_word
    })
    output$nGram_val <- renderText({
        processed_data()$ngram
    })
    output$predPhrase <- renderText({
        processed_data()$fulltext
    })
}

# Run the application
shinyApp(ui = ui, server = server)
