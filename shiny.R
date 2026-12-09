# Load necessary libraries
library(shiny)
library(stringr)
library(readtext)
library(DT)
library(bslib)
library(quanteda.textstats)
library(quanteda)
library(textstem)
library(lexicon)


## Tokenising helpers -------------------------------------------------------

# A word is a run of letters/digits, optionally joined by internal apostrophes
# (straight or curly), so "I’m", "Earth’s" and "don't" stay as one token.
# Hyphenated words are split into their parts, as before.
TOKEN_REGEX <- "[\\p{L}\\p{N}]+(?:['’][\\p{L}\\p{N}]+)*"

# Turn curly / typographic apostrophes into a plain straight one
normalise_apostrophes <- function(x) {
  str_replace_all(x, "[‘’ʼ´`]", "'")
}

# Remove contraction and possessive endings so the base word is what gets
# checked against the list: "i'm" -> "i", "earth's" -> "earth",
# "don't" -> "do", "can't" -> "can", "won't" -> "will".
strip_clitics <- function(x) {
  x <- str_replace(x, "^can't$", "can")
  x <- str_replace(x, "^won't$", "will")
  x <- str_replace(x, "^shan't$", "shall")
  x <- str_replace(x, "n't$", "")
  x <- str_replace(x, "'(s|m|re|ve|ll|d)$", "")
  x
}

# A few known errors in textstem's lemma dictionary (lexicon::hash_lemmas),
# e.g. "dive" -> "diva", "most" -> "much". Add to this as you spot others.
LEMMA_FIXES <- c(dive = "dive", dives = "dive", most = "most",
                 data = "data", media = "media")

# Rebuild the original text as HTML, wrapping flagged tokens in red.
# Everything is HTML-escaped, and line breaks are kept.
annotate_html <- function(text, locs, flag) {
  if (nrow(locs) == 0) return(htmltools::htmlEscape(text))
  s <- locs[, "start"]
  e <- locs[, "end"]
  gaps <- str_sub(text, c(1, e + 1), c(s - 1, -1))
  toks <- htmltools::htmlEscape(str_sub(text, s, e))
  toks[flag] <- paste0("<span style='color:red'>", toks[flag], "</span>")
  html <- paste0(c(rbind(htmltools::htmlEscape(gaps[-length(gaps)]), toks),
                   htmltools::htmlEscape(gaps[length(gaps)])),
                 collapse = "")
  gsub("\r\n|\r|\n", "<br />", html)
}



## Set up the main body layout

cards <- list(
  card(
    card_header(
      h2("Word Coverage and Statistics")
    ),
      p("Total Words:", textOutput("word_count", inline = T)),
      p("Unmatched (Off-list) Words:", textOutput("unmatched_word_count", inline = T)),
      p("Unique Off-list Words:", textOutput("unique_unmatched_count", inline = T)),
      p("Word Coverage (percent):", textOutput("percent_coverage", inline = T)),
      p("Unique Word Count:", textOutput("unique_word_count", inline = T)),
      h4("Readability Statistics"),
      uiOutput("readDf")
      ),
  card(
    card_header(
      h2("Annotated Text")
    ),
      htmlOutput("text1")
  ),
  card(
    card_header(
      h2("Off-list Words")
      ),
    dataTableOutput("word_counts", fill = FALSE)
  )
)


DATA_DIR_WORDLISTS <- "data"

wordlist_files <- list.files(DATA_DIR_WORDLISTS, pattern = "\\.(txt|csv)$", full.names = TRUE)
wordlist_choices <- c("Choose a word list..." = "", setNames(wordlist_files, basename(wordlist_files)))

# Define UI for application

ui <- fluidPage(
  theme = bs_theme(
    version = 5,
    bootswatch = "sandstone"),
  title = "Text File Comparison",
  fluidRow(
    h1("Text File Comparision", class = "text-light bg-dark mb-3 !important py-3"),

    h2("Introduction", style = "color: #6f42c1"),

    p("This application allows the user to compare a text against a word list to provide measurement of the coverage of the vocabulary in the text.
      Follow the instructions to prepare and upload the text you wish to check. You can compare your text against the New General Services list V.1.2 (",tags$i("NGSL.txt", .noWS = "outside"),"), Academic Words list (",tags$i("NAWL.txt", .noWS = "outside"), "), a list of vocabulary from JHS and SHS textbooks (",tags$i("highschool.txt", .noWS = "outside"), "), or the JACET8000 (",tags$i("JACET.txt", .noWS = "outside"), ")."
      , tags$br(), "The application will give you a count of the number of unmatched words and their frequency, and the percentage of total word coverage.
      An annotated output of the text with the unmatched words is also provided, along with basic readability statistics.", tags$br(),
      "Possible usage cases include checking texts for their comprehension level, assessing the language content of tests,
      and confirming the readability of documents in general.", class = "pb-3")
  ),
  sidebarLayout(
  sidebarPanel(
    h2("Input"),
      fileInput("file1", "Choose Text File",
                accept = c("text/csv",
                           "text/comma-separated-values,text/plain",
                           ".txt")
      ),
    selectInput("file2", "Choose a Word List File:",
                choices = wordlist_choices,
    ),
      actionButton("process_btn", "Process Text"),
      hr(),


            card(
            h1("Instructions"),
          tags$ul(
            tags$li("Prepare and save your", tags$b(" text "), "as a plain text file with the ",  tags$i(".txt "),  "prefix"),
            tags$li("Make sure there is a", tags$span(style = "color: red", "line break / carriage return at the end"), "of the document - i.e., the last line in the document should be empty."),
            tags$li("Use the ", tags$i("Browse..."),  "button to locate the text file, and upload it to the application."),
            tags$li("Select the wordlist you would like to compare your text to, and click ", tags$i("Process Text"), "to run the comparision."),
            tags$li("Results will be displayed onscreen." )
          )
          ),

    ),
    mainPanel(
      conditionalPanel(
        condition = "input.process_btn != 0",
       !!!cards
      )
    )
  )
)


# Define server logic
server <- function(input, output) {
  observeEvent(input$process_btn, {
    req(input$file1)
    req(input$file2)

    # --- SECURITY CHECKS START HERE ---

    file_info <- input$file1
    file_ext <- tools::file_ext(file_info$name)

    # 1. Check File Extension:
    validate(
      need(file_ext %in% c("txt", "csv", "text", "plain"),
           "Invalid file type for the text input. Please upload a .txt or .csv file.")
    )

    # 2. (Optional but Recommended) Check MIME Type if possible:
    # This is slightly less reliable as a user can change this, but adds another layer.
    validate(
      need(file_info$type %in% c("text/plain", "text/csv"),
           "Invalid MIME type detected for the text input file.")
    )

    # --- SECURITY CHECKS END HERE ---


    # Read the files
    txt <- readtext(input$file1$datapath)
    text <- paste(txt$text, collapse = "\n")   # original text, case kept
    txtRS <-  corpus(txt)

    wordlist <- normalise_apostrophes(str_trim(tolower(readLines(input$file2, warn = FALSE))))
    wordlist <- unique(c(wordlist, str_remove_all(wordlist, "'")))

    # Find every word in the original text (positions are kept for annotation)
    token_locs <- str_locate_all(text, TOKEN_REGEX)[[1]]
    input_words <- str_sub(text, token_locs[, "start"], token_locs[, "end"])

    # Base form: lower case, straight apostrophes, contraction endings removed
    raw_words <- strip_clitics(normalise_apostrophes(tolower(input_words)))
    raw_words_noapos <- str_remove_all(raw_words, "'")

    # Lemmas, with known dictionary errors corrected
    text_words <- lemmatize_words(raw_words_noapos)
    fix <- raw_words_noapos %in% names(LEMMA_FIXES)
    text_words[fix] <- LEMMA_FIXES[raw_words_noapos[fix]]

    # Flag numerals (e.g. 7, 2024, 1st, 21st, 1990s) so they are not counted as off-list.
    # They stay in the total word count and are treated as covered.
    is_numeral <- str_detect(raw_words_noapos, "^[0-9]+(st|nd|rd|th|s)?$")

    # Decide coverage for every token in one place, so the coverage percentage
    # and the off-list count always agree. A token is covered if its base
    # form or its lemma is on the list, or if it is a numeral.
    is_covered <- raw_words %in% wordlist | raw_words_noapos %in% wordlist |
      text_words %in% wordlist | is_numeral | raw_words_noapos == ""

    # Off-list tokens (every occurrence) and off-list types (each word once)
    offlist_tokens <- text_words[!is_covered]
    unmatched_words <- unique(offlist_tokens)

    # Get a count of the word numbers
    # Totals
    num_total_words <- length(text_words)
    num_unmatched_words <- length(offlist_tokens)
    num_unique_unmatched <- length(unmatched_words)
    num_matched_words  <- sum(is_covered)

    # Unique
    unique_in_text <- length(unique(text_words))

    percent_matched <- num_matched_words / num_total_words * 100


    # Table of off-list words: lemma, the forms that appeared, and frequency
    if (length(offlist_tokens) > 0) {
      offlist_forms <- raw_words[!is_covered]
      lemmas_sorted <- sort(unique(offlist_tokens))
      word_counts <- data.frame(
        Word  = lemmas_sorted,
        Forms = vapply(lemmas_sorted, function(l)
          paste(sort(unique(offlist_forms[offlist_tokens == l])), collapse = ", "),
          character(1)),
        Count = as.integer(table(offlist_tokens)[lemmas_sorted]),
        row.names = NULL
      )
    } else {
      word_counts <- data.frame(Word = character(0), Forms = character(0), Count = integer(0))
    }

    # Annotate the original text, marking each off-list occurrence in red
    highlighted_text <- annotate_html(text, token_locs, !is_covered)

    # Readability measures
    output$readDf <- renderUI({

      readDf <- textstat_readability(txtRS, measure = c("Flesch", "Flesch.Kincaid"))
      df <- readDf[2:3]

      colnames(df) <- c(
        '<a href="https://en.wikipedia.org/wiki/Flesch%E2%80%93Kincaid_readability_tests#Flesch_reading_ease" target="_blank">Flesch</a>',
        '<a href="https://en.wikipedia.org/wiki/Flesch%E2%80%93Kincaid_readability_tests#Flesch%E2%80%93Kincaid_grade_level" target="_blank">Flesch–Kincaid</a>'
      )

      HTML(knitr::kable(df, format = "html", escape = FALSE))
    })



    ## Output

    # Print the number of words
    output$word_count <- renderText({num_total_words})
    output$unmatched_word_count <- renderText({num_unmatched_words})
    output$unique_unmatched_count <- renderText({num_unique_unmatched})
    output$unique_word_count <- renderText({unique_in_text})
    output$percent_coverage <- renderText({percent_matched})

    # Display the text with highlighted unmatched words
    output$text1 <- renderText({HTML(highlighted_text)})

    # Output the unmatched words in datatable
    output$word_counts <- renderDataTable({word_counts})



  })
}

# Run the application
shinyApp(ui = ui, server = server)
