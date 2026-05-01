library(shiny)

seed_corpus <- c(
  "the president said the economy is improving",
  "the president said the country is ready",
  "the company announced a new product",
  "the company reported strong earnings",
  "the stock market closed higher today",
  "the stock market fell sharply today",
  "the weather forecast calls for rain",
  "the weather forecast calls for sunshine",
  "the team won the game",
  "the team lost the game",
  "the new movie is coming soon",
  "the latest report shows strong growth",
  "the government announced new measures",
  "the city council approved the plan",
  "the prime minister said the decision was final",
  "the data science team built a prediction model",
  "machine learning can improve text prediction",
  "natural language processing helps predict the next word",
  "thank you for your support",
  "i am looking forward to the weekend",
  "i am going to the store",
  "i think this is a great idea",
  "we are working on the project",
  "we need to make a decision",
  "this is the best way forward",
  "this is a very important issue",
  "people around the world are watching",
  "experts say the results are encouraging",
  "officials said the investigation is ongoing",
  "researchers found a link between diet and health",
  "the court ruled in favor of the plaintiff",
  "the app predicts the next word",
  "users enter a phrase and receive a prediction",
  "the model backs off from longer phrases to shorter phrases",
  "a simple interface makes the product easy to use",
  "breaking news from around the world",
  "today is a good day",
  "happy birthday to you",
  "new york city is preparing for the event",
  "san francisco is known for technology",
  "climate change remains a major challenge",
  "health officials urged people to get vaccinated",
  "the federal reserve raised interest rates",
  "the election results were announced tonight",
  "scientists discovered a new species",
  "the market expects inflation to fall",
  "the bill passed the senate",
  "the house voted on the bill",
  "fans celebrated after the victory",
  "the campaign focused on jobs and education",
  "the report was published on monday",
  "the school district announced closures",
  "police said the suspect was arrested",
  "the hospital opened a new clinic",
  "the startup raised a new round of funding",
  "customers can download the app",
  "the service will be available tomorrow",
  "the meeting has been scheduled for friday",
  "the package will arrive tomorrow",
  "please let me know what you think",
  "can you help me with this",
  "what are you doing today",
  "where are you going now",
  "how can we make this better",
  "thanks for sharing this update",
  "looking forward to hearing from you",
  "the final project submission requires a shiny app",
  "the slide deck describes the algorithm",
  "the prediction algorithm uses n grams",
  "the next word is selected by probability",
  "the company announced a new product",
  "the company announced a new product",
  "i am looking forward to the weekend",
  "i am looking forward to the weekend",
  "the data science team built a prediction model",
  "the data science team built a prediction model"
)

clean_text <- function(text) {
  text <- tolower(text)
  text <- gsub("[^a-z'[:space:]]", " ", text)
  text <- gsub("\\s+", " ", text)
  trimws(text)
}

tokenize <- function(text) {
  text <- clean_text(text)
  if (!nzchar(text)) {
    return(character())
  }
  unlist(strsplit(text, "\\s+"), use.names = FALSE)
}

make_ngram_table <- function(corpus, n) {
  rows <- lapply(corpus, function(sentence) {
    words <- tokenize(sentence)
    if (length(words) < n) {
      return(NULL)
    }
    starts <- seq_len(length(words) - n + 1)
    data.frame(
      context = vapply(starts, function(i) paste(words[i:(i + n - 2)], collapse = " "), character(1)),
      next_word = vapply(starts, function(i) words[i + n - 1], character(1)),
      stringsAsFactors = FALSE
    )
  })

  rows <- do.call(rbind, rows)
  aggregate(count ~ context + next_word, transform(rows, count = 1L), sum)
}

make_unigram_table <- function(corpus) {
  words <- unlist(lapply(corpus, tokenize), use.names = FALSE)
  counts <- sort(table(words), decreasing = TRUE)
  data.frame(
    next_word = names(counts),
    count = as.integer(counts),
    stringsAsFactors = FALSE
  )
}

trigrams <- make_ngram_table(seed_corpus, 3)
bigrams <- make_ngram_table(seed_corpus, 2)
unigrams <- make_unigram_table(seed_corpus)

predict_from_table <- function(context, table, model_name) {
  candidates <- table[table$context == context, , drop = FALSE]
  if (nrow(candidates) == 0) {
    return(NULL)
  }
  candidates <- candidates[order(-candidates$count, candidates$next_word), , drop = FALSE]
  total <- sum(candidates$count)
  list(
    word = candidates$next_word[1],
    model = model_name,
    confidence = candidates$count[1] / total,
    context = context
  )
}

predict_next_word <- function(phrase) {
  words <- tokenize(phrase)

  if (length(words) >= 2) {
    result <- predict_from_table(paste(tail(words, 2), collapse = " "), trigrams, "trigram")
    if (!is.null(result)) {
      return(result)
    }
  }

  if (length(words) >= 1) {
    result <- predict_from_table(tail(words, 1), bigrams, "bigram")
    if (!is.null(result)) {
      return(result)
    }
  }

  list(
    word = unigrams$next_word[1],
    model = "unigram fallback",
    confidence = unigrams$count[1] / sum(unigrams$count),
    context = if (length(words) == 0) "empty input" else tail(words, 1)
  )
}

ui <- fluidPage(
  tags$head(
    tags$title("Next Word Predictor"),
    tags$style(HTML("
      body {
        background: #f7f8fb;
        color: #1f2937;
        font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif;
      }
      .app-shell {
        max-width: 900px;
        margin: 32px auto;
        padding: 0 18px;
      }
      .hero {
        background: #ffffff;
        border: 1px solid #e5e7eb;
        border-radius: 8px;
        padding: 28px;
        box-shadow: 0 12px 30px rgba(31, 41, 55, 0.08);
      }
      h1 {
        font-size: 32px;
        margin-top: 0;
        color: #111827;
      }
      .lead {
        font-size: 17px;
        line-height: 1.5;
        color: #4b5563;
        margin-bottom: 24px;
      }
      textarea.form-control {
        min-height: 96px;
        font-size: 17px;
      }
      .btn-primary {
        background: #2563eb;
        border-color: #2563eb;
      }
      .prediction {
        margin-top: 24px;
        padding: 22px;
        background: #eef6f3;
        border-left: 5px solid #0f766e;
        border-radius: 8px;
      }
      .prediction-word {
        display: block;
        font-size: 42px;
        line-height: 1.1;
        font-weight: 700;
        color: #0f4f46;
      }
      .details {
        margin-top: 12px;
        color: #4b5563;
      }
      .examples {
        margin-top: 22px;
        color: #374151;
      }
      .examples code {
        white-space: normal;
      }
    "))
  ),
  div(
    class = "app-shell",
    div(
      class = "hero",
      h1("Next Word Predictor"),
      p(
        class = "lead",
        "Enter a phrase and the app predicts one likely next word using a backoff n-gram language model."
      ),
      textAreaInput(
        "phrase",
        "Phrase",
        value = "the stock market closed",
        placeholder = "Type several English words here...",
        width = "100%"
      ),
      actionButton("submit", "Predict next word", class = "btn-primary"),
      uiOutput("prediction"),
      div(
        class = "examples",
        strong("Try: "),
        tags$code("the weather forecast calls for"),
        ", ",
        tags$code("the company announced a new"),
        ", ",
        tags$code("i am looking forward to the")
      )
    )
  )
)

server <- function(input, output, session) {
  prediction <- eventReactive(input$submit, {
    predict_next_word(input$phrase)
  }, ignoreInit = FALSE)

  output$prediction <- renderUI({
    result <- prediction()
    div(
      class = "prediction",
      span(class = "prediction-word", result$word),
      div(
        class = "details",
        sprintf(
          "Model used: %s | Context: %s | Estimated confidence: %.0f%%",
          result$model,
          result$context,
          100 * result$confidence
        )
      )
    )
  })
}

shinyApp(ui = ui, server = server)
