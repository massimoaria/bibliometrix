## Host of the Gemini REST API. Used to check that the service is reachable
## before an analysis, rather than probing connectivity in general.
GEMINI_ENDPOINT_HOST <- "https://generativelanguage.googleapis.com"

# A request to the Gemini REST API, with the key in the x-goog-api-key header.
# Keys passed in the URL (?key=) work only for the classic "AIzaSy" keys: the
# newer keys that Google AI Studio issues ("AQ.") get HTTP 403 "unregistered
# callers" there, while the header accepts both. The header also keeps the key
# out of URLs, and it is redacted when the request is printed.
geminiRequest <- function(url, api_key) {
  httr2::request(url) |>
    httr2::req_headers("x-goog-api-key" = api_key, .redact = "x-goog-api-key")
}

## OpenRouter AI function
openrouter_ai <- function(
  image = NULL,
  docs = NULL,
  prompt = "Explain these images",
  model = "google/gemma-3-27b-it:free", # Nota: usa 27b, il 32b potrebbe avere ID diverso
  image_type = "png",
  retry_503 = 5,
  api_key = NULL,
  outputSize = "medium"
) {
  library(httr2)
  library(base64enc)

  # 1. Setup API Key
  if (is.null(api_key)) {
    api_key <- Sys.getenv("OPENROUTER_API_KEY")
  }

  # 2. Configurazione Tokens (Semplificata per evitare 400)
  # Molti modelli free falliscono se chiedi troppi token in uscita
  max_val <- switch(
    outputSize,
    "small" = 1000,
    "medium" = 2000,
    "large" = 4000,
    2000
  )

  # 3. Costruzione Content (Standard rigoroso OpenAI)
  content_list <- list(
    list(type = "text", text = prompt)
  )

  if (!is.null(image)) {
    for (img_path in as.vector(image)) {
      if (file.exists(img_path)) {
        # Importante: usiamo una compressione base64 pulita
        img_b64 <- base64encode(img_path)
        content_list <- append(
          content_list,
          list(
            list(
              type = "image_url",
              image_url = list(
                url = paste0("data:image/", image_type, ";base64,", img_b64)
              )
            )
          )
        )
      }
    }
  }

  # 4. Request Body
  # Rimosso 'seed' e altri parametri opzionali che possono causare 400 su certi provider
  request_body <- list(
    model = model,
    messages = list(
      list(role = "user", content = content_list)
    ),
    max_tokens = max_val,
    temperature = 0.7
  )

  # 5. Invio Richiesta
  url <- "https://openrouter.ai/api/v1/chat/completions"

  req <- request(url) |>
    req_headers(
      "Authorization" = paste("Bearer", api_key),
      "HTTP-Referer" = "https://github.com/massimoaria/bibliometrix", # Referer specifico
      "X-Title" = "Biblioshiny Client",
      "Content-Type" = "application/json"
    ) |>
    req_body_json(request_body) |>
    req_timeout(120) |>
    req_retry(max_tries = retry_503)

  resp <- req_perform(req) |>
    resp_body_json()

  if (!is.null(resp$choices)) {
    return(resp$choices[[1]]$message$content)
  } else {
    return(paste("\u{274C} Errore API:", resp$error$message))
  }
}

## gemini AI tools
gemini_ai <- function(
  image = NULL,
  docs = NULL,
  prompt = "Explain these images",
  model = "3.5-flash-lite",
  image_type = "png",
  retry_503 = 5,
  api_key = NULL,
  outputSize = "medium"
) {
  mime_doc_types <- list(
    pdf = "application/pdf",
    txt = "text/plain",
    html = "text/html",
    csv = "text/csv",
    rtf = "text/rtf"
  )

  switch(
    outputSize,
    "small" = {
      generation_config <- list(
        temperature = 1,
        maxOutputTokens = 8192,
        topP = 0.95,
        topK = 40,
        seed = 1234
      )
    },
    "medium" = {
      generation_config <- list(
        temperature = 1,
        maxOutputTokens = 16384, #8192,
        topP = 0.95,
        topK = 40,
        seed = 1234
      )
    },
    "large" = {
      generation_config <- list(
        temperature = 1,
        maxOutputTokens = 32768, #8192,
        topP = 0.95,
        topK = 40,
        seed = 1234
      )
    },
    "huge" = {
      generation_config <- list(
        temperature = 1,
        maxOutputTokens = 131072, #8192,
        topP = 0.95,
        topK = 40,
        seed = 1234
      )
    }
  )

  # # Default config
  # generation_config <- list(
  #   temperature = 1,
  #   maxOutputTokens = 16384,#8192,
  #   topP = 0.95,
  #   topK = 40,
  #   seed = 1234
  # )

  # Gemma models on the Gemini API: no "gemini-" prefix, no `seed`,
  # and a capped output window (open Gemma models max out at 8192 tokens).
  is_gemma <- startsWith(model, "gemma")
  if (is_gemma) {
    generation_config$seed <- NULL
    generation_config$maxOutputTokens <- min(
      generation_config$maxOutputTokens,
      8192
    )
  }

  # Gemini 3.x Flash-Lite models expose a "thinking level" instead of the 2.5
  # thinking budget. Google recommends "minimal" for these models: it keeps the
  # 2.5-Flash-class latency while retaining the sharper 3.x reasoning. Only the
  # models listed here understand the field \u{2014} sending it to a 2.5 model or to a
  # Gemma model is an error, and forcing it on the Pro models would needlessly
  # cripple them.
  minimal_thinking_models <- c("3.5-flash-lite")
  if (model %in% minimal_thinking_models) {
    generation_config$thinkingConfig <- list(thinkingLevel = "minimal")
    # 3.5 Flash-Lite tops out at 65536 output tokens, below the "huge" preset
    # used by the content-analysis panel.
    generation_config$maxOutputTokens <- min(
      generation_config$maxOutputTokens,
      65536
    )
  }

  # Build URL
  model_query <- if (is_gemma) {
    paste0(model, ":generateContent")
  } else {
    paste0("gemini-", model, ":generateContent")
  }
  url <- paste0(
    "https://generativelanguage.googleapis.com/v1beta/models/",
    model_query
  )
  if (is.null(api_key)) {
    api_key <- Sys.getenv("GEMINI_API_KEY")
  }

  # Base structure of parts
  parts <- list(list(text = prompt))

  # Handle images if provided
  if (!is.null(image)) {
    if (!is.vector(image)) {
      image <- as.vector(image)
    }
    mime_type <- paste0("image/", image_type)

    for (img_path in image) {
      if (!file.exists(img_path)) {
        return(paste0("\u{274C} Error: Image file does not exist: ", img_path))
      }

      image_data <- tryCatch(
        base64enc::base64encode(img_path),
        error = function(e) {
          return(NULL)
        }
      )

      if (is.null(image_data)) {
        return(paste0("\u{274C} Failed to encode image: ", img_path))
      }

      parts <- append(
        parts,
        list(
          list(
            inline_data = list(
              mime_type = mime_type,
              data = image_data
            )
          )
        )
      )
    }
  }

  # Handle documents if provided
  if (!is.null(docs)) {
    if (!is.vector(docs)) {
      docs <- as.vector(docs)
    }
    for (doc_path in docs) {
      if (!file.exists(doc_path)) {
        return(paste0("\u{274C} Error: Document file does not exist: ", doc_path))
      }

      doc_data <- tryCatch(
        base64enc::base64encode(doc_path),
        error = function(e) {
          return(NULL)
        }
      )

      if (is.null(doc_data)) {
        return(paste0("\u{274C} Failed to encode document: ", doc_path))
      }

      doc_type <- tools::file_ext(doc_path) |> tolower()

      if (doc_type %in% names(mime_doc_types)) {
        mime_type <- mime_doc_types[[doc_type]]
      } else {
        mime_type <- "application/pdf" # Default to PDF if unknown type
      }

      parts <- append(
        parts,
        list(
          list(
            inline_data = list(
              mime_type = "application/pdf",
              data = doc_data
            )
          )
        )
      )
    }
  }

  # Assemble request body
  request_body <- list(
    contents = list(
      parts = parts
    ),
    generationConfig = generation_config
  )

  # Helper: pull the real error message out of a Gemini error response body,
  # returning NULL when the body can't be parsed or carries no message.
  extract_api_error <- function(resp) {
    tryCatch(
      {
        parsed <- jsonlite::fromJSON(httr2::resp_body_string(resp))
        msg <- parsed$error$message
        if (is.null(msg) || !nzchar(msg)) NULL else msg
      },
      error = function(e) NULL
    )
  }

  # Helper: parse a Gemini 429 body into the human message, the server-suggested
  # retry delay (seconds, from the RetryInfo detail) and whether the violated
  # quota is a per-DAY cap \u{2014} which a retry cannot clear, unlike a per-minute one.
  parse_api_error <- function(resp) {
    out <- list(message = NULL, retry_delay = NA_real_, is_daily = FALSE)
    tryCatch(
      {
        err <- jsonlite::fromJSON(
          httr2::resp_body_string(resp),
          simplifyVector = FALSE
        )$error
        if (!is.null(err$message) && nzchar(err$message)) {
          out$message <- err$message
        }
        for (d in err$details) {
          dtype <- if (is.null(d[["@type"]])) "" else d[["@type"]]
          if (grepl("RetryInfo", dtype) && !is.null(d$retryDelay)) {
            out$retry_delay <- suppressWarnings(
              as.numeric(sub("s$", "", d$retryDelay))
            )
          }
          if (grepl("QuotaFailure", dtype)) {
            ids <- vapply(d$violations, function(v) {
              if (is.null(v$quotaId)) "" else v$quotaId
            }, character(1))
            if (any(grepl("PerDay", ids, ignore.case = TRUE))) {
              out$is_daily <- TRUE
            }
          }
        }
        out
      },
      error = function(e) out
    )
  }

  # Retry loop
  for (attempt in seq_len(retry_503)) {
    # Build and send request. Disable httr2's default "throw on HTTP error
    # status" so 4xx/5xx come back as normal response objects: this lets us
    # read the actual error message Gemini returns instead of masking every
    # failure as an invalid API key.
    req <- geminiRequest(url, api_key) |>
      req_headers("Content-Type" = "application/json") |>
      req_body_json(request_body) |>
      req_timeout(120) |>
      req_error(is_error = function(resp) FALSE)

    resp <- tryCatch(
      req_perform(req),
      error = function(e) {
        # Transport-level failure (timeout, DNS, no network) \u{2014} not an HTTP
        # status. Flag it so it is handled separately from HTTP errors.
        structure(
          list(connection_error = TRUE, message = e$message),
          class = "gemini_conn_error"
        )
      }
    )

    # Connection-level error: retry if attempts remain, otherwise report it.
    if (inherits(resp, "gemini_conn_error")) {
      if (attempt < retry_503) {
        message(paste0(
          "\u{26A0}\u{FE0F} Connection error - retrying (attempt ",
          attempt, "/", retry_503, ")..."
        ))
        Sys.sleep(min(2^attempt, 16))
        next
      }
      return(paste0(
        "\u{274C} Request failed (connection error): ", resp$message,
        "\nPlease check your internet connection and try again."
      ))
    }

    # 429 = RESOURCE_EXHAUSTED: a quota / rate-limit response, NOT server
    # overload. On a paid tier this is typically the per-MINUTE request cap
    # (RPM) hit by a burst \u{2014} low-RPM models such as Gemini Pro (~25 RPM) trip
    # far sooner than Flash (1000+ RPM) \u{2014} or shared-capacity throttling on the
    # newest flagship models. Gemini reports how long to wait (RetryInfo) and
    # whether the cap is per-day (a retry cannot clear that), so honour both
    # instead of hammering with a fixed backoff and masking the real cause.
    if (resp$status_code == 429) {
      err <- parse_api_error(resp)
      msg <- err$message

      # Depleted prepayment / billing credits: a hard 429 that a retry cannot
      # clear. The paid "Pro" models (e.g. gemini-2.5-pro, gemini-3.1-pro)
      # draw on prepay credits; when those run out Google returns this even
      # though Flash models on the same key keep working.
      is_billing <- !is.null(msg) && grepl(
        "prepay|credits? (are )?depleted|billing|insufficient",
        msg,
        ignore.case = TRUE
      )
      if (is_billing) {
        return(paste0(
          "\u{274C} HTTP 429: ",
          paste0(msg, "\n\n"),
          "This model needs available billing/prepayment credits on the key's ",
          "Google Cloud project \u{2014} retrying will not help. Top up or enable ",
          "billing at https://ai.studio/projects , or switch to a Flash model ",
          "(e.g. Gemini 3.5 Flash Lite), which is often covered separately. Note ",
          "that restricted promotional/EDU credits may not apply to the Pro ",
          "models' prepay balance."
        ))
      }

      # Per-day quota exhausted: retrying is futile \u{2014} report and stop.
      if (isTRUE(err$is_daily)) {
        return(paste0(
          "\u{274C} HTTP 429: ",
          if (!is.null(msg)) paste0(msg, "\n\n") else "",
          "You have reached the per-DAY request quota for this model. ",
          "Retrying will not help until it resets (around midnight Pacific ",
          "time). Select a different model or try again tomorrow."
        ))
      }

      # Per-minute / capacity throttling: wait the server-suggested delay
      # (capped) and retry while attempts remain.
      if (attempt < retry_503) {
        wait <- if (!is.na(err$retry_delay) && err$retry_delay > 0) {
          min(err$retry_delay + 1, 35)
        } else {
          min(2^attempt, 16)
        }
        message(paste0(
          "\u{26A0}\u{FE0F} HTTP 429 (rate limited) - waiting ", round(wait),
          "s before retry (attempt ", attempt, "/", retry_503, ")..."
        ))
        Sys.sleep(wait)
        next
      }

      return(paste0(
        "\u{274C} HTTP 429: ",
        if (!is.null(err$message)) paste0(err$message, "\n\n") else "",
        "This is a per-minute rate-limit (RPM) or shared-capacity response, ",
        "not a server outage. The request was retried ", retry_503,
        " times without success. Try a higher-throughput model such as ",
        "Gemini 3.5 Flash Lite (much higher RPM than the Pro models), run the ",
        "analysis less frequently, or wait a minute and retry."
      ))
    }

    # Retry on transient server errors (5xx).
    if (resp$status_code %in% c(500, 502, 503, 504)) {
      if (attempt < retry_503) {
        message(paste0(
          "\u{26A0}\u{FE0F} HTTP ", resp$status_code,
          " (transient server error) - retrying (attempt ",
          attempt,
          "/",
          retry_503,
          ")..."
        ))
        Sys.sleep(min(2^attempt, 16))
        next
      } else {
        return(
          paste0(
            "\u{274C} HTTP ", resp$status_code,
            ": the AI service is temporarily unavailable.\n",
            "The Google Gemini servers are currently overloaded or unstable.\n",
            "All retry attempts failed (",
            retry_503,
            "). Please try again in a few minutes, or select a different AI model."
          )
        )
      }
    }

    # HTTP errors
    # 400 api key not valid
    if (resp$status_code == 400) {
      msg <- tryCatch(
        {
          parsed <- jsonlite::fromJSON(httr2::resp_body_string(resp))
          parsed$error$message
        },
        error = function(e) {
          "Please check your API key. It seems to be not valid!"
        }
      )
      return(paste0("\u{274C} HTTP ", resp$status_code, ": ", msg))
    }
    # Other HTTP errors
    if (resp$status_code != 200) {
      msg <- tryCatch(
        {
          parsed <- jsonlite::fromJSON(httr2::resp_body_string(resp))
          parsed$error$message
        },
        error = function(e) {
          "Service unavailable or unexpected error. Please check your API key and usage limit."
        }
      )

      return(paste0("\u{274C} HTTP ", resp$status_code, ": ", msg))
    }

    # Successful response \u{2014} concatenate answer text, skipping any "thought"
    # parts (thinking models such as Gemma 4 return their reasoning in a
    # separate part flagged with thought = TRUE).
    candidates <- httr2::resp_body_json(resp)$candidates
    answer <- unlist(lapply(candidates, function(cand) {
      lapply(cand$content$parts, function(p) {
        if (isTRUE(p$thought)) NULL else p$text
      })
    }))
    answer <- answer[!is.na(answer) & nzchar(answer)]
    if (length(answer) == 0) {
      return(paste0(
        "\u{274C} The model returned an empty response. ",
        "Please try again or select a different AI model."
      ))
    }
    return(paste(answer, collapse = "\n"))
  }
}


# Ask Google which models this key can actually use (ListModels).
#
# Key validation must NOT be tied to any single model. The previous check
# probed generateContent on a hard-coded model; when Google retired
# gemini-2.5-flash for newly created keys the probe began returning HTTP 404,
# so every new user was told "Google refused this API key" \u{2014} whatever model
# they had chosen in Settings. ListModels answers the only question the
# validator needs to ask ("does the Generative Language API accept this
# key?") and no model retirement can break it. As a bonus it returns the
# catalogue, so the selected model can be checked against it.
.geminiAvailableModels <- function(api_key, timeout = 30) {
  req <- geminiRequest(
    "https://generativelanguage.googleapis.com/v1beta/models",
    api_key
  ) |>
    httr2::req_url_query(pageSize = 1000) |>
    httr2::req_timeout(timeout) |>
    httr2::req_error(is_error = function(resp) FALSE)

  resp <- tryCatch(
    httr2::req_perform(req),
    error = function(e) {
      structure(
        list(message = conditionMessage(e)),
        class = "gemini_conn_error"
      )
    }
  )

  if (inherits(resp, "gemini_conn_error")) {
    return(list(
      ok = FALSE,
      offline = TRUE,
      models = character(0),
      message = paste0(
        "\u{274C} Could not reach the Google servers (connection error): ",
        resp$message,
        "\nPlease check your internet connection or proxy and try again."
      )
    ))
  }

  if (httr2::resp_status(resp) != 200) {
    api_msg <- tryCatch(
      {
        msg <- jsonlite::fromJSON(
          httr2::resp_body_string(resp)
        )$error$message
        if (is.null(msg) || !nzchar(msg)) NULL else msg
      },
      error = function(e) NULL
    )
    return(list(
      ok = FALSE,
      offline = FALSE,
      models = character(0),
      message = paste0(
        "\u{274C} HTTP ",
        httr2::resp_status(resp),
        if (is.null(api_msg)) "" else paste0(": ", api_msg)
      )
    ))
  }

  # Names come back fully qualified ("models/gemini-2.5-flash"); keep only the
  # bare id so it can be compared with the values used by the model selector.
  models <- tryCatch(
    {
      parsed <- jsonlite::fromJSON(
        httr2::resp_body_string(resp),
        simplifyVector = FALSE
      )
      vapply(
        parsed$models,
        function(m) {
          if (is.null(m$name)) "" else sub("^models/", "", m$name)
        },
        character(1)
      )
    },
    error = function(e) character(0)
  )

  list(ok = TRUE, offline = FALSE, models = models, message = "")
}

setGeminiAPI <- function(api_key, model = NULL) {
  # 1. Controlli offline: inutile spendere una chiamata di rete (con relativo
  #    ciclo di retry) su una chiave che non pu\u{00F2} funzionare.
  if (is.null(api_key) || !is.character(api_key) || nchar(trimws(api_key)) == 0) {
    return(list(
      valid = FALSE,
      message = "\u{274C} API key must be a non-empty string."
    ))
  }

  api_key <- trimws(api_key)

  if (nchar(api_key) < 10) {
    return(list(
      valid = FALSE,
      message = "\u{274C} API key seems too short. Please verify your key."
    ))
  }

  # 2. Controllo validit\u{00E0} dell'API key (model-agnostic, vedi
  #    .geminiAvailableModels)
  catalogue <- .geminiAvailableModels(api_key)

  if (!catalogue$ok) {
    # A network failure says nothing about the key: report it as such instead
    # of blaming the key the user just pasted.
    if (isTRUE(catalogue$offline)) {
      return(list(valid = FALSE, message = catalogue$message))
    }

    return(list(
      valid = FALSE,
      message = paste0(
        "\u{274C} Google refused this API key.\n",
        catalogue$message
      )
    ))
  }

  # 3. La chiave \u{00E8} valida. Se il modello selezionato non \u{00E8} nel catalogo di
  #    QUESTA chiave, segnalalo subito: Google ritira i modelli pi\u{00F9} vecchi per
  #    le chiavi create di recente, e senza avviso l'utente scoprirebbe il
  #    problema solo alla prima analisi, sotto forma di HTTP 404.
  warning_msg <- ""
  if (
    !is.null(model) && length(model) == 1 && !is.na(model) && nzchar(model) &&
      length(catalogue$models) > 0
  ) {
    model_id <- if (startsWith(model, "gemma")) {
      model
    } else {
      paste0("gemini-", model)
    }
    if (!(model_id %in% catalogue$models)) {
      warning_msg <- paste0(
        "\n\u{26A0}\u{FE0F} The model currently selected in Settings (",
        model_id,
        ") is not available for this API key \u{2014} Google retires older models ",
        "for newly created keys. Pick another model from \"Select the Gemini ",
        "Model\" (the newest Flash / Flash-Lite entries are the safe choice)."
      )
    }
  }

  # 4. Mostra solo gli ultimi 4 caratteri per feedback
  last_chars <- 4
  last <- substr(
    api_key,
    max(1, nchar(api_key) - last_chars + 1),
    nchar(api_key)
  )

  # 5. Imposta la variabile d'ambiente
  Sys.setenv(GEMINI_API_KEY = api_key)

  return(list(
    valid = TRUE,
    key = api_key,
    models = catalogue$models,
    message = paste0(
      paste0(rep("*", nchar(api_key) - 4), collapse = ""),
      last,
      warning_msg,
      collapse = ""
    )
  ))
}

showGeminiAPI <- function() {
  api_key <- Sys.getenv("GEMINI_API_KEY")
  last_chars <- 4
  last <- substr(
    api_key,
    max(1, nchar(api_key) - last_chars + 1),
    nchar(api_key)
  )
  last <- paste0(
    paste0(rep("*", nchar(api_key) - 4), collapse = ""),
    last,
    collapse = ""
  )
  return(last)
}

load_api_key <- function(path = path_gemini_key) {
  if (file.exists(path)) {
    key <- readLines(path, warn = FALSE)
    if (nchar(key) >= 10) {
      Sys.setenv(GEMINI_API_KEY = key)
      return(TRUE)
    }
  }
  return(FALSE)
}

loadGeminiModel = function(file) {
  # load info about model type and output size
  if (file.exists(file)) {
    model <- readLines(file, warn = FALSE)
  } else {
    # Default for a fresh install: must be a model Google still serves to
    # newly created API keys. The 2.5 family is no longer offered to them.
    model <- c("3.5-flash-lite", "medium")
  }
  if (length(model) == 1) {
    model <- c(model, "medium")
  }
  # Models removed from the menu: Google routes gemini-2.5-flash to
  # gemini-3.5-flash-lite from 1 December 2026, and names gemini-3.6-flash as
  # the replacement of gemini-3-flash-preview.
  retired <- c("2.5-flash" = "3.5-flash-lite", "3-flash-preview" = "3.6-flash")
  if (model[1] %in% names(retired)) {
    model[1] <- retired[[model[1]]]
  }
  return(model)
}

saveGeminiModel = function(model, file) {
  if (file.exists(file)) {
    file.remove(file)
  }
  writeLines(model, file)
}

geminiOutput <- function(title = "", content = "", values) {
  if (is.null(content)) {
    content <- "Click the 'Ask Biblio AI' button to analyze the visual outputs and provide an automatic interpretation of your results based on the graphs.\n
This AI-powered feature leverages Google Gemini to help you understand patterns and insights emerging from your contextual analysis.\n  \n  \n \n  \n  \n  \n"
  }
  shinydashboard::box(
    title = title,
    width = 12,
    status = "info",
    solidHeader = TRUE,
    div(
      id = "typing-box",
      style = "background-color:#f9f9f9; padding:15px; border:1px solid #ccc; border-radius:5px; max-height:400px; overflow-y: auto;",
      #HTML(text_to_html(content))
      HTML(gemini_to_html(content))
    ),
    br(),
    em(
      "You can modify or enrich the proposed prompt with additional context or details about your analysis to help 'Biblio AI' generate a more accurate and meaningful interpretation."
    ),
    textAreaInput(
      inputId = "gemini_additional",
      label = NULL,
      value = values$gemini_model_parameters,
      placeholder = "You can provide additional context or details about your analysis to help 'Biblio AI' generate a more accurate and meaningful interpretation.",
      rows = 3,
      width = "100%"
    ),
    fluidRow(
      column(
        4,
        align = "center",
        actionButton(
          "gemini_btn",
          "Ask Biblio AI",
          style = "color: white;",
          icon(name = "microchip", lib = "font-awesome"),
          width = "80%"
        )
      ),
      column(
        4,
        align = "center",
        actionButton(
          "copy_btn",
          "Copy",
          style = "color: white;",
          icon = icon("clipboard"),
          width = "80%"
        )
      ),
      column(
        4,
        align = "center",
        downloadButton(
          outputId = "save_btn",
          label = "Save",
          icon = icon("download"),
          style = "width: 80%;"
        )
      )
    )
  )
}

## Citation rules: appended to BIBLIO_AI_RESPONSE_RULES
BIBLIO_AI_CITATION_RULES <- paste0(
  "Citation rules: when you refer to a document, author or source of the collection, ",
  "use only those that appear in the data above, with exactly the identifier given there, ",
  "and describe a document only through the title and fields provided: do not invent ",
  "titles, findings or content, and do not present any other publication as part of the ",
  "collection or of these results. If the data do not list documents, do not attribute ",
  "any specific publication to the collection. General methodological references ",
  "(e.g. the works that introduced a method, indicator or map used here) may be cited, ",
  "but only as methodological background and explicitly outside the collection."
)

## Appended as the last part of every Biblio AI prompt (see geminiPrepareImage)
BIBLIO_AI_RESPONSE_RULES <- paste0(
  "Response rules: give a contextualized interpretation of these results only, ",
  "and end the response when the interpretation is complete. Do not close with ",
  "questions to the user, offers of further help, or suggestions of additional ",
  "analyses or next steps (e.g. 'How would you like to proceed?'). ",
  "The user cannot reply in this interface. ",
  BIBLIO_AI_CITATION_RULES
)

biblioAiPrompts <- function(values, activeTab) {
  ## ROle definition for Gemini as Biblio AI assistant
  promptInitial <- "You are Biblio AI, an AI assistant integrated within Biblioshiny. Your task is to support researchers in interpreting and critically discussing the results of their bibliometric analyses, offering insights and contextual explanations grounded in the data provided. "

  switch(
    activeTab,
    "mainInfo" = {
      prompt <- paste0(
        "Provide an interpretation of these statistics summarizing the bibliographic collection. ",
        "Focus on key metrics such as the number of documents, sources, authors, and citations, ",
        "and discuss what they reveal about the scope, productivity, and impact of the collection. ",
        "This is the list of statistics: ",
        merge_df_to_string(values$TABvb)
      )
    },
    "lifeCycle" = {
      prompt <- paste0(
        "Analyze the provided 'life cycle' plots showing the bibliographic collection's scientific production fitted to a logistic growth model. ",
        "You have been provided with: (1) an ANNUAL plot showing yearly publication counts, (2) a CUMULATIVE plot showing the total publications over time, ",
        "and (3) the logistic model parameters and goodness-of-fit metrics.\n\n",

        "Please provide a comprehensive interpretation covering:\n",
        "1. GROWTH PATTERN: Describe the overall growth trajectory (exponential, linear, or saturation phase). ",
        "Identify the inflection point where growth rate changes.\n",
        "2. MODEL FIT: Evaluate how well the logistic curve fits the observed data based on the provided metrics (R\u{00B2}, RMSE, etc.). ",
        "Comment on any systematic deviations.\n",
        "3. KEY PARAMETERS: Interpret the logistic model parameters:\n",
        "   - K (carrying capacity): the estimated maximum cumulative production\n",
        "   - r (growth rate): the intrinsic rate of increase\n",
        "   - t\u{2080} (inflection point): when maximum growth rate occurred\n",
        "4. TRENDS AND PHASES: Identify distinct phases in the publication timeline:\n",
        "   - Emergence phase (slow initial growth)\n",
        "   - Expansion phase (rapid growth)\n",
        "   - Maturity/saturation phase (if present)\n",
        "5. SCIENTIFIC IMPLICATIONS: Discuss what these patterns suggest about the research field's maturity, ",
        "potential factors influencing growth (e.g., funding, technological advances, paradigm shifts), ",
        "and future trajectories. Is the field still growing or approaching saturation?\n\n",

        "Provide your analysis in a structured format with clear sections.",
        "This a the list of statistics: Parameters ",
        merge_df_to_string(values$DLC$parameters),
        ", parameters_real_years ",
        merge_df_to_string(values$DLC$parameters_real_years),
        ", and goodness_of_fit ",
        merge_df_to_string(values$DLC$metrics)
      )
    },
    "threeFieldPlot" = {
      prompt <- paste0(
        "Provide an interpretation of this Three-Field Plot. The central field represents the target metadata,",
        " while the left and the right fields are the destination metadata. The plot visualizes the connections",
        " among these three dimensions by linking the target field witgh the two other metadata.",
        " Analyze the structure of the network, and describe how these elements are interconnected."
      )
    },
    "authorsProdOverTime" = {
      docs <- apot2Docs(values$AUProdOverTime, n = 3) %>% merge_df_to_string()
      prompt <- paste0(
        "Provide an interpretation of this 'Authors\u{2019} Production Over Time' plot, which displays bibliometric trends",
        " for the top authors in the field. For each author, the red horizontal line represents their scientific timeline,",
        " indicating the span of their active publishing years. Each bubble corresponds to a publication year: its size reflects",
        " the number of articles published that year, while the color intensity represents the total number of citations per year (TC/year).",
        " Analyze the evolution of individual authors\u{2019} productivity and impact, identifying key periods of activity, citation peaks, ",
        "and possible shifts in research influence over time. A list of the most three cited-per-year articles for each author is provided: ",
        docs
      )
    },
    "correspAuthorCountry" = {
      countries <- merge_df_to_string(country2collab(values$TABCo))
      prompt <- paste0(
        "Provide an interpretation of this 'Corresponding Author\u{2019}s Country Collaboration Plot'. The plot displays the number of scientific publications",
        " by corresponding authors for each country, distinguishing between Single Country Publications (SCP) and Multiple Country Publications (MCP). ",
        "SCP represents articles authored exclusively within one country, while MCP refers to collaborative works involving authors from different countries. ",
        "The MCP Ratio, calculated as MCP divided by the total number of publications, indicates the extent of international collaboration. ",
        "Focus on identifying the most productive countries, comparing their levels of international collaboration, and discussing the balance between domestic ",
        "and global research engagement. A list of the most 20 frequent countries is provided: ",
        countries
      )
    },
    "mostLocalCitDoc" = {
      docs <- localCit2docs(values$TABLocDoc, n = 20) %>% merge_df_to_string()
      prompt <- paste0(
        "Provide an interpretation of this table reporting the most locally and globally cited articles in the collection. Global Citations (GC) represent the total",
        " number of citations a document has received across all records indexed in the bibliographic database, indicating its overall scholarly impact. Local Citations (LC),",
        " on the other hand, count the number of citations a document has received within this specific dataset, reflecting its relevance to the focused research field. ",
        "Both indicators are normalized by NTC (Normalized Total Citations), which adjusts citation counts relative to the average number of citations for publications from the same year.",
        " This normalization allows for fair comparison across time. Focus on identifying articles with strong global influence, local relevance, or both.",
        "A list of the most 20 local cited articles is provided: ",
        docs
      )
    },
    "trendTopic" = {
      prompt <- paste0(
        "Provide an interpretation of this trend topics plot, where each year is associated with the k words that have the highest annual median frequency. ",
        "For each word, the light blue line represents the interquartile range (from the first to the third quartile) of its frequency time series, and the central",
        "point marks the median value. The size of the bubbles is proportional to the annual frequency, reflecting the relative prominence of each term over time. "
      )
    },
    "ReferenceSpect" = {
      references <- merge_df_to_string(values$res$peaks)
      sequenceTop5 <- values$res$Sequences %>%
        filter(Class != "") %>%
        group_by(Class) %>%
        slice_max(Freq, n = 5) %>%
        rename("Totale Citation" = "Freq")
      prompt <- paste0(
        "Provide an interpretation of this Reference Publication Year Spectroscopy plot (RPYS, Marx et al. 2014, JAIST).",
        " The black line shows the number of cited references by publication year. ",
        "The red line represents the deviation from the 5-year median citation frequency.",
        " This highlights peak years of historical significance. A list of the most cited references is provided for the first ten peak years identified by the red line,",
        " along with their citation frequencies: ",
        references,
        "\nIn addition, please highlight which references are the most important according to the following categories: Hot Paper, Life Cycle, Sleeping Beauty,",
        "
                         and Constant Performer (Thor A. et al. 2018, Identifying single influential publications in a research field: new analysis opportunities of the CRExplorer. Scientometrics).",
        " Below is the list of references with their assigned category.",
        sequenceTop5
      )
    },
    "coOccurenceNetwork" = {
      prompt <- paste0(
        "Provide an interpretation of this 'word co-occurrence' network.",
        " Focus on the structure of the network, the presence of communities (topics), and the relevance of the most connected terms."
      )
      if (!is.null(values$cocnet$doc2clust)) {
        docs <- merge_df_to_string(doc2clust(values$cocnet))
        prompt <- paste0(
          prompt,
          " Here there is the list of three most central articles for each cluster: ",
          docs,
          ". Also describe the articles belonging to each community."
        )
      }
    },
    "thematicMap" = {
      docs <- merge_df_to_string(doc2clust(values$TM))
      prompt <- paste0(
        "Provide an interpretation of this 'strategic map'",
        "Here there is the list of three most central articles for each cluster: ",
        docs,
        ". Focus on the structure of the strategic map, the description of clusters and their centrality and density measures, and the description of the articles belonging to them."
      )
    },
    "thematicEvolution" = {
      prompt <- paste0(
        "Provide an interpretation of these plots.",
        "The first plot illustrates topic evolution across different time periods, showing how thematic areas develop or shift over time. ",
        "The other plots display strategic maps for each period, highlighting the positioning of topics based on centrality and density. ",
        "Focus on identifying emerging, declining, or stable topics and their strategic importance."
      )
    },
    "factorialAnalysis" = {
      prompt <- "Provide an interpretation of this 'factorial map'. Focus on the structure of the map, the presence of clusters, and the relevance of the most contributing terms."
    },
    "coCitationNetwork" = {
      prompt <- "Provide an interpretation of this 'co-citation' network. Focus on the structure of the network, the presence of communities, and the relevance of the most connected terms."
    },
    "historiograph" = {
      titles <- hist2docs(values$histPlotVis$VIS$x$nodes) %>%
        merge_df_to_string()
      prompt <- paste0(
        "Interpret this historiograph, a temporal citation network built by mapping direct citation links among documents. ",
        "Highlight the main citation paths, pivotal works, and any notable temporal trends in knowledge development, looking also to the article titles and their topics.",
        " Focus on the temporal evolution of each cluster",
        "Here there is the list of each paper (node) and its title: ",
        titles
      )
    },
    "collabNetwork" = {
      prompt <- paste0(
        "Provide an interpretation of this 'collaboration' network",
        ". Focus on the structure of the network, the presence of communities, and the relevance of the most connected terms."
      )
    },
    "couplingNetwork" = {
      prompt <- paste0(
        "Provide an interpretation of this bibliographic 'coupling' network. ",
        "Two units (documents, authors or sources) are coupled when they share cited references; ",
        "the more references they share, the stronger the link. ",
        "Focus on the structure of the network, the presence of communities (research fronts), ",
        "and the relevance of the most central and most strongly coupled units."
      )
    },
    "multiplexCoupling" = {
      prompt <- paste0(
        "Provide an interpretation of this 'Multiplex Coupling' analysis. The same documents are linked in two layers: ",
        "the references layer links documents that share cited references (bibliographic coupling), the topic layer links ",
        "documents that share keywords. The clusters of the references layer are the roots (the intellectual bases ",
        "their documents share, named after the titles of their strongest references), the clusters of the topic layer ",
        "are the themes (named after the ",
        "keywords of their documents). A root and a theme are linked when the theme holds more documents of the root ",
        "than expected under independence (standardized residual above 2) and at least a minimum number of them. ",
        "A root linked to two or more themes is branching (a tradition spread over several subjects), a theme linked to ",
        "two or more roots is convergent (a subject where different traditions meet), a root or theme with a single ",
        "link is consolidated, one with no link is dispersed. ",
        "You have been provided with three plots: (1) the roots x themes matrix, where each cell is the number of ",
        "documents and red cells hold more documents than expected; (2) the links between roots (left) and themes ",
        "(right); (3) the plane of the pairs of roots, placed by how close the two roots are in references (horizontal) ",
        "and in topics (vertical), relative to two random documents: top left are roots with different references that ",
        "write about similar things. ",
        "Please discuss: (1) the main roots and the intellectual traditions they represent, looking at their strongest ",
        "references; (2) the branching roots and the themes they spread into; (3) the convergent themes and the ",
        "traditions that meet in them; (4) the pairs of roots close in topics but distant in references; (5) the overall ",
        "agreement between the two layers and the stability of the clusters, and what it implies for the reliability ",
        "of the results. ",
        mpx2GeminiText(values$MPX)
      )
    },
    "collabWorldMap" = {
      #values$WMGemini
      prompt <- paste0(
        "Provide an interpretation of this \u{2018}Countries\u{2019} Collaboration World Map\u{2019}. The map visualizes international scientific ",
        "collaboration by showing, for each country, the total number of articles with at least one contributing author. ",
        "The color intensity of each country is proportional to its research output. The connecting lines represent collaborative ",
        "links between countries, based on co-authorship across all authors (not only corresponding authors). ",
        "Focus on identifying major hubs of scientific production, key international partnerships, and global patterns of collaboration."
      )
    },
    "bradford" = {
      prompt <- paste0(
        "Provide an interpretation of this Bradford bibliograph and Bradford\u{2019}s Law analysis. ",
        "The plot shows the cumulative number of articles (y-axis) against the logarithm of source rank (x-axis). ",
        "The solid black line is the empirical curve and the dashed red line is the theoretical fitted Bradford distribution: C(r) = a + b * log(r). ",
        "The three shaded zones represent the Bradford zones: Zone 1 (core journals), Zone 2 (intermediate), and Zone 3 (periphery). ",
        "Each zone contains approximately one-third of the total articles, but the number of journals increases geometrically (ratio 1:k:k^2). ",
        "Focus on: (1) the degree of concentration vs dispersion in the field\u{2019}s publication landscape, ",
        "(2) the shape of the curve (steep initial drop = high concentration, flatter = more dispersion), ",
        "(3) how well the empirical data fits the theoretical Bradford distribution (R-squared and KS test), ",
        "(4) the Bradford multiplier k and what it reveals about the zone structure, ",
        "(5) identifying and discussing the core journals and their role in the field."
      )
    },
    "lotka" = {
      prompt <- paste0(
        "Provide an interpretation of this Lotka\u{2019}s Law plot and analysis. ",
        "The plot shows the author productivity distribution: the percentage of authors (y-axis) who published a given number of documents (x-axis). ",
        "Three curves are displayed: (1) the solid black line is the empirical distribution, ",
        "(2) the dashed red line is the theoretical Lotka\u{2019}s Law with Beta=2 (inverse square law), ",
        "(3) the dot-dash blue line is the fitted generalized inverse power law with the estimated Beta. ",
        "Lotka\u{2019}s Law states that f(n) = C / n^Beta, where f(n) is the proportion of authors publishing n articles. ",
        "Focus on: (1) how well the empirical data fits the theoretical (Beta=2) and fitted distributions (KS test results), ",
        "(2) the estimated Beta value and what it reveals about productivity concentration in the field, ",
        "(3) the proportion of single-paper authors vs prolific authors, ",
        "(4) whether Beta > 2 (more concentrated, typical of niche fields) or Beta < 2 (more dispersed, typical of broad fields), ",
        "(5) implications for the field\u{2019}s author productivity patterns."
      )
    },
    {
      prompt <- paste0(
        "Provide an interpretation of this plot created with \u{2018}bibliometrix R Package\u{2019}"
      )
    }
  )
  prompt <- paste0(promptInitial, prompt)
  #if (!activeTab %in% c("mainInfo", "thematicMap", "trendTopic")) prompt <- paste0(prompt, " Provide also scientific references about the methodological description")
  return(prompt)
}


geminiParameterPrompt <- function(values, activeTab, input) {
  if ("DB_Original" %in% names(values$M)) {
    DB <- unique(values$M$DB_Original)
    if (length(DB) > 1) {
      DB[length(DB)] <- paste0("and ", DB[length(DB)])
    }
    DB <- gsub("ISI", "WOS", paste0(DB, collapse = ", "))

    DB <- paste0(
      "databases ",
      DB,
      " merged by Bibliometrix R package routines."
    )
  } else {
    if (values$M$DB[1] == "ISI") {
      DB <- "WOS"
    } else {
      DB <- values$M$DB[1]
    }
    DB <- paste0("database ", DB, ".")
  }
  txt <- paste0(
    "The analysis was performed on a collection downloaded from the following bibliographic ",
    DB
  )
  missingTags <- values$missingdf %>%
    filter(status %in% "Completely missing") %>%
    pull(description)
  if (length(missingTags) > 0) {
    if ("DB_Original" %in% names(values$M)) {
      txt1 <- paste0(
        " Some metadata fields like ",
        paste0(missingTags, collapse = ", "),
        " are missing due to limitations in the merging process and 
                                                           non-standard formats across databases."
      )
      txt <- paste0(txt, txt1)
    }
  }

  switch(
    activeTab,
    "mainInfo" = {
      req(values$TABvb)
    },
    "lifeCycle" = {
      req(values$DLC)
    },
    "threeFieldPlot" = {
      req(values$TFP)
      txt <- paste0(
        txt,
        " This graph was generated with the following parameters: target field '",
        input$CentralField,
        "', right field '",
        input$RightField,
        "', and left field '",
        input$LeftField,
        "'."
      )
    },
    "trendTopic" = {
      req(values$trendTopics)
      txt <- paste0(
        txt,
        " This graph was generated with the following parameters: ",
        merge_df_to_string(values$trendTopics$params)
      )
    },
    "authorsProdOverTime" = {
      req(values$AUProdOverTime)
    },
    "correspAuthorCountry" = {
      req(values$TABCo)
    },
    "mostLocalCitDoc" = {
      req(values$TABLocDoc)
    },
    "ReferenceSpect" = {
      req(values$res)
    },
    "coOccurenceNetwork" = {
      req(values$COCnetwork)
      txt <- paste0(
        txt,
        " This graph was generated with the following parameters: ",
        merge_df_to_string(values$cocnet$params)
      )
    },
    "thematicMap" = {
      req(values$TMmap)
      txt <- paste0(
        txt,
        "  This graph was generated with the following parameters: ",
        merge_df_to_string(values$TM$params)
      )
    },
    "thematicEvolution" = {
      req(values$nexus)
      txt <- paste0(
        txt,
        " The following parameters were used for each strategic map: ",
        merge_df_to_string(values$nexus$TM[[1]]$params)
      )
    },
    "factorialAnalysis" = {
      req(values$plotCS)
      txt <- paste0(
        txt,
        "  This graph was generated with the following parameters: ",
        merge_df_to_string(values$CS$params)
      )
    },
    "coCitationNetwork" = {
      req(values$COCITnetwork)
      txt <- paste0(
        txt,
        "  This graph was generated with the following parameters: ",
        merge_df_to_string(values$cocitnet$params)
      )
    },
    "historiograph" = {
      req(values$histPlotVis$VIS)
    },
    "collabNetwork" = {
      req(values$COLnetwork$VIS)
      txt <- paste0(
        txt,
        "  This graph was generated with the following parameters: ",
        merge_df_to_string(values$colnet$params)
      )
    },
    "couplingNetwork" = {
      req(values$CPLnetwork$VIS)
      txt <- paste0(
        txt,
        "  This graph was generated with the following parameters: ",
        merge_df_to_string(values$cplnet$params)
      )
    },
    "multiplexCoupling" = {
      req(values$MPX)
      # the seed is in both the coupling and the clustering parameters
      mpxParams <- rbind(values$MPX$params, values$MPX$clusters$params)
      mpxParams <- mpxParams[!duplicated(mpxParams$params), ]
      txt <- paste0(
        txt,
        " This analysis was performed with the following parameters: ",
        merge_df_to_string(mpxParams)
      )
    },
    "collabWorldMap" = {
      req(values$WMmap)
    },
    "bradford" = {
      req(values$bradford)
      s <- values$bradford$stat
      zs <- values$bradford$zoneSummary
      txt <- paste0(
        txt,
        " Bradford's Law analysis results: ",
        "Fitted model C(r) = ", round(s$a, 2), " + ", round(s$b, 2), " * log(r), ",
        "R-squared = ", round(s$R2, 4), ", ",
        "Bradford multiplier k = ", round(s$k, 2), ", ",
        "KS test p-value = ", format.pval(s$ks.pvalue, digits = 3), ". ",
        "Zone summary: ", merge_df_to_string(zs)
      )
    },
    "lotka" = {
      req(values$lotka)
      s <- values$lotka$stat
      txt <- paste0(
        txt,
        " Lotka's Law analysis results: ",
        "Estimated Beta = ", round(s$Beta, 4), ", ",
        "Constant C = ", round(s$C, 4), ", ",
        "R-squared = ", round(s$R2, 4), ", ",
        "KS p-value (theoretical Beta=2) = ", format.pval(s$ks.theo.pvalue, digits = 3), ", ",
        "KS p-value (fitted Beta) = ", format.pval(s$ks.fit.pvalue, digits = 3), ". ",
        "Author productivity table: ", merge_df_to_string(values$lotka$AuthorProd)
      )
    }
  )
  return(txt)
}



geminiWaitingMessage <- function(values, activeTab) {
  messageTxt <- "\u{231B} Thinking..."

  switch(
    activeTab,
    "mainInfo" = {
      req(values$TABvb)
      values$MainInfoGemini <- messageTxt
    },
    "lifeCycle" = {
      req(values$DLC)
      values$DLCGemini <- messageTxt
    },
    "threeFieldPlot" = {
      req(values$TFP)
      values$TFPGemini <- messageTxt
    },
    "authorsProdOverTime" = {
      req(values$AUProdOverTime)
      values$ApotGemini <- messageTxt
    },
    "correspAuthorCountry" = {
      req(values$TABCo)
      values$MostRelCountriesGemini <- messageTxt
    },
    "mostLocalCitDoc" = {
      req(values$TABLocDoc)
      values$MostLocCitDocsGemini <- messageTxt
    },
    "trendTopic" = {
      req(values$trendTopics)
      values$trendTopicsGemini <- messageTxt
    },
    "ReferenceSpect" = {
      req(values$res)
      values$rpysGemini <- messageTxt
    },
    "coOccurenceNetwork" = {
      req(values$COCnetwork)
      values$cocGemini <- messageTxt
    },
    "thematicMap" = {
      req(values$TM)
      values$TMGemini <- messageTxt
    },
    "thematicEvolution" = {
      req(values$nexus)
      values$TEGemini <- messageTxt
    },
    "factorialAnalysis" = {
      req(values$plotCS)
      values$CSGemini <- messageTxt
    },
    "coCitationNetwork" = {
      req(values$COCITnetwork)
      values$cocitGemini <- messageTxt
    },
    "historiograph" = {
      req(values$histPlotVis$VIS)
      values$histGemini <- messageTxt
    },
    "collabNetwork" = {
      req(values$COLnetwork$VIS)
      values$colGemini <- messageTxt
    },
    "couplingNetwork" = {
      req(values$CPLnetwork$VIS)
      values$cplGemini <- messageTxt
    },
    "multiplexCoupling" = {
      req(values$MPX)
      values$MPXGemini <- messageTxt
    },
    "collabWorldMap" = {
      req(values$WMmap)
      values$WMGemini <- messageTxt
    },
    "bradford" = {
      req(values$bradford)
      values$BradfordGemini <- messageTxt
    },
    "lotka" = {
      req(values$lotka)
      values$LotkaGemini <- messageTxt
    }
  )
  return(values)
}

## Map activeTab to reactive field name in values
geminiFieldName <- function(activeTab) {
  switch(
    activeTab,
    "mainInfo" = "MainInfoGemini",
    "lifeCycle" = "DLCGemini",
    "threeFieldPlot" = "TFPGemini",
    "authorsProdOverTime" = "ApotGemini",
    "correspAuthorCountry" = "MostRelCountriesGemini",
    "mostLocalCitDoc" = "MostLocCitDocsGemini",
    "trendTopic" = "trendTopicsGemini",
    "ReferenceSpect" = "rpysGemini",
    "coOccurenceNetwork" = "cocGemini",
    "thematicMap" = "TMGemini",
    "thematicEvolution" = "TEGemini",
    "factorialAnalysis" = "CSGemini",
    "coCitationNetwork" = "cocitGemini",
    "historiograph" = "histGemini",
    "collabNetwork" = "colGemini",
    "couplingNetwork" = "cplGemini",
    "multiplexCoupling" = "MPXGemini",
    "collabWorldMap" = "WMGemini",
    "bradford" = "BradfordGemini",
    "lotka" = "LotkaGemini",
    NULL
  )
}

## Prepare image files for Gemini (synchronous part of geminiPromptImage)
geminiPrepareImage <- function(obj, type, prompt, key, desc, values) {
  # Check that the Gemini endpoint is reachable.
  #
  # This used to call the lower-case is_online, which no longer exists in the
  # app: utils.R renamed it is_Online and this call site was not updated. R
  # resolved the old name against httr2's function of that name -- that is,
  # curl::has_internet() -- which probes generic connectivity and returns FALSE
  # behind a proxy or with filtered DNS even when the endpoint is perfectly
  # reachable, blocking Biblio AI on a working network.
  #
  # The question that matters here is whether the service about to be called can
  # be reached, so the probe targets the Gemini endpoint rather than the network
  # at large.
  if (!is_Online(url = GEMINI_ENDPOINT_HOST)) {
    return(list(
      prompt = NULL,
      image_paths = NULL,
      error_msg = paste0(
        '\u{26A0}\u{FE0F} **Note**: Biblio AI could not reach ',
        GEMINI_ENDPOINT_HOST,
        '. Check your internet connection, and any proxy or firewall that may be blocking it.'
      )
    ))
  }
  # Check Chrome browser
  if (is.null(values$Chrome_url)) {
    return(list(
      prompt = NULL,
      image_paths = NULL,
      error_msg = '\u{26A0}\u{FE0F} **Note**: Biblio AI requires a **Chrome-based browser** (such as Google Chrome or Microsoft Edge) installed on your computer to work correctly.'
    ))
  }

  if (!key) {
    return(list(
      prompt = NULL,
      image_paths = NULL,
      error_msg = 'To access this feature, please provide a valid Gemini AI API key. You can obtain your API key by visiting the official <a href="https://aistudio.google.com/" target="_blank">Google AI Studio website</a>.'
    ))
  }

  # Build prompt with description
  if (!is.null(desc)) {
    prompt <- paste0(prompt, desc, collapse = ". ")
  }
  # The response rules close every Biblio AI prompt: the panel shows a single
  # answer and the user cannot reply to it.
  prompt <- paste0(prompt, " ", BIBLIO_AI_RESPONSE_RULES)

  # Convert plot to PNG
  file_path <- tempfile(fileext = ".png", tmpdir = getWD())

  result <- tryCatch({
    switch(
      type,
      "vis" = {
        plot2pngGemini(obj, filename = file_path, type = "vis")
      },
      "plotly" = {
        plot2pngGemini(obj, filename = file_path, type = "plotly")
      },
      "multi" = {
        file_path <- obj
      },
      "text" = {
        file_path <- NULL
      },
      "ggplot2" = {
        ggsave(
          filename = file_path,
          plot = obj,
          dpi = 72,
          height = 7,
          width = 14,
          bg = "transparent"
        )
      }
    )
    NULL  # no error
  }, error = function(e) {
    conditionMessage(e)
  })

  if (!is.null(result)) {
    return(list(
      prompt = NULL,
      image_paths = NULL,
      error_msg = paste("Error preparing image:", result)
    ))
  }

  return(list(
    prompt = prompt,
    image_paths = file_path,
    error_msg = NULL
  ))
}

## Cleanup temporary files after Gemini API call
geminiCleanupFiles <- function(image_paths) {
  if (!is.null(image_paths[1])) {
    tryCatch({
      filename_html <- paste0(tools::file_path_sans_ext(image_paths), ".html")
      existing <- c(image_paths, filename_html)
      existing <- existing[file.exists(existing)]
      if (length(existing) > 0) file.remove(existing)
      dirs <- paste0(tools::file_path_sans_ext(image_paths), "_files")
      dirs <- dirs[dir.exists(dirs)]
      if (length(dirs) > 0) unlink(dirs, recursive = TRUE)
    }, error = function(e) {
      # Silently ignore cleanup errors
    })
  }
}

## Prepare all data for async Gemini call (synchronous orchestration)
geminiPrepareAll <- function(values, activeTab, input) {
  field <- geminiFieldName(activeTab)
  if (is.null(field)) {
    return(list(field = "MainInfoGemini", can_proceed = FALSE,
                error_msg = "Unsupported tab for Biblio AI."))
  }

  # Build description
  gemini_additional <- values$gemini_additional
  gemini_model_parameters <- values$gemini_model_parameters
  if (!is.null(gemini_additional) && gemini_additional != "") {
    desc <- paste0(
      values$collection_description,
      gemini_additional,
      gemini_model_parameters,
      collapse = ". "
    )
  } else {
    desc <- paste0(
      values$collection_description,
      gemini_model_parameters,
      collapse = ". "
    )
  }

  # Build prompt
  prompt <- biblioAiPrompts(values, activeTab)

  # Determine obj and type for each tab
  obj <- NULL
  type <- "text"

  switch(
    activeTab,
    "mainInfo" = {
      obj <- NULL
      type <- "text"
    },
    "lifeCycle" = {
      files <- DLC2Gemini(values$DLCplotYear, values$DLCplotCum)
      obj <- files
      type <- "multi"
    },
    "threeFieldPlot" = {
      obj <- values$TFP
      type <- "plotly"
    },
    "authorsProdOverTime" = {
      obj <- values$AUProdOverTime$graph
      type <- "ggplot2"
    },
    "correspAuthorCountry" = {
      obj <- values$MRCOplot
      type <- "ggplot2"
    },
    "mostLocalCitDoc" = {
      obj <- NULL
      type <- "text"
    },
    "trendTopic" = {
      obj <- values$trendTopics$graph
      type <- "ggplot2"
    },
    "ReferenceSpect" = {
      obj <- values$res$spectroscopy
      type <- "ggplot2"
    },
    "coOccurenceNetwork" = {
      obj <- values$COCnetwork$VIS
      type <- "vis"
    },
    "thematicMap" = {
      obj <- values$TMmap
      type <- "plotly"
    },
    "thematicEvolution" = {
      files <- TE2Gemini(values$nexus, values$TEplot)
      obj <- files
      type <- "multi"
    },
    "factorialAnalysis" = {
      obj <- values$plotCS
      type <- "plotly"
    },
    "coCitationNetwork" = {
      obj <- values$COCITnetwork$VIS
      type <- "vis"
    },
    "historiograph" = {
      obj <- values$histPlotVis$VIS
      type <- "vis"
    },
    "collabNetwork" = {
      obj <- values$COLnetwork$VIS
      type <- "vis"
    },
    "couplingNetwork" = {
      obj <- values$CPLnetwork$VIS
      type <- "vis"
    },
    "multiplexCoupling" = {
      obj <- MPX2Gemini(values$MPX)
      type <- "multi"
    },
    "collabWorldMap" = {
      obj <- values$WMmap$g
      type <- "plotly"
    },
    "bradford" = {
      obj <- values$bradford$graph
      type <- "ggplot2"
    },
    "lotka" = {
      obj <- values$lotka$g
      type <- "ggplot2"
    }
  )

  # Prepare image (synchronous)
  prep <- geminiPrepareImage(
    obj = obj,
    type = type,
    prompt = prompt,
    key = values$geminiAPI,
    desc = desc,
    values = values
  )

  if (!is.null(prep$error_msg)) {
    return(list(
      field = field,
      can_proceed = FALSE,
      error_msg = prep$error_msg,
      prompt = NULL,
      image_paths = NULL
    ))
  }

  return(list(
    field = field,
    can_proceed = TRUE,
    error_msg = NULL,
    prompt = prep$prompt,
    image_paths = prep$image_paths
  ))
}

geminiSave <- function(values, activeTab) {
  switch(
    activeTab,
    "mainInfo" = {
      gemini <- values$MainInfoGemini
    },
    "lifeCycle" = {
      gemini <- values$DLCGemini
    },
    "threeFieldPlot" = {
      gemini <- values$TFPGemini
    },
    "authorsProdOverTime" = {
      gemini <- values$ApotGemini
    },
    "correspAuthorCountry" = {
      gemini <- values$MostRelCountriesGemini
    },
    "mostLocalCitDoc" = {
      gemini <- values$MostLocCitDocsGemini
    },
    "trendTopic" = {
      gemini <- values$trendTopicsGemini
    },
    "ReferenceSpect" = {
      gemini <- values$rpysGemini
    },
    "coOccurenceNetwork" = {
      gemini <- values$cocGemini
    },
    "thematicMap" = {
      gemini <- values$TMGemini
    },
    "thematicEvolution" = {
      gemini <- values$TEGemini
    },
    "factorialAnalysis" = {
      gemini <- values$CSGemini
    },
    "coCitationNetwork" = {
      gemini <- values$cocitGemini
    },
    "historiograph" = {
      gemini <- values$histGemini
    },
    "collabNetwork" = {
      gemini <- values$colGemini
    },
    "couplingNetwork" = {
      gemini <- values$cplGemini
    },
    "multiplexCoupling" = {
      gemini <- values$MPXGemini
    },
    "collabWorldMap" = {
      gemini <- values$WMGemini
    },
    "bradford" = {
      gemini <- values$BradfordGemini
    },
    "lotka" = {
      gemini <- values$LotkaGemini
    }
  )
  if (is.null(gemini)) {
    gemini <- "Click 'Ask Biblio AI' for help. "
  }
  return(gemini)
}

## Summarize document with Gemini AI ---
summaryAI <- function(values, i, model) {
  # Construct the prompt for Gemini AI
  prompt <- paste0(
    "Summarize the content of the following publication",
    " in no more than 250 words. ",
    "Title: ",
    values$M$TI[i],
    "Authors: ",
    values$M$AU[i],
    "Journal: ",
    values$M$SO[i],
    "Publication Year: ",
    values$M$PY[i],
    "Abstract: ",
    values$M$AB[i],
    "DOI: ",
    values$M$DI[i],
    "Try to access to article website using its DOI and extract more information about the article content. ",
    "If the article is open access, try to extract the full text and summarize it. ",
    "If the article is not open access, try to extract more information from the article website. ",
    "If you cannot access to the article website, just summarize the content using the title and the abstract. ",
    "Do not mention that you are an AI model. ",
    "Do not mention that you cannot access to the article website. ",
    "Do not mention that you do not have access to the full text. ",
    "Just provide the summary. "
  )

  # Gemini AI call
  res <- tryCatch(
    {
      gemini_ai(
        image = NULL,
        prompt = prompt,
        model = model,
        image_type = "png",
        retry_503 = 2,
        api_key = NULL
      )
    },
    error = function(e) {
      "Error generating automatic summary."
    }
  )

  return(res)
}


## Normalize abstract text
normalize_uppercase_text <- function(text) {
  # Check that input is a character string
  if (!is.character(text) || length(text) != 1) {
    stop("Input must be a character string")
  }

  # Convert everything to lowercase
  text_lower <- tolower(text)

  # Capitalize the first letter of the text
  text_lower <- paste0(
    toupper(substring(text_lower, 1, 1)),
    substring(text_lower, 2)
  )

  # Pattern to identify end of sentence followed by space and letter
  # Considers period, exclamation mark, question mark
  text_normalized <- gsub(
    "([.!?])\\s+([a-z])",
    "\\1 \\U\\2",
    text_lower,
    perl = TRUE
  )

  # Handle common abbreviations that should not be followed by uppercase
  # Examples: Dr., Prof., etc., vs., i.e., e.g.
  common_abbrev <- c(
    "dr\\.",
    "prof\\.",
    "etc\\.",
    "vs\\.",
    "i\\.e\\.",
    "e\\.g\\.",
    "mr\\.",
    "mrs\\.",
    "ms\\.",
    "jr\\.",
    "sr\\.",
    "phd\\."
  )

  for (abbrev in common_abbrev) {
    # Convert to lowercase the letters after common abbreviations
    pattern <- paste0("(", abbrev, ")\\s+([A-Z])")
    text_normalized <- gsub(
      pattern,
      "\\1 \\L\\2",
      text_normalized,
      perl = TRUE,
      ignore.case = TRUE
    )
  }

  # Capitalize after colons (optional - common in academic titles)
  text_normalized <- gsub(
    "(:)\\s+([a-z])",
    "\\1 \\U\\2",
    text_normalized,
    perl = TRUE
  )

  return(text_normalized)
}

## To title upper case metadata fields
to_title_case <- function(texts, exclude_articles = TRUE) {
  # --- Input Validation ---
  # Check that the input is a character vector. If not, stop and show an error.
  if (!is.character(texts)) {
    stop("Input must be a character vector.")
  }

  # --- Configuration ---
  # Define a list of "small words" (articles, prepositions, conjunctions) that
  # should remain in lowercase unless they are the first or last word in the title.
  small_words <- c(
    "a",
    "an",
    "and",
    "as",
    "at",
    "but",
    "by",
    "for",
    "if",
    "in",
    "of",
    "on",
    "or",
    "the",
    "to",
    "up",
    "via",
    "with",
    "from",
    "into",
    "over",
    "upon",
    "down",
    "off",
    "out",
    "per",
    "than",
    "through",
    "under",
    "within",
    "without",
    "about",
    "across",
    "after",
    "against",
    "along",
    "among",
    "around",
    "before",
    "behind",
    "below",
    "beneath",
    "beside",
    "between",
    "beyond",
    "during",
    "except",
    "inside",
    "near",
    "since",
    "toward",
    "towards",
    "until",
    "where",
    "while"
  )

  # --- Helper Function ---
  # A helper function to capitalize the first letter of a single word.
  # It also handles hyphenated words (e.g., "state-of-the-art" -> "State-of-the-Art").
  capitalize_first <- function(word) {
    # Check for hyphens
    if (grepl("-", word)) {
      # If a hyphen exists, split the word into parts
      parts <- strsplit(word, "-")[[1]]
      # Capitalize the first letter of each part
      capitalized_parts <- sapply(parts, function(part) {
        if (nchar(part) > 0) {
          paste0(toupper(substring(part, 1, 1)), substring(part, 2))
        } else {
          part # Return empty parts as they are
        }
      })
      # Re-join the parts with a hyphen
      return(paste(capitalized_parts, collapse = "-"))
    } else {
      # If no hyphen, just capitalize the first letter of the word
      paste0(toupper(substring(word, 1, 1)), substring(word, 2))
    }
  }

  # --- Main Processing Logic ---
  # Use sapply() to apply the title-casing logic to each element of the input vector 'texts'.
  # 'sapply' iterates over the vector and collects the results into a new vector.
  # USE.NAMES = FALSE ensures the output is an unnamed vector.
  result_vector <- sapply(
    texts,
    function(single_text) {
      # Handle edge cases: return NA or empty strings without modification.
      if (is.na(single_text) || nchar(single_text) == 0) {
        return(single_text)
      }

      # Convert the entire string to lowercase to ensure consistency.
      text_lower <- tolower(single_text)

      # Split the string into a vector of words based on whitespace.
      words <- strsplit(text_lower, "\\s+")[[1]]

      # Apply capitalization based on the 'exclude_articles' flag.
      if (exclude_articles) {
        # If TRUE, apply capitalization selectively.
        capitalized_words <- sapply(seq_along(words), function(i) {
          word <- words[i]
          # Always capitalize the first word, the last word, or any word NOT in the 'small_words' list.
          if (i == 1 || i == length(words) || !word %in% small_words) {
            capitalize_first(word)
          } else {
            word # Otherwise, keep the small word in lowercase.
          }
        })
      } else {
        # If FALSE, capitalize every word.
        capitalized_words <- sapply(words, capitalize_first)
      }

      # Recombine the processed words into a single string, separated by spaces.
      paste(capitalized_words, collapse = " ")
    },
    USE.NAMES = FALSE
  )

  # Return the final vector of title-cased strings.
  return(result_vector)
}


merge_df_to_string <- function(df) {
  # Check if the input has at least two columns
  if (ncol(df) < 2) {
    stop("The data frame must have at least two columns.")
  }

  # Ensure the input is a data frame
  df <- as.data.frame(df)

  # Convert each row into a "param: value" format
  row_strings <- apply(df[, 1:2], 1, function(row) {
    paste0(row[1], ": ", row[2])
  })

  # Concatenate all row strings using "; " as separator
  final_string <- paste(row_strings, collapse = "; ")

  return(final_string)
}

plot2pngGemini <- function(p, filename, zoom = 2, type = "vis") {
  #html_name <- tempfile(fileext = ".html")
  # remove file extensions from filename
  filename_html <- tools::file_path_sans_ext(filename)
  temp_html <- paste0(filename_html, ".html")
  # selfcontained = FALSE everywhere: inlining the widget dependencies needs
  # pandoc, which bibliometrix does not depend on, and the page here is only a
  # scratch file screenshotted by biblioShot() and thrown away.
  switch(
    type,
    vis = {
      visSave(p, temp_html, selfcontained = FALSE)
    },
    plotly = {
      htmlwidgets::saveWidget(p, file = temp_html, selfcontained = FALSE)
    }
  )

  biblioShot(temp_html, zoom = zoom, file = filename, delay = 2.5)

  unlink(temp_html)
  unlink(paste0(filename_html, "_files"), recursive = TRUE)
}

getWD <- function() {
  home_path <- Sys.getenv("HOME")
  temp_path <- file.path(home_path, "temp")

  if (!dir.exists(temp_path)) {
    dir.create(temp_path, recursive = TRUE)
  }

  return(temp_path)
}

## save all plots of the life cycle analysis
DLC2Gemini <- function(DLCplotYear, DLCplotCum) {
  plots <- c("annual", "cumulative")
  files <- unlist(lapply(plots, function(x) {
    paste0(getWD(), "/plotDLC_", x, ".png")
  }))

  plot2pngGemini(DLCplotYear, filename = files[1], type = "plotly")
  plot2pngGemini(DLCplotCum, filename = files[2], type = "plotly")

  return(files)
}

## save all plots of the thematic evolution analysis
TE2Gemini <- function(nexus, plotTE) {
  K <- length(nexus$TM)
  periods <- nexus$Nodes %>% select(group) %>% distinct() %>% pull()
  files <- unlist(lapply(periods, function(x) {
    file.path(getWD(), paste0(x, "_period.png"))
  }))
  files <- c(file.path(getWD(), "Evolution_Plot.png"), files)

  plot2pngGemini(plotTE, filename = files[1], type = "plotly")

  for (k in 2:(K + 1)) {
    suppressMessages(ggsave(
      filename = files[k],
      plot = nexus$TM[[k - 1]]$map +
        ggplot2::labs(
          title = paste0("Period: ", periods[k - 1]),
          dpi = 72,
          height = 7,
          width = 14,
          bg = "transparent"
        )
    ))
  }
  return(files)
}

## save the matrix, links and pairs plots of the multiplex coupling
MPX2Gemini <- function(mc) {
  plots <- c("matrix", "links", "plane")
  files <- file.path(getWD(), paste0("Multiplex_", plots, ".png"))
  for (i in seq_along(plots)) {
    suppressMessages(ggsave(
      filename = files[i],
      plot = multiplexPlot(mc, plots[i]),
      dpi = 100,
      height = 8,
      width = 13,
      bg = "white"
    ))
  }
  files
}

## roots, themes and links of the multiplex coupling as text for Biblio AI
mpx2GeminiText <- function(mc) {
  cl <- mc$clusters
  s <- cl$roots
  th <- cl$themes
  roots <- paste0(
    "R", s$cluster, " '", s$terms, "' (", s$size, " documents, ", s$structure,
    ifelse(s$themes == "", "", paste0(", linked to ", gsub("(\\d+)", "T\\1", s$themes))),
    "; strongest references: ", trimws(s$references), ")",
    collapse = "; "
  )
  themes <- paste0(
    "T", th$cluster, " '", th$terms, "' (", th$size, " documents, ", th$structure,
    ifelse(th$roots == "", "", paste0(", linked to ", gsub("(\\d+)", "R\\1", th$roots))),
    ")",
    collapse = "; "
  )
  links <- paste0(
    "R", cl$links$root, " -> T", cl$links$theme, ": ", cl$links$n, " documents, residual ",
    round(cl$links$residual, 2),
    collapse = "; "
  )
  paste0(
    "ROOTS: ", roots, ". THEMES: ", themes, ". LINKS: ", links, ". ",
    "Agreement between roots and themes (normalized mutual information): ", round(cl$NMI, 2), ". ",
    "Stability of the clusters (adjusted Rand index between single clustering runs, 1 = identical): roots ",
    round(cl$agreement[["roots"]], 2), ", themes ", round(cl$agreement[["themes"]], 2), "."
  )
}

copy_to_clipboard <- function(x) {
  # Check the operating system
  sys_info <- Sys.info()
  os_type <- tolower(sys_info["sysname"])

  # Convert the object to a string if it is not already
  if (!is.character(x)) {
    x <- capture.output(print(x))
  }

  # Copy to clipboard based on the operating system
  if (os_type == "windows") {
    writeClipboard(x)
  } else if (os_type == "darwin") {
    # macOS
    con <- pipe("pbcopy", "w")
    writeLines(x, con)
    close(con)
  } else if (os_type == "linux") {
    # Use xclip or xsel, if available
    if (nzchar(Sys.which("xclip"))) {
      con <- pipe("xclip -selection clipboard", "w")
      writeLines(x, con)
      close(con)
    } else if (nzchar(Sys.which("xsel"))) {
      con <- pipe("xsel --clipboard --input", "w")
      writeLines(x, con)
      close(con)
    } else {
      stop(
        "Neither 'xclip' nor 'xsel' are available. Please install one of them to use the clipboard on Linux."
      )
    }
  } else {
    stop("Unrecognized or unsupported operating system.")
  }
}

## Convert the Markdown returned by Gemini (or an abstract) into HTML.
## The Markdown is parsed by commonmark (through shiny::markdown), so nested
## emphasis, nested lists and continuation lines are handled; LaTeX math is
## turned into plain HTML first, since the box does not load MathJax.
gemini_to_html <- function(text, font_size = "16px") {
  text <- trimws(paste(text, collapse = "\n"))
  body <- as.character(shiny::markdown(latex_to_html(text)))
  # no newlines between tags: the Biblio AI box uses white-space: pre-wrap
  body <- gsub(">\\s*\n\\s*<", "><", body)
  body <- gsub("\n", " ", body, fixed = TRUE)

  css <- paste0(
    "<style>",
    ".biblio-ai-text h1,.biblio-ai-text h2,.biblio-ai-text h3,",
    ".biblio-ai-text h4,.biblio-ai-text h5,.biblio-ai-text h6",
    "{color:#333;border-bottom:1px solid #007acc;padding-bottom:4px;",
    "margin:14px 0 6px 0;font-size:1em;font-weight:bold;}",
    ".biblio-ai-text h1{font-size:1.3em;}",
    ".biblio-ai-text h2{font-size:1.15em;}",
    ".biblio-ai-text h3{font-size:1.05em;}",
    ".biblio-ai-text p{margin:2px 0 5px 0;}",
    ".biblio-ai-text ul,.biblio-ai-text ol{margin:4px 0 6px 0;}",
    ".biblio-ai-text li{margin-bottom:2px;}",
    ".biblio-ai-text li p{margin:0;}",
    ".biblio-ai-text hr{display:none;}",
    ".biblio-ai-text code{background-color:#f4f4f4;padding:2px 4px;",
    "border-radius:3px;font-family:'Courier New',monospace;}",
    ".biblio-ai-text table{border-collapse:collapse;margin:6px 0;}",
    ".biblio-ai-text th,.biblio-ai-text td{border:1px solid #ccc;padding:3px 6px;}",
    "</style>"
  )

  paste0(
    css,
    "<div class='biblio-ai-text' style='font-family: Arial, sans-serif; line-height: 1.4; margin: 0 auto; padding: 15px; font-size: ",
    font_size,
    "; white-space: normal;'>",
    body,
    "</div>"
  )
}

## LaTeX math ($...$, $$...$$, \(...\), \[...\]) to HTML with Unicode symbols,
## <sup> and <sub>. Known commands written outside math (e.g. \rightarrow) are
## converted too. A "$" followed by a space or closed by "$<digit>" is left
## alone, so amounts such as "$5 and $10" stay as they are.
latex_to_html <- function(text) {
  math <- paste0(
    "\\$\\$([\\s\\S]+?)\\$\\$",
    "|\\\\\\[([\\s\\S]+?)\\\\\\]",
    "|\\\\\\(([\\s\\S]+?)\\\\\\)",
    "|(?<![\\\\$])\\$(?=[^\\s$])((?:[^$\\n\\\\]|\\\\.)+?)(?<=\\S)\\$(?!\\d)"
  )
  text <- stringr::str_replace_all(text, math, function(m) {
    inner <- sub("^(\\$\\$|\\\\\\[|\\\\\\(|\\$)", "", m)
    inner <- sub("(\\$\\$|\\\\\\]|\\\\\\)|\\$)$", "", inner)
    latex_math_to_html(inner)
  })
  latex_symbols(text)
}

latex_symbols <- function(x) {
  symbols <- c(
    rightarrow = "\u2192", to = "\u2192", leftarrow = "\u2190",
    gets = "\u2190", leftrightarrow = "\u2194", Rightarrow = "\u21d2",
    Leftarrow = "\u21d0", Leftrightarrow = "\u21d4", implies = "\u21d2",
    iff = "\u21d4", longrightarrow = "\u27f6", mapsto = "\u21a6",
    uparrow = "\u2191", downarrow = "\u2193",
    times = "\u00d7", cdot = "\u00b7", div = "\u00f7", pm = "\u00b1",
    mp = "\u2213", ast = "\u2217", star = "\u22c6", circ = "\u2218",
    leq = "\u2264", le = "\u2264", geq = "\u2265", ge = "\u2265",
    neq = "\u2260", ne = "\u2260", approx = "\u2248", sim = "\u223c",
    simeq = "\u2243", equiv = "\u2261", propto = "\u221d", ll = "\u226a",
    gg = "\u226b", infty = "\u221e", partial = "\u2202", nabla = "\u2207",
    sum = "\u2211", prod = "\u220f", int = "\u222b", sqrt = "\u221a",
    "in" = "\u2208", notin = "\u2209", subset = "\u2282",
    subseteq = "\u2286", cup = "\u222a", cap = "\u2229",
    emptyset = "\u2205", forall = "\u2200", exists = "\u2203",
    neg = "\u00ac", land = "\u2227", lor = "\u2228", wedge = "\u2227",
    vee = "\u2228", ldots = "\u2026", cdots = "\u22ef", dots = "\u2026",
    prime = "\u2032", degree = "\u00b0",
    alpha = "\u03b1", beta = "\u03b2", gamma = "\u03b3", delta = "\u03b4",
    epsilon = "\u03b5", varepsilon = "\u03b5", zeta = "\u03b6",
    eta = "\u03b7", theta = "\u03b8", vartheta = "\u03d1", iota = "\u03b9",
    kappa = "\u03ba", lambda = "\u03bb", mu = "\u03bc", nu = "\u03bd",
    xi = "\u03be", pi = "\u03c0", rho = "\u03c1", sigma = "\u03c3",
    tau = "\u03c4", upsilon = "\u03c5", phi = "\u03c6", varphi = "\u03c6",
    chi = "\u03c7", psi = "\u03c8", omega = "\u03c9",
    Gamma = "\u0393", Delta = "\u0394", Theta = "\u0398", Lambda = "\u039b",
    Xi = "\u039e", Pi = "\u03a0", Sigma = "\u03a3", Phi = "\u03a6",
    Psi = "\u03a8", Omega = "\u03a9"
  )
  # longest names first, so that \leq is not read as \le + q
  for (nm in names(symbols)[order(-nchar(names(symbols)))]) {
    x <- gsub(paste0("\\\\", nm, "(?![A-Za-z])"), symbols[[nm]], x, perl = TRUE)
  }
  x
}

latex_math_to_html <- function(x) {
  x <- trimws(x)
  # text-like wrappers keep only their content
  x <- gsub(
    "\\\\(?:text|textrm|textit|textbf|mathrm|mathit|mathbf|mathsf|mathcal|operatorname|boldsymbol|mbox)\\s*\\{([^{}]*)\\}",
    "\\1", x, perl = TRUE
  )
  x <- gsub("\\\\(?:hat|bar|tilde|overline)\\s*\\{([^{}]*)\\}", "\\1", x, perl = TRUE)
  x <- gsub("\\\\[dt]?frac\\s*\\{([^{}]*)\\}\\s*\\{([^{}]*)\\}", "\\1/\\2", x, perl = TRUE)
  x <- gsub("\\\\sqrt\\s*\\{([^{}]*)\\}", "\u221a(\\1)", x, perl = TRUE)
  x <- gsub("\\\\(left|right|big|Big|bigg|Bigg)(?![A-Za-z])", "", x, perl = TRUE)
  x <- latex_symbols(x)
  x <- gsub("\\\\([%&#_$])", "\\1", x, perl = TRUE)
  x <- gsub("\\\\(?:,|;|:|!|quad|qquad)", " ", x, perl = TRUE)
  x <- gsub("\\\\\\\\", " ", x)
  # super- and subscripts
  x <- gsub("\\^\\s*\\{([^{}]*)\\}", "<sup>\\1</sup>", x, perl = TRUE)
  x <- gsub("_\\s*\\{([^{}]*)\\}", "<sub>\\1</sub>", x, perl = TRUE)
  x <- gsub("\\^\\s*(\\\\?[A-Za-z0-9]|[^\\s<])", "<sup>\\1</sup>", x, perl = TRUE)
  x <- gsub("_\\s*(\\\\?[A-Za-z0-9]|[^\\s<])", "<sub>\\1</sub>", x, perl = TRUE)
  # leftovers: braces and unknown commands
  x <- gsub("[{}]", "", x)
  x <- gsub("\\\\([A-Za-z]+)", "\\1", x, perl = TRUE)
  # keep Markdown from reading * or _ as emphasis
  x <- gsub("*", "&#42;", x, fixed = TRUE)
  x <- gsub("_", "&#95;", x, fixed = TRUE)
  x
}


# Thematic Map / co-occurrence network: top 3 documents for each cluster.
# Title, year and citations travel with the SR: with the SR alone the model
# cannot describe a document and fills the gap with publications outside the
# collection. A field the collection does not carry is left out, not sent as NA.
doc2clust <- function(res, n = 3) {
  df <- res$doc2clust %>%
    drop_na(Assigned_cluster) %>%
    group_by(Assigned_cluster) %>%
    slice_max(pagerank, n = n, with_ties = FALSE) %>%
    ungroup()
  field <- function(col, label, quote = FALSE) {
    if (!col %in% names(df)) {
      return(rep("", nrow(df)))
    }
    # "; " separates the rows in merge_df_to_string(): keep it out of a title
    v <- gsub(";", ",", as.character(df[[col]]), fixed = TRUE)
    v <- trimws(gsub("\\s+", " ", v))
    ok <- !is.na(v) & v != "" & v != "NA"
    if (quote) v <- paste0('"', v, '"')
    ifelse(ok, paste0(", ", label, v), "")
  }
  df$cluster <- paste0(
    df$SR,
    field("TI", "title ", quote = TRUE),
    field("PY", "year "),
    field("TC", "total citations "),
    ", pagerank ",
    round(df$pagerank, 3)
  )
  df[, c("Assigned_cluster", "cluster")]
}

# APOT top 3 Documents per author
apot2Docs <- function(res, n = 3) {
  df <- res$dfPapersAU %>%
    group_by(Author) %>%
    slice_max(TCpY, n = n) %>%
    mutate(
      SR = paste(TI, SO, year, paste0("TCpY ", round(TCpY, 1)), sep = ", ")
    ) %>%
    select(Author, SR)
}

# Country collaboration table
country2collab <- function(df, n = 20) {
  df <- df %>%
    slice_max(Articles, n = n) %>%
    mutate(
      SR = paste(
        paste0("Article ", Articles, sep = ", "),
        paste0("SCP ", SCP, sep = ", "),
        paste0("MCP ", MCP, sep = ", "),
        paste0("MCP % ", round(`MCP %`, 1), sep = ", ")
      )
    ) %>%
    select(Country, SR)
}

#Local citation table
localCit2docs <- function(df, n = 20) {
  df <- df %>%
    slice_max(Local.Citations, n = n) %>%
    mutate(
      SR = paste(
        paste0("LC ", Local.Citations, sep = ", "),
        paste0("GC ", Global.Citations, sep = ", "),
        paste0("NLC ", round(Normalized.Local.Citations, 2), sep = ", "),
        paste0("NGC ", round(Normalized.Global.Citations, 2)),
        sep = ""
      )
    ) %>%
    select(Document, SR)
}

# Historiograph doc titles
hist2docs <- function(df, n = 20) {
  df %>%
    slice_max(order_by = LCS, n = n) %>%
    select(short_label, title_orig)
}

# Top 10 peaks in RPYS
rpysPeaks <- function(res, n = 10) {
  df_peaks <- res$rpysTable %>%
    arrange(Year) %>%
    mutate(
      is_peak = (diffMedian > lag(diffMedian)) & (diffMedian > lead(diffMedian))
    ) %>%
    dplyr::filter(is_peak) %>%
    arrange(desc(diffMedian)) %>%
    slice_head(n = n)

  df2 <- res$CR %>%
    group_by(Year) %>%
    slice_max(Freq, n = 3, with_ties = FALSE) %>%
    dplyr::filter(Year %in% df_peaks$Year)

  return(peaks = df2)
}
