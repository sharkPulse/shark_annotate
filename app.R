# annotator app

library(shiny)
library(dplyr)
library(ggplot2)
library(jpeg)
library(png)
library(readr)

user_list <- c(
  "Jeremy",
  "Francesco",
  "Filippo"
)

# ---- Load detections ----
det_path <- "detections/sharkpulse_detections.csv"
detections <- read.csv(det_path, stringsAsFactors = FALSE)

# ---- Output file ----
audit_path <- "detections/audited_annotations.csv"

audit_schema <- list(
  annotation_id = "character",
  Imagename = "character",
  TLx = "numeric",
  TLy = "numeric",
  BRx = "numeric",
  BRy = "numeric",
  Conf = "numeric",
  Spname = "character",
  source = "character",
  status = "character",
  audit_datetime = "character",
  user_id = "character",
  environment = "character",
  Detectid = "character"
)

empty_audit <- data.frame(
  annotation_id = character(),
  Imagename = character(),
  TLx = numeric(),
  TLy = numeric(),
  BRx = numeric(),
  BRy = numeric(),
  Conf = numeric(),
  Spname = character(),
  source = character(),
  status = character(),
  audit_datetime = character(),
  user_id = character(),
  environment = character(),
  stringsAsFactors = FALSE
)

if (!file.exists(audit_path)) {
  write.csv(empty_audit, audit_path, row.names = FALSE)
}

all_images <- unique(detections$Imagename)

safe_read_audit <- function(path) {
  if (!file.exists(path)) {
    return(data.frame(Imagename = character()))
  }
  read_csv(path, show_col_types = FALSE)
}

read_image <- function(path) {
  ext <- tolower(tools::file_ext(path))
  
  if (ext %in% c("jpg", "jpeg")) {
    return(jpeg::readJPEG(path))
  } else if (ext == "png") {
    return(png::readPNG(path))
  } else {
    stop(paste("Unsupported image format:", ext))
  }
}

coerce_schema <- function(df, schema) {

  # add missing columns
  missing <- setdiff(names(schema), names(df))
  for (m in missing) df[[m]] <- NA

  # enforce types
  for (col in names(schema)) {
    if (schema[[col]] == "character") {
      df[[col]] <- as.character(df[[col]])
    } else if (schema[[col]] == "numeric") {
      df[[col]] <- as.numeric(df[[col]])
    }
  }

  # enforce column order
  df <- df[, names(schema), drop = FALSE]

  return(df)
}
# ---- UI ----
ui <- fluidPage(
  titlePanel("Shark Annotator"),
  h5("This app is used to manually validate SharkTrack detections on the sharkPulse dataset."),
  tags$script(HTML("
    $(document).on('keydown', function(e) {
      if (e.key === 'y') { $('#yes').click(); }
      if (e.key === 'n') { $('#no').click(); }
    });

    Shiny.addCustomMessageHandler('click-next', function(message) {
      $('#next_image').click();
    });
  ")),
  sidebarLayout(
sidebarPanel(

  h4("Annotation Review"),
uiOutput("global_progress"),

selectInput(
  "user_id",
  "Annotator:",
  choices = user_list,
  selected = NULL
),

  uiOutput("progress"),

  fluidRow(
    column(6, actionButton("yes", "✅ Correct", width = "100%")),
    column(6, actionButton("no", "❌ Misclassified", width = "100%"))
  ),

  hr(),

  h4("Navigation"),
    fluidRow(
    column(6, actionButton("prev", "Previous", width = "100%")),
    column(6, actionButton("next_image", "Next", width = "100%"))
  ),

  hr(),

  h4("Edit"),
    fluidRow(
    column(6, actionButton("add_box", "Add Box", width = "100%")),
    column(6, actionButton("save", " 💾 Save Annotations", width = "100%"))
  ),

  hr(),

radioButtons(
  "environment",
  "Where is this shark?",
  choices = c("Above water", "Below water"),
  selected = character(0)  # 👈 nothing selected by default
),
downloadButton("export_zip", "📦 Export Annotations"),
hr(),

  textOutput("img_name")
),

    mainPanel(
      plotOutput("image_plot",
        brush = brushOpts(
        id = "plot_brush",
        clip = TRUE
      )
)
    )
  )
)

# ---- SERVER ----
server <- function(input, output, session) {

output$export_zip <- downloadHandler(
  filename = function() {
    paste0("shark_annotations_", Sys.Date(), ".zip")
  },
  content = function(file) {

    audited <- safe_read_audit(audit_path)

    if (nrow(audited) == 0) {
      stop("No annotations to export")
    }

    # temp dir
    tmp_dir <- tempdir()

    # write CSV
    csv_path <- file.path(tmp_dir, "annotations.csv")
    write.csv(audited, csv_path, row.names = FALSE)

    # copy images
    img_dir <- "/srv/shiny-server/shark_annotate/www/images/"
    imgs <- unique(audited$Imagename)

    img_paths <- file.path(img_dir, imgs)
    img_paths <- img_paths[file.exists(img_paths)]

    file.copy(img_paths, tmp_dir, overwrite = TRUE)

    # zip everything
    oldwd <- setwd(tmp_dir)
    on.exit(setwd(oldwd))

    zip::zip(
      zipfile = file,
      files = c("annotations.csv", basename(img_paths))
    )
  }
)

output$global_progress <- renderUI({

  audited <- safe_read_audit(audit_path)

  total <- length(all_images)
  done <- length(unique(audited$Imagename))

  remaining <- total - done

  tagList(
    div(
      style = "
        border: 2px solid #4CAF50;
        padding: 10px;
        border-radius: 6px;
        margin-bottom: 10px;
        text-align: center;
        font-weight: bold;
      ",
      paste0("Progress: ", done, " / ", total)
    ),

    div(
      style = "text-align: center;",
      paste0("Remaining: ", remaining)
    )
  )
})

get_remaining_images <- reactive({

  audited <- safe_read_audit(audit_path)

  if (nrow(audited) == 0) return(all_images)

  remaining <- setdiff(all_images, unique(audited$Imagename))

  return(remaining)
})

  rv <- reactiveValues(
  index = 1,
  boxes = NULL,
  current_box = 1,
  decisions = NULL
  )

  # ---- Load image boxes ----
  observeEvent(rv$index, {

    imgs <- get_remaining_images()

    if (length(imgs) == 0) {
      showNotification("All images audited 🎉", type = "message")
      return(NULL)
    }

    img <- imgs[rv$index]

  audited <- safe_read_audit(audit_path)

  if (img %in% audited$Imagename) {
    # ✅ LOAD AUDITED VERSION
    rv$boxes <- audited %>%
      filter(Imagename == img)

  } else {
    # fallback to detections
    rv$boxes <- detections %>%
      filter(Imagename == img) %>%
      mutate(source = "model")
  }

    rv$current_box <- 1
    rv$decisions <- rep(NA, nrow(rv$boxes))

    # 🔥 CLEAR BRUSH ON IMAGE CHANGE
    session$resetBrush("plot_brush")
  })

observeEvent(input$yes, {

  model_indices <- which(rv$boxes$source == "model")

  if (rv$current_box <= length(model_indices)) {
    rv$current_box <- rv$current_box + 1
  }
})

observeEvent(input$no, {

  model_indices <- which(rv$boxes$source == "model")

  if (rv$current_box <= length(model_indices)) {

    idx <- model_indices[rv$current_box]

    rv$boxes <- rv$boxes[-idx, , drop = FALSE]
  }
})

output$progress <- renderUI({

  model_count <- sum(rv$boxes$source == "model")

  if (model_count == 0) {
    return(div("No model boxes left 🎉"))
  }

  current <- min(rv$current_box, model_count)

  tagList(

    div(
      style = "
        border: 3px solid gold;
        background-color: rgba(255, 255, 0, 0.15);
        padding: 10px;
        border-radius: 6px;
        margin-bottom: 10px;
        font-weight: bold;
        text-align: center;
      ",
      paste0("Reviewing Box ", current)
    ),

    div(
      style = "text-align: center;",
      paste0("Predicted Box ", current, " / ", model_count)
    )
  )
})

  # ---- Navigation ----
  observeEvent(input$next_image, {
  imgs <- get_remaining_images()
  rv$index <- min(rv$index + 1, length(imgs))
})

observeEvent(input$prev, {
  imgs <- get_remaining_images()
  rv$index <- max(rv$index - 1, 1)
})

  # ---- Add box via brush ----
observeEvent(input$add_box, {

  imgs <- get_remaining_images()   # 🔥 ADD THIS

  if (length(imgs) == 0) return()

  b <- input$plot_brush

  if (!is.null(b)) {

    new_box <- data.frame(
      Imagename = imgs[rv$index],
      TLx = b$xmin,
      TLy = b$ymin,
      BRx = b$xmax,
      BRy = b$ymax,
      Conf = 1.0,
      Detectid = paste0("user_", seq_len(n())),
      source = "user"
    )

    rv$boxes <- bind_rows(rv$boxes, new_box)

    session$resetBrush("plot_brush")
  }
})

observe({
  if (!is.null(input$user_id) && input$user_id != "") {
    updateQueryString(
      paste0("?user=", input$user_id),
      mode = "replace"
    )
  }
})

  # ---- Plot image + boxes ----
  output$image_plot <- renderPlot({

    imgs <- get_remaining_images()

    if (length(imgs) == 0) return(NULL)

    img_name <- imgs[rv$index]

    full_path <- file.path(
      "/srv/shiny-server/shark_annotate/www/images/",
      img_name
    )

    if (!file.exists(full_path)) {
      print(paste("Missing:", full_path))
      return(NULL)
    }

    # ---- Correct reader for JPG ----
    img <- read_image(full_path)


    h <- nrow(img)
    w <- ncol(img)

    df <- rv$boxes

    model_indices <- which(rv$boxes$source == "model")

    current_box_df <- NULL

    if (length(model_indices) > 0 &&
        rv$current_box <= length(model_indices)) {

      idx <- model_indices[rv$current_box]
      current_box_df <- rv$boxes[idx, ]
    }

    if (rv$current_box > nrow(rv$boxes)) {
      showNotification("All boxes reviewed!", type = "message")
    }
    if (rv$current_box > nrow(rv$boxes)) {
      showNotification("All boxes reviewed! You can now add new ones.", type = "message")
    }

    highlight_layer <- NULL

    if (!is.null(current_box_df) && nrow(current_box_df) > 0) {
      highlight_layer <- geom_rect(
        data = current_box_df,
        aes(xmin = TLx, xmax = BRx, ymin = TLy, ymax = BRy),
        color = "yellow",
        linewidth = 1.5,
        alpha = 0.05
      )
    }

    ggplot() +
      annotation_raster(
        img,
        xmin = 0, xmax = w,
        ymin = h, ymax = 0   # <-- flip Y HERE instead
      ) +
      geom_rect(
        data = df,
        aes(xmin = TLx, xmax = BRx, ymin = TLy, ymax = BRy),
        color = "red",
        alpha = 0.4,
        linewidth = 1
      ) +
    highlight_layer +
      coord_fixed(
        xlim = c(0, w),
        ylim = c(h, 0),   # <-- CRITICAL
        expand = FALSE
      ) +
      theme_void()

  })

  # ---- Save ----
observeEvent(input$save, {

  imgs <- get_remaining_images()

  tryCatch({
    existing <- safe_read_audit(audit_path)
    existing <- coerce_schema(existing, audit_schema)

    existing <- existing %>%
      filter(Imagename != imgs[rv$index])

    new_data <- rv$boxes %>%
      mutate(
        annotation_id = paste0("ann_", seq_len(n())),
        status = "accepted",
        audit_datetime = Sys.time(),
        user_id = input$user_id,
        environment = ifelse(length(input$environment) == 0, NA, input$environment),
        Spname = "shark"
      )

    new_data <- coerce_schema(new_data, audit_schema)

    out <- bind_rows(existing, new_data)

    write.csv(out, audit_path, row.names = FALSE)

    showNotification("Saved successfully!", type = "message")

  }, error = function(e) {

    showNotification(
      paste("Save failed:", e$message),
      type = "error",
      duration = NULL
    )

  })

  later::later(function() {
    session$sendCustomMessage("click-next", list())
  }, 0.1)

})

  # ---- Display ----
output$img_name <- renderText({
  imgs <- get_remaining_images()
  
  if (length(imgs) == 0) return("No images remaining")
  
  paste("Image:", imgs[rv$index])
})

observe({
  rv$index
})

}

shinyApp(ui, server)