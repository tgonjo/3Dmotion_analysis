library(readr)
library(dplyr)
library(purrr)
library(shiny)
library(stringr)



# ------------------------------
#  Read the text data & tidy up
# ------------------------------

raw_data <- read_tsv('C_Trial_F_An.txt')
raw_data2 <- raw_data[-c(2, 3), , drop = FALSE]

# sampling frequency of the data
sf <- 100


row1 <- as.character(raw_data2[1, , drop = TRUE])
row2 <- as.character(raw_data2[2, , drop = TRUE])


merged_header <- ifelse(
  nzchar(trimws(row2)),
  paste0(row1, " ", row2),
  row1
)

names(raw_data2) <- merged_header

df_inc_NA <- raw_data2[-c(1, 2), , drop = FALSE]


is_number <- function(x) {
  if (is.numeric(x)) return(is.finite(x))
  sx <- suppressWarnings(as.numeric(as.character(x)))
  !is.na(sx) & is.finite(sx)
}

rows_all_numbers <- df_inc_NA %>%
  mutate(.row_ok = pmap_lgl(., ~ {
    vals <- list(...)
    all(map_lgl(vals, is_number))
  }))

idx_all <- which(rows_all_numbers$.row_ok)

if (length(idx_all) == 0) stop("No rows found where all columns contain numbers.")

start_idx <- idx_all[1]
end_idx   <- idx_all[length(idx_all)]

df <- df_inc_NA %>% slice(start_idx:end_idx)


time_vec <- seq(0, by = 1/sf, length.out = nrow(df))

if ("NA ITEM" %in% names(df)) {
  df <- df %>%
    mutate(`Time (s)` = time_vec) %>%
    select(`Time (s)`, everything(), -`NA ITEM`)
} else {
  # Fallback if name is different or missing—replace first column
  df <- df %>%
    mutate(`Time (s)` = time_vec) %>%
    select(`Time (s)`, everything()) %>%
    select(-1)  # optionally drop the original first col if needed
}



# ---------------------------
# 2) Parse header into side/joint/kind/axis
# ---------------------------

parse_cols <- function(colnames) {
  tibble(name = colnames) %>%
    mutate(
      # Detect time column(s)
      is_time = str_detect(name, regex("^(time\\s*\\(s\\)|time|t)$", ignore_case = TRUE)),
      
      # Axis only for non-time columns
      axis = if_else(is_time, NA_character_, str_extract(name, "\\b[XYZ]$")),
      base = if_else(is_time, name, str_replace(name, "\\s+[XYZ]$", "")),
      
      is_angle = !is_time & str_detect(base, "_angle$"),
      
      # Kind: time vs angle vs coord
      kind = case_when(
        is_time            ~ "time",
        is_angle           ~ "angle",
        TRUE               ~ "coord"
      ),
      
      # Side only for coord/angle
      side = case_when(
        is_time                         ~ "none",
        str_starts(base, "left_")       ~ "left",
        str_starts(base, "right_")      ~ "right",
        TRUE                            ~ "none"  # midline / no side
      ),
      
      # Joint (strip side prefix and _angle suffix), not used for time
      joint = case_when(
        is_time ~ NA_character_,
        TRUE ~ base %>%
          str_replace("^left_", "") %>%
          str_replace("^right_", "") %>%
          str_replace("_angle$", "")
      )
    )
}



parsed <- parse_cols(names(df))

coord_joints_all <- parsed %>%
  filter(kind == "coord") %>%
  pull(joint) %>%
  unique() %>%
  sort()

angle_joints_all <- parsed %>%
  filter(kind == "angle") %>%
  pull(joint) %>%
  unique() %>%
  sort()
  

axes_coord_choices <- c("X (sideway)" = "X", "Y (forward)" = "Y", "Z (upward)" = "Z")
axes_angle_choices <- c("X (flexion/extension)" = "X",
                        "Y (abduction/adduction)" = "Y",
                        "Z (internal/external)"   = "Z")

# ---------------------------
# 3) UI
# ---------------------------
ui <- fluidPage(
  titlePanel("Select columns and create a new data frame"),
  sidebarLayout(
    sidebarPanel(
      h4("1) Joint coordinate data (excludes '*_angle')"),
      checkboxGroupInput(
        "coord_side", "Side",
        choices = c("left","right","both","include non-sided data (i.e. centre_of_mass, head, neck)"),
        selected = c("both","include non-sided data (i.e. centre_of_mass, head, neck)")
      ),
      checkboxGroupInput("coord_axes", "Axes", choices = axes_coord_choices,
                         selected = c("X","Y","Z")),
      checkboxGroupInput("coord_joints", "Joints",
                         choices = coord_joints_all,
                         selected = coord_joints_all),

      
      tags$hr(),
      h4("2) Angle data"),
      checkboxGroupInput(
        "angle_side", "Side",
        choices = c("left","right","both","include non-sided angles (pelvis and trunk)"),
        selected = c("both","include non-sided angles (pelvis and trunk)")
      ),
      checkboxGroupInput("angle_axes", "Angle axes", choices = axes_angle_choices,
                         selected = c("X","Y","Z")),
      checkboxGroupInput("angle_joints", "Angle joints",
                         choices = angle_joints_all,
                         selected = angle_joints_all),
      
      tags$hr(),
      textInput("obj_name", "Object name for new data frame", "filtered_df"),
      actionButton("create_df", "Create data frame", class = "btn-primary")
    ),
    mainPanel(
      h4("Preview"),
      verbatimTextOutput("summary"),
      tableOutput("preview"),
      tags$hr(),
      verbatimTextOutput("creation_msg")
    )
  )
)

# ---------------------------
# 4) Server
# ---------------------------


  server <- function(input, output, session) {
    
    # Coordinate column selection
    coord_cols <- reactive({
      req(input$coord_axes, input$coord_joints, input$coord_side)
      
      sides <- if ("both" %in% input$coord_side) c("left","right") else
        intersect(input$coord_side, c("left","right"))
      include_midline <- "include non-sided data (i.e. centre_of_mass, head, neck)" %in% input$coord_side
      
      parsed %>%
        filter(kind == "coord",
               axis %in% input$coord_axes,
               joint %in% input$coord_joints,
               ((side %in% sides) | (include_midline & side == "none"))) %>%
        pull(name)
    })
    
    # Angle column selection
    angle_cols <- reactive({
      req(input$angle_axes, input$angle_joints, input$angle_side)
      
      sides <- if ("both" %in% input$angle_side) c("left","right") else
        intersect(input$angle_side, c("left","right"))
      include_midline <- "include non-sided angles (pelvis and trunk)" %in% input$angle_side
      
      parsed %>%
        filter(kind == "angle",
               axis %in% input$angle_axes,
               joint %in% input$angle_joints,
               ((side %in% sides) | (include_midline & side == "none"))) %>%
        pull(name)
    })
    
    # Final selected columns (+ always include 'Time (s)' if present)
    selected_cols <- reactive({
      cols <- c("Time (s)", coord_cols(), angle_cols())
      intersect(cols, names(df))
    })
    
    # Reactive filtered data frame
    filtered_df <- reactive({
      req(selected_cols())
      df[, selected_cols(), drop = FALSE]
    })
    
    output$summary <- renderPrint({
      cat("Coordinate columns:", length(coord_cols()), "\n")
      cat("Angle columns:     ", length(angle_cols()), "\n")
      cat("TOTAL selected:    ", length(selected_cols()), "\n\n")
      print(selected_cols())
    })
    
    output$preview <- renderTable({
      head(filtered_df(), 20)
    })
    
    # Create the object and close the app on success
    observeEvent(input$create_df, {
      nm <- input$obj_name
      if (!nzchar(nm)) nm <- "filtered_df"
      tryCatch({
        assign(nm, filtered_df(), envir = .GlobalEnv)
        
        # Optional: brief success notification
        shiny::showNotification(
          paste0("Created object '", nm, "' (", nrow(filtered_df()),
                 " rows × ", ncol(filtered_df()), " columns). Closing app..."),
          type = "message", duration = 2
        )
        
        # Close the app
        shiny::stopApp()
      }, error = function(e) {
        shiny::showNotification(
          paste("Failed to create object:", conditionMessage(e)),
          type = "error", duration = 5
        )
      })
    })
  }  
  
  # Run the app
  shinyApp(ui, server)



