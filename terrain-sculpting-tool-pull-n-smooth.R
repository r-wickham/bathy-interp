# Load required libraries (Compatible with R 4.3+)
library(shiny)
library(plotly)

# 1. Initialize Default Terrain (Using R's built-in volcano dataset)
initial_terrain <- volcano

# 2. Define UI
ui <- fluidPage(
  titlePanel("3D Terrain Sculpting & Grading Environment (R 4.3)"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Tool Controls"),
      
      # Active / Deactivate Toggle for Safe Navigation
      checkboxInput(
        inputId = "tool_active",
        label = "🟢 Activate Sculpting Tool (Uncheck to Navigate Safely)",
        value = FALSE
      ),
      hr(),
      
      # Operation Selection
      radioButtons(
        inputId = "tool_mode",
        label = "Sculpting Operation:",
        choices = c(
          "Pull and Smooth (Point-Lock)" = "pull_smooth",
          "Smooth Terrain (Brush)"       = "smooth",
          "Raise Terrain (Brush)"        = "raise",
          "Lower Terrain (Brush)"        = "lower"
        ),
        selected = "pull_smooth"
      ),
      
      # Adjustable Brush / Influence Radius
      sliderInput(
        inputId = "brush_radius",
        label = "Modification / Smoothing Radius (Grid Units):",
        min = 1,
        max = 20,
        value = 6,
        step = 1
      ),
      
      # Conditional UI: Standard Brush Strength (for Raise, Lower, Smooth)
      conditionalPanel(
        condition = "input.tool_mode != 'pull_smooth'",
        sliderInput(
          inputId = "brush_strength",
          label = "Brush Strength / Intensity:",
          min = 0.5,
          max = 10.0,
          value = 3.0,
          step = 0.5
        )
      ),
      
      # Conditional UI: Pull and Smooth Controls
      conditionalPanel(
        condition = "input.tool_mode == 'pull_smooth'",
        wellPanel(
          style = "background-color: #f8f9fa; border-left: 4px solid #0275d8;",
          h5(strong("🎯 Pull & Smooth Parameters")),
          uiOutput("anchor_status"),
          sliderInput(
            inputId = "pull_height",
            label = "Pull Height Offset (+/- Z):",
            min = -50,
            max = 50,
            value = 0,
            step = 1
          ),
          sliderInput(
            inputId = "smooth_passes",
            label = "Surrounding Smoothing Intensity (Passes):",
            min = 1,
            max = 10,
            value = 3,
            step = 1
          ),
          actionButton(
            inputId = "commit_pull",
            label = "Commit & Deselect Point",
            class = "btn-primary",
            width = "100%"
          )
        )
      ),
      hr(),
      
      # File Upload & Reset
      fileInput(
        inputId = "terrain_file",
        label = "Load Custom Terrain (.csv Matrix):",
        accept = c(".csv")
      ),
      actionButton("reset_btn", "Reset Terrain", class = "btn-warning", width = "100%"),
      br(), br(),
      downloadButton("download_terrain", "Export Modified CSV", style = "width:100%;")
    ),
    
    mainPanel(
      width = 9,
      uiOutput("mode_banner"),
      plotlyOutput("terrain_plot", height = "750px")
    )
  )
)

# 3. Define Server Logic
server <- function(input, output, session) {
  
  # Reactive state variables
  terrain_data    <- reactiveVal(initial_terrain)
  base_data       <- reactiveVal(initial_terrain)
  anchor_snapshot <- reactiveVal(NULL) # Stores terrain state when a point is clicked in Pull & Smooth
  selected_point  <- reactiveVal(NULL) # Stores list(row, col) of clicked point
  
  # Helper function: Apply Pull and Smooth math around the locked anchor point
  apply_pull_and_smooth <- function(base_mat, pt, r, delta_h, passes) {
    z_mod <- base_mat
    n_rows <- nrow(z_mod)
    n_cols <- ncol(z_mod)
    
    r_min <- max(1, pt$row - r)
    r_max <- min(n_rows, pt$row + r)
    c_min <- max(1, pt$col - r)
    c_max <- min(n_cols, pt$col + r)
    
    # Step 1: Pull elevation up or down with radial Gaussian falloff
    for (i in r_min:r_max) {
      for (j in c_min:c_max) {
        dist <- sqrt((i - pt$row)^2 + (j - pt$col)^2)
        if (dist <= r) {
          # Sigma scaled to radius so center moves by full delta_h and tapers smoothly
          weight <- exp(-(dist^2) / (2 * (r / 2.2)^2))
          z_mod[i, j] <- z_mod[i, j] + (delta_h * weight)
        }
      }
    }
    
    # Step 2: Smooth surrounding terrain within radius over N passes
    if (passes > 0) {
      for (p in seq_len(passes)) {
        z_temp <- z_mod
        for (i in r_min:r_max) {
          for (j in c_min:c_max) {
            dist <- sqrt((i - pt$row)^2 + (j - pt$col)^2)
            if (dist <= r) {
              # Smooth more strongly across the surrounding transition zone
              nb_r <- max(1, i - 1):min(n_rows, i + 1)
              nb_c <- max(1, j - 1):min(n_cols, j + 1)
              local_mean <- mean(z_temp[nb_r, nb_c], na.rm = TRUE)
              
              # Blend factor tapers toward the outer boundary so the edge seams are invisible
              edge_taper <- 1 - (dist / (r + 1))
              blend <- 0.5 * edge_taper
              z_mod[i, j] <- (1 - blend) * z_temp[i, j] + (blend * local_mean)
            }
          }
        }
      }
    }
    return(z_mod)
  }
  
  # Load custom CSV terrain if provided
  observeEvent(input$terrain_file, {
    req(input$terrain_file)
    loaded_mat <- as.matrix(read.csv(input$terrain_file$datapath, header = FALSE))
    if (is.numeric(loaded_mat)) {
      terrain_data(loaded_mat)
      base_data(loaded_mat)
      selected_point(NULL)
      anchor_snapshot(NULL)
    }
  })
  
  # Clear active point lock if user deactivates tool or switches mode
  observeEvent(list(input$tool_active, input$tool_mode), {
    selected_point(NULL)
    anchor_snapshot(NULL)
    updateSliderInput(session, "pull_height", value = 0)
  })
  
  # Commit & Deselect button for Pull and Smooth
  observeEvent(input$commit_pull, {
    selected_point(NULL)
    anchor_snapshot(NULL)
    updateSliderInput(session, "pull_height", value = 0)
  })
  
  # Reset terrain to initial state
  observeEvent(input$reset_btn, {
    terrain_data(base_data())
    selected_point(NULL)
    anchor_snapshot(NULL)
    updateSliderInput(session, "pull_height", value = 0)
  })
  
  # Status indicator for Pull & Smooth point selection
  output$anchor_status <- renderUI({
    pt <- selected_point()
    if (is.null(pt)) {
      p(style = "color: #6c757d; font-size: 0.9em;",
        "ℹ️ Click any point on the 3D surface to lock an anchor point.")
    } else {
      z_val <- round(terrain_data()[pt$row, pt$col], 1)
      p(style = "color: #d9534f; font-weight: bold; font-size: 0.9em;",
        paste0("📍 Locked at Row: ", pt$row, ", Col: ", pt$col, " (Elev: ", z_val, ")"))
    }
  })
  
  # Dynamic status banner
  output$mode_banner <- renderUI({
    if (input$tool_active) {
      div(
        style = "background-color: #d9534f; color: white; padding: 10px; border-radius: 5px; margin-bottom: 10px; font-weight: bold;",
        "⚠️ SCULPT MODE ACTIVE: Click on the 3D surface to select or modify terrain."
      )
    } else {
      div(
        style = "background-color: #5cb85c; color: white; padding: 10px; border-radius: 5px; margin-bottom: 10px; font-weight: bold;",
        "🔒 NAVIGATION MODE (SAFE): Sculpting is deactivated. Click and drag freely to orbit, pan, and zoom."
      )
    }
  })
  
  # Render 3D Terrain Surface + Selected Anchor Marker
  output$terrain_plot <- renderPlotly({
    z_mat <- terrain_data()
    pt <- selected_point()
    
    p <- plot_ly(
      z = ~z_mat,
      type = "surface",
      source = "terrain_surface",
      colorscale = "Earth",
      contours = list(
        z = list(show = TRUE, usecolormap = TRUE, highlightcolor = "#ff0000", project = list(z = TRUE))
      )
    )
    
    # If an anchor point is locked in Pull & Smooth mode, render a 3D pin marker
    if (!is.null(pt)) {
      p <- p %>% add_trace(
        x = pt$col - 1,
        y = pt$row - 1,
        z = z_mat[pt$row, pt$col] + 1.5,
        type = "scatter3d",
        mode = "markers",
        marker = list(size = 7, color = "#ff0000", symbol = "diamond"),
        name = "Locked Point",
        showlegend = FALSE
      )
    }
    
    p %>%
      layout(
        scene = list(
          xaxis = list(title = "X (Columns)"),
          yaxis = list(title = "Y (Rows)"),
          zaxis = list(title = "Elevation (Z)"),
          aspectmode = "manual",
          aspectratio = list(x = 1, y = nrow(z_mat) / ncol(z_mat), z = 0.4),
          uirevision = "keep_camera_state"
        )
      ) %>%
      event_register("plotly_click")
  })
  
  # Handle 3D Surface Clicks
  observeEvent(event_data("plotly_click", source = "terrain_surface"), {
    req(input$tool_active)
    
    click_info <- event_data("plotly_click", source = "terrain_surface")
    req(click_info)
    
    col_center <- round(click_info$x) + 1
    row_center <- round(click_info$y) + 1
    
    z_mat <- terrain_data()
    n_rows <- nrow(z_mat)
    n_cols <- ncol(z_mat)
    
    if (row_center < 1 || row_center > n_rows || col_center < 1 || col_center > n_cols) {
      return()
    }
    
    # Branch 1: Pull and Smooth Mode -> Lock the clicked point & snapshot current terrain
    if (input$tool_mode == "pull_smooth") {
      anchor_snapshot(z_mat)
      selected_point(list(row = row_center, col = col_center))
      updateSliderInput(session, "pull_height", value = 0)
      return()
    }
    
    # Branch 2: Direct Brush Modes (Raise, Lower, Smooth)
    r <- input$brush_radius
    strength <- input$brush_strength
    
    r_min <- max(1, row_center - r)
    r_max <- min(n_rows, row_center + r)
    c_min <- max(1, col_center - r)
    c_max <- min(n_cols, col_center + r)
    
    z_new <- z_mat
    
    for (i in r_min:r_max) {
      for (j in c_min:c_max) {
        dist <- sqrt((i - row_center)^2 + (j - col_center)^2)
        if (dist <= r) {
          weight <- exp(-(dist^2) / (2 * (r / 2)^2))
          if (input$tool_mode == "raise") {
            z_new[i, j] <- z_mat[i, j] + (strength * weight)
          } else if (input$tool_mode == "lower") {
            z_new[i, j] <- z_mat[i, j] - (strength * weight)
          } else if (input$tool_mode == "smooth") {
            nb_r <- max(1, i - 1):min(n_rows, i + 1)
            nb_c <- max(1, j - 1):min(n_cols, j + 1)
            local_mean <- mean(z_mat[nb_r, nb_c], na.rm = TRUE)
            blend_factor <- min(1.0, (strength / 10.0) * weight)
            z_new[i, j] <- (1 - blend_factor) * z_mat[i, j] + (blend_factor * local_mean)
          }
        }
      }
    }
    terrain_data(z_new)
  })
  
  # Live-update terrain when Pull Height, Radius, or Smoothing Passes change while a point is locked
  observeEvent(list(input$pull_height, input$brush_radius, input$smooth_passes), {
    req(input$tool_mode == "pull_smooth")
    pt <- selected_point()
    snap <- anchor_snapshot()
    req(pt, snap)
    
    updated_mat <- apply_pull_and_smooth(
      base_mat = snap,
      pt       = pt,
      r        = input$brush_radius,
      delta_h  = input$pull_height,
      passes   = input$smooth_passes
    )
    terrain_data(updated_mat)
  }, ignoreInit = TRUE)
  
  # Export Modified Terrain
  output$download_terrain <- downloadHandler(
    filename = function() {
      paste0("sculpted_terrain_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.table(terrain_data(), file, sep = ",", row.names = FALSE, col.names = FALSE)
    }
  )
}

# 4. Run Application
shinyApp(ui = ui, server = server)
