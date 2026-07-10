# ui ----

ui <- fluidPage(
  titlePanel("Terminator Eclipse Explorer"),
  sidebarLayout(
    sidebarPanel(
      div(style = "max-height: calc(100vh - 120px); overflow-y: auto; padding-right: 10px;",
          id = "sidebardiv",
        sliderInput(
          "star_mass_sol","Star mass, solar masses",
          min = 0.12, max = 0.60, value = 0.40, step = 0.01
        ),
        sliderInput(
          "planet_a_au", "Planet distance from star, AU",
          min = 0.02, max = 0.70, value = 0.20, step = 0.01
        ),
        sliderInput(
          "planet_mass_earth", "Planet mass, Earth masses",
          min = 0.50, max = 2.50, value = 1.00, step = 0.05
        ),
        sliderInput(
          "moon_a_km", "Moon orbital distance, km",
          min = 50000, max = 600000, value = 115000, step = 5000
        ),
        sliderInput(
          "moon_mass_moon", "Moon mass, Luna masses",
          min = 0.05, max = 3.00, value = 1.00, step = 0.05
        ),
        sliderInput(
          "moon_e", "Moon eccentricity",
          min = 0.00, max = 0.40, value = 0.05, step = 0.01
        ),
        sliderInput(
          "moon_i_deg", "Moon inclination, degrees",
          min = 0, max = 20, value = 5, step = 0.5
        ),
        sliderInput(
          "moon_phase_deg", "Starting phase, degrees",
          min = 0, max = 360, value = 0, step = 5
        ),
        sliderInput(
          "moon_peri_deg", "Periapsis angle, degrees",
          min = 0, max = 360, value = 0, step = 5
        ),
        hr(),
        sliderInput(
          "observer_lat_deg", "Observer latitude on terminator",
          min = -80, max = 80, value = 0, step = 1
        ),
        radioButtons(
          "observer_terminator_deg", "Observer terminator",
          choices = c("+90 terminator" = 90, "-90 terminator" = -90),
          selected = 90
        ),
        actionButton("update", "Update"),
        actionButton("debug", "Debug"),
        br(),
        br(),
        downloadButton("download_settings", "Export settings"),
        fileInput(
          "settings_file",
          "Import settings JSON",
          accept = ".json",
          buttonLabel = "Browse...",
          placeholder = "No file selected"
        ),
        hr(),
        sliderInput(
          "frame_day",
          "Displayed day",
          min = 0, max = 30, value = 0, step = 1/24,
          animate = animationOptions(interval = 100, loop = TRUE)
        ),
        verbatimTextOutput("warnings")
      )
    ),
    mainPanel(
      plotOutput("sky_plot", height = "460px"),
      plotOutput("map_plot", height = "380px"),
      tableOutput("diagnostics")
    )
  )
)
