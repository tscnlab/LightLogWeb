# Launch from repository root with Rscript --vanilla dev/workbench-vision/app.R
library(shiny)
library(bslib)
library(ggplot2)

fixture <- "dev/fixtures/melidos-iztech-light-glasses-1minute.rds"
path <- "dev/workbench-vision/app.R"
build <- paste0("m10-s1-", substr(digest::digest(file = path, algo = "sha256"), 1, 12))
sha <- digest::digest(file = fixture, algo = "sha256")
stopifnot(sha == "939bea8c78578db3b9840e20a505b0366e3c3ee347c1d838f2c6781844a65ab8")
zone <- "Europe/Istanbul"
raw <- as.data.frame(readRDS(fixture))
stopifnot(identical(dim(raw), c(151200L, 37L)), length(unique(raw$Id)) == 17,
          attr(raw$Datetime, "tzone") == zone)
ids <- head(sort(unique(raw$Id)), 4)
data <- raw[raw$Id %in% ids, c("Id", "Datetime", "MEDI", "AMB.LIGHT", "is.implicit")]
rm(raw)
data$date <- as.Date(data$Datetime, tz = zone)
data$minute <- as.integer(format(data$Datetime, "%H")) * 60L + as.integer(format(data$Datetime, "%M"))
series <- split(data, data$Id)
dates <- lapply(series, function(x) sort(unique(x$date)))
day_count <- min(lengths(dates))
stopifnot(nrow(data) <= 50000, !anyDuplicated(data[c("Id","Datetime")]),
          all(vapply(series, function(x) all(tapply(is.finite(x$MEDI) & !x$is.implicit,
            x$date, any)), logical(1))))

states <- c("1 lx or more", "Below 1 lx, above zero", "Measured zero", "Missing", "Outside file")
colours <- setNames(c("#007379","#73beba","#263c51","#bd6124","#e3e7e6"), states)
coverage <- function(id, variable) {
  x <- series[[id]]
  # Pad by two real dates solely to expose the limits of the retained file.
  first <- min(x$date) - 1
  last <- max(x$date) + 1
  grid <- expand.grid(minute = 0:1439, date = seq(first, last, by = "day"))
  times <- as.POSIXct(paste(grid$date, "00:00:00"), tz = zone) + grid$minute * 60
  index <- match(times, x$Datetime)
  v <- x[[variable]][index]
  state <- if (variable == "MEDI") ifelse(v == 0, states[3], ifelse(v < 1, states[2], states[1])) else rep("Channel present", length(v))
  state[!is.finite(v) | is.na(index) | x$is.implicit[index] %in% TRUE] <- "Missing"
  state[times < min(x$Datetime) | times > max(x$Datetime)] <- "Outside file"
  grid$state <- state
  grid
}

hours <- scale_x_continuous("Local clock time · Europe/Istanbul", breaks = (0:4)*6,
                            labels = c("00","06","12","18","24"), limits = c(0,24), expand = c(0,0))
plot_theme <- theme_minimal(base_size = 12) + theme(panel.grid.minor = element_blank(),
  strip.text = element_text(face = "bold", colour = "#102a33"),
  plot.margin = margin(6,12,4,4))
addResourcePath("workbench-assets", normalizePath("inst/app/www"))
styles <- "
body {background:#f6f8f4;color:#102a33;font-family:'Source Sans 3',system-ui,sans-serif}
.navbar {background:white!important;border-bottom:1px solid #bac9c7}
main,.neighbor {max-width:1280px;margin:auto;padding:clamp(12px,2.7vw,34px)}
h1 {font-size:clamp(1.65rem,3vw,2.5rem);font-weight:650} h2 {font-size:1.35rem;font-weight:650}
.workspace {display:grid;grid-template-columns: minmax(195px,245px) minmax(0,1fr);gap:18px;align-items:start}
.controls,.result,.neighbor {background:white;padding:18px;border:1px solid #cad6d2;border-radius:12px}
.result {min-width:0} .controls .form-group {margin-bottom:14px}
.context {color:#465f65} .build {font-size:.875rem;color:#52666d;margin-top:1.5rem}
details {margin-top:12px} summary {font-weight:600;color:#075e69;cursor:pointer}
.legend {display:flex;flex-wrap:wrap;gap:4px 14px} .key {display:inline-block;width:.8em;height:.8em;border:1px solid #657678;margin-right:4px}
.shiny-output-error-validation {color:#574821}
@media(max-width:750px){.workspace{grid-template-columns:1fr}.controls{padding:12px}.controls .form-group{margin-bottom:6px}.result{padding:10px}}
"
neighbor <- function(title, body) div(class="neighbor", h1(title), p(body),
  p("Read-only context in this development shell. Open Visualize to return to your current view."))
view_input <- radioButtons("view", "View", c("Daily profiles"="daily","Recording coverage"="coverage"))
ui <- page_navbar(title = tags$img(src="workbench-assets/brand/lightlogweb-wordmark-horizontal.svg",
  height=34, alt="LightLogWeb"), window_title="Visualize · LightLogWeb", id="nav", selected="Visualize",
  theme=bs_theme(version=5, primary="#0b6675"), fillable=FALSE,
  header=tags$head(tags$link(rel="stylesheet",href="workbench-assets/css/lightlogweb-fonts.css"), tags$style(styles)),
  nav_panel("Dashboard",neighbor("Dataset overview","MeLiDos IZTECH · four anonymous participants from the offline light-glasses snapshot.")),
  nav_panel("Prepare",neighbor("Preparation basis","Original one-minute measurements. This vision applies no recipe, wear filter, calibration or interpolation.")),
  nav_panel("Group",neighbor("Grouping basis","This vision uses participant and local date. No session Group preferences or drafts are loaded.")),
  nav_panel("Visualize", tags$main(tags$small("Milestone 10 · Development shell"),h1("Visualization workbench"),
    p(class="context","MeLiDos IZTECH · Light glasses · Original measurements grouped by participant and local date"),
    div(class="workspace",div(class="controls",view_input,
      conditionalPanel("input.view === 'daily'",
        checkboxGroupInput("people","Compare participants",ids,selected=ids),
        selectInput("day","Day of each recording",seq_len(day_count),selectize=FALSE),
        selectInput("scale","Light scale",c("Pseudo-log (includes zero)"="pseudo","Linear"="linear"),selectize=FALSE)),
      conditionalPanel("input.view === 'coverage'",
        selectInput("focus","Inspect participant",ids,selectize=FALSE),
        selectInput("channel","Check availability",c("Melanopic EDI"="MEDI","Auxiliary ambient channel"="AMB.LIGHT"),selectize=FALSE))),
    div(class="result",uiOutput("heading"),plotOutput("plot",height="auto"),uiOutput("key"),
      tags$details(tags$summary("Current plot settings"),verbatimTextOutput("spec")))),
    tags$details(tags$summary("Planned workbench views"),p("Future slices add multi-day exposure timelines, double plots, heatmaps, distributions, gap diagnostics and photoperiod or state overlays. Each will use the selected dataset and applied grouping.")),
    tags$details(tags$summary("Dataset and attribution"),p("First four sorted IDs, full files. Didikoglu, Akgun, Aydin, Kayar, Zauner and Spitschan (2025). Personal light exposure dataset for Izmir, Türkiye, v1.0.1. One-minute IZTECH snapshot."),
      tags$a(href="https://doi.org/10.5281/zenodo.16568109","Dataset DOI")," · ",
      tags$a(href="https://creativecommons.org/licenses/by/4.0/","CC BY 4.0")),
    p(class="build",paste("Development shell ·", build)))))
server <- function(input, output, session) {
  people <- reactive(intersect(ids,input$people))
  observeEvent(people(), {
    choices <- people()
    selected <- isolate(input$focus)
    if (!length(selected) || !selected %in% choices) selected <- head(choices,1)
    updateSelectInput(session,"focus",choices=choices,selected=selected)
  },ignoreNULL=FALSE)
  daily <- reactive(identical(input$view,"daily"))
  selected_days <- reactive({
    req(as.integer(input$day) %in% seq_len(day_count))
    lapply(dates[people()], `[`, as.integer(input$day))
  })
  rows <- reactive({
    parts <- Map(function(id,date) {
      x <- series[[id]]
      x <- x[x$date == date & !x$is.implicit & is.finite(x$MEDI),]
      x$panel <- paste(id,format(date,"%d %b %Y"),sep="  ·  ")
      x
    }, people(),selected_days())
    do.call(rbind,parts)
  })
  grid <- reactive({
    req(input$focus %in% people(), input$channel %in% c("MEDI","AMB.LIGHT"))
    coverage(input$focus,input$channel)
  })
  output$heading <- renderUI({
    if (daily()) tagList(h2("Daily light profiles"),p("Each dot is one measured minute of melanopic equivalent daylight illuminance (lx). Panels share axes and align by local clock time. Dates can differ."))
    else tagList(h2("Recording coverage"),p("Each row is a local date. Read across to see the status of each minute. Grey spans lie outside the retained file. These counts describe the file, not confirmed wear time."))
  })
  output$plot <- renderPlot({
    validate(need(length(people()) > 0,"Select a participant under Daily profiles to draw a plot."))
    if (daily()) {
      x <- rows()
      validate(need(nrow(x)>0,"No measured minutes in this window. Choose another day."))
      p <- ggplot(x,aes(minute/60,MEDI)) + geom_point(colour="#096f76",size=.5,alpha=.72) +
        facet_wrap(vars(panel), ncol=if (session$clientData$output_plot_width < 580) 1 else 2) +
        labs(y="Melanopic EDI (lx)") + hours + plot_theme
      if (identical(input$scale,"pseudo")) p <- p + scale_y_continuous(
        transform=scales::transform_pseudo_log(sigma=1, base=10),breaks=c(0,1,10,100,1000,10000,100000))
      p
    } else {
      g <- grid()
      runs <- do.call(rbind,lapply(split(g,g$date),function(day) {
        r <- rle(day$state)
        end <- cumsum(r$lengths)
        data.frame(date=day$date[1],start=(end-r$lengths)/60,end=end/60,state=r$values)
      }))
      ggplot(runs,aes(x=start,xend=end,y=date,yend=date,colour=state)) +
        geom_segment(linewidth=5,lineend="butt") + hours +
        scale_y_date("Local date",breaks=sort(unique(runs$date)),date_labels="%d %b %Y",
          expand=expansion(add=.5)) +
        scale_colour_manual(values=c(colours,"Channel present"="#007379"),guide="none") + plot_theme
    }
  },height=function() if (daily() && isTRUE(session$clientData$output_plot_width < 580)) max(230,length(people())*150) else 360,
  alt=reactive(if (daily()) paste("Minute-level daily melanopic EDI profiles for",paste(people(),collapse=", ")) else paste("Minute status by local date for",input$focus,". Counts follow the chart.")))
  output$key <- renderUI({
    if (!length(people())) return(NULL)
    if (daily()) return(p(if (input$scale=="pseudo") "Pseudo-log scale expands low light and retains measured zeros (sigma 1 lx, base 10)." else "Linear scale in lux, including measured zeros."))
    g <- grid()
    levels <- if (input$channel=="MEDI") states else c("Channel present","Missing","Outside file")
    palette <- c(colours,"Channel present"="#007379")
    div(class="legend",lapply(levels,function(label) tags$span(
      tags$i(class="key",style=paste0("background:",palette[[label]])),label," · ",
      format(sum(g$state==label),big.mark=",")," min")))
  })
  output$spec <- renderText({
    s <- list(build=build,source_sha256=sha,timezone=zone,basis="original; participant + local date",view=input$view)
    if (daily()) s <- c(s,list(variable="MEDI",unit="lx",people=as.list(people()),
      dates=lapply(selected_days(),as.character),scale=input$scale,geometry="one point per finite explicit minute"))
    else if (isTRUE(input$focus %in% people())) s <- c(s,list(variable=input$channel,person=input$focus,
      window=as.character(range(grid()$date)),unit="minute status",resolution="1 min"))
    jsonlite::toJSON(s,auto_unbox=TRUE,pretty=TRUE)
  })
}
if (sys.nframe() == 0L) runApp(shinyApp(ui,server), host="127.0.0.1",port=7540,launch.browser=FALSE)
