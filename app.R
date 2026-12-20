library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(DT)
library(scales)

# dataset
final.dropout <- readRDS("final.dropout.rds")

# presentation color theme
target.colors <- c(
  "Dropout" = "#1E3330",
  "Enrolled" = "#7A5D3D",
  "Graduate" = "#BEA088")

##########################################################



ui <- navbarPage(header = tags$head(
  tags$style(HTML("
    .shiny-plot-output {
      max-width: 1000px;
      margin: 0 auto;
    }
  "))
),
  title = "Academic Outcome Explorer",
  
  theme = bs_theme(
    version = 5,
    bg = "#F2F3F0",
    fg = "#1E3330",
    primary = "#556A67",
    secondary = "#A0A797"
  ),
  
  
 
  tabPanel(
    "Overview",
    
    br(),
    
    h2("Exploring Student Characteristics & Academic Outcomes"),
    
    p("An interactive exploration of demographic,
       socioeconomic, and academic characteristics
       among student outcomes in higher education."),
    
    hr(),
    
    fluidRow(
      column(3, wellPanel(
        h4("Total Students"),
        h2(textOutput("total"))
      )),
      
      column(3, wellPanel(
        h4("Dropout Rate"),
        h2(textOutput("dropout.rate"))
      )),
      
      column(3, wellPanel(
        h4("Continued Enrollment"),
        h2(textOutput("enrolled.rate"))
      )),
      
      column(3, wellPanel(
        h4("Graduation Rate"),
        h2(textOutput("graduate.rate"))
      ))
    ),
    
    hr(),
    
    fluidRow(
      column(7,
             plotOutput("target.plot", height = "450px")),
      column(5,
             DTOutput("target.table"))
    )
  ),
  
  tabPanel(
    "Demographic",
    br(),
    h2("Demographic Characteristics"),
    p("Explore the relationship between student
     demographics and academic outcomes."),
    
    sidebarLayout(
      sidebarPanel(
        selectInput(
          "demo.variable",
          "Select a Demographic Variable:",
          choices = c(
            "Age" = "age",
            "Gender" = "gender",
            "International Student Status" = "international",
            "Displaced Student Status" = "displaced",
            "Special Educational Needs" = "special"
          )
        )
      ),
      
      mainPanel(
        plotOutput("demo.plot", height = "500px"),
        br(),
        DTOutput("demo.table")
      )
    )
  ),
  
  
  tabPanel(
    "Socioeconomic",
    br(),
    h2("Socioeconomic Characteristics"),
    p("Explore the relationship between financial
     circumstances, parental backgrounds,
     and student outcomes."),
    
    sidebarLayout(
      sidebarPanel(
        selectInput(
          "socio.variable",
          "Select a Socioeconomic Variable:",
          choices = c(
            "Debtor Status" = "debtor",
            "Tuition Payment Status" = "p.tuition",
            "Scholarship Status" = "scholarship",
            "Mother's Education Level" = "m.education",
            "Father's Education Level" = "f.education",
            "Mother's Career Field" = "m.career",
            "Father's Career Field" = "f.career"
          )
        )
      ),
      
      mainPanel(
        uiOutput("socio.plot.ui"),
        br(),
        DTOutput("socio.table")
      )
    )
  ),
  tabPanel(
    "Academic",
    br(),
    h2("Academic Characteristics"),
    p("Explore the relationship between degree programs,
     attendance types, academic performance,
     and student outcomes."),
    
    sidebarLayout(
      sidebarPanel(
        selectInput(
          "academic.variable",
          "Select an Academic Variable:",
          choices = c(
            "Degree Program" = "course",
            "Daytime/Evening Attendance" = "attendance",
            "Previous Qualification Grade" = "p.grade",
            "First-Year Grade Level" = "g.level"
          )
        )
      ),
      
      mainPanel(
        uiOutput("academic.plot.ui"),
        br(),
        DTOutput("academic.table")
      )
    )
  )
)






server <- function(input, output, session) {
  
  freq <- table(final.dropout$target)
  
  target.table <- data.frame(
    Outcome = names(freq),
    Frequency = as.numeric(freq),
    Percentage = round(
      as.numeric(prop.table(freq)) * 100, 2)
  )
  
  
  
  
  output$total <- renderText({
    comma(nrow(final.dropout))
  })
  
  output$dropout.rate <- renderText({
    percent(mean(final.dropout$target == "Dropout"),
            accuracy = 0.01)
  })
  
  output$enrolled.rate <- renderText({
    percent(mean(final.dropout$target == "Enrolled"),
            accuracy = 0.01)
  })
  
  output$graduate.rate <- renderText({
    percent(mean(final.dropout$target == "Graduate"),
            accuracy = 0.01)
  })
  
  
  
  
  
  
  output$target.plot <- renderPlot({
    
    ggplot(target.table,
           aes(x = Outcome,
               y = Frequency,
               fill = Outcome)) +
      geom_col(width = 0.7) +
      geom_text(aes(label = paste0(
        comma(Frequency), "\n(",
        Percentage, "%)")),
        vjust = -0.5, size = 4) +
      scale_fill_manual(values = target.colors) +
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      labs(
        title = "Distribution of Student Outcomes",
        x = "Student Outcome",
        y = "Number of Students"
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(
          face = "bold", hjust = 0.5),
        legend.position = "none"
      )
  })
  
  
  
  
  
  output$target.table <- renderDT({
    
    display.table <- rbind(
      target.table,
      data.frame(
        Outcome = "Total",
        Frequency = sum(freq),
        Percentage = 100
      )
    )
    
    datatable(
      display.table,
      rownames = FALSE,
      caption = htmltools::tags$caption(
        style = "font-weight: bold;
                 font-size: 18px;
                 color: #1E3330;
                 text-align: center;
                 caption-side: top;",
        "Distribution of Student Outcomes"
      ),
      options = list(dom = "t", ordering = FALSE)
    ) %>%
      formatRound("Percentage", digits = 2) %>%
      formatStyle(
        columns = names(display.table),
        backgroundColor = "#F2F3F0",
        color = "#1E3330"
      ) %>%
      formatStyle(
        "Outcome",
        target = "row",
        fontWeight = styleEqual("Total", "bold"),
        backgroundColor = styleEqual("Total", "#A0A797")
      )
  })
  
  
  demo.data <- reactive({
    
    variable <- input$demo.variable
    
    final.dropout %>%
      transmute(
        Outcome = target,
        Category = .data[[variable]]
      )
  })
  

  output$demo.plot <- renderPlot({
    
    variable <- input$demo.variable
    data <- demo.data()
    
    variable.label <- switch(variable,
                             age = "Age",
                             gender = "Gender",
                             international = "International Student Status",
                             displaced = "Displaced Student Status",
                             special = "Special Educational Needs"
    )
    
    if (variable == "age") {
      
      ggplot(data, aes(x = Outcome,
                       y = Category,
                       fill = Outcome)) +
        geom_boxplot(width = 0.6, alpha = 0.85) +
        scale_fill_manual(values = target.colors) +
        labs(
          title = "Age by Student Outcome",
          x = "Student Outcome",
          y = "Age (Years)"
        ) +
        theme_minimal(base_size = 14) +
        theme(
          plot.title = element_text(
            face = "bold", hjust = 0.5),
          legend.position = "none"
        )
      
    } else {
      
      plot.data <- data %>%
        count(Category, Outcome) %>%
        group_by(Category) %>%
        mutate(
          N = sum(n),
          Proportion = n / N,
          Label = paste0(Category, "\n(n = ", N, ")")
        ) %>%
        ungroup()
      
      ggplot(plot.data,
             aes(x = Label, y = Proportion,
                 fill = Outcome)) +
        geom_col(width = 0.6) +
        geom_text(
          aes(label = percent(Proportion,
                              accuracy = 0.1)),
          position = position_stack(vjust = 0.5),
          color = "white", size = 4.5
        ) +
        scale_fill_manual(values = target.colors) +
        scale_y_continuous(
          labels = percent,
          expand = expansion(mult = c(0, 0.02))
        ) +
        labs(
          title = paste("Student Outcomes by", variable.label),
          x = variable.label,
          y = "Percentage of Students",
          fill = "Student Outcome"
        ) +
        theme_minimal(base_size = 14) +
        theme(
          plot.title = element_text(
            face = "bold", hjust = 0.5),
          legend.position = "bottom",
          panel.grid.major.x = element_blank(),
          panel.grid.minor = element_blank()
        )
    }
  })
  

  output$demo.table <- renderDT({
    
    data <- demo.data()
    
    if (input$demo.variable == "age") {
      
      result <- data %>%
        group_by(Outcome) %>%
        summarise(
          N = n(),
          Mean = mean(Category),
          SD = sd(Category),
          Minimum = min(Category),
          Q1 = quantile(Category, 0.25),
          Median = median(Category),
          Q3 = quantile(Category, 0.75),
          Maximum = max(Category),
          .groups = "drop"
        )
      
    } else {
      
      result <- data %>%
        count(Category, Outcome, name = "Frequency") %>%
        group_by(Category) %>%
        mutate(
          Percentage = 100 * Frequency / sum(Frequency)
        ) %>%
        ungroup()
    }
    
    result <- result %>%
      mutate(across(where(is.numeric), ~round(.x, 2)))
    
    datatable(
      result,
      rownames = FALSE,
      caption = htmltools::tags$caption(
        style = "font-weight: bold;
               font-size: 18px;
               color: #1E3330;
               text-align: center;
               caption-side: top;",
        "Descriptive Statistics"
      ),
      options = list(dom = "t", ordering = FALSE)
    ) %>%
      formatStyle(
        columns = names(result),
        backgroundColor = "#F2F3F0",
        color = "#1E3330"
      )
  })
  
 
  
  socio.labels <- c(
    "debtor" = "Debtor Status",
    "p.tuition" = "Tuition Payment Status",
    "scholarship" = "Scholarship Status",
    "m.education" = "Mother's Education Level",
    "f.education" = "Father's Education Level",
    "m.career" = "Mother's Career Field",
    "f.career" = "Father's Career Field"
  )
  
  socio.data <- reactive({
    
    variable <- input$socio.variable
    
    final.dropout %>%
      transmute(
        Category = .data[[variable]],
        Outcome = target
      ) %>%
      count(Category, Outcome) %>%
      tidyr::complete(Category, Outcome,
                      fill = list(n = 0)) %>%
      group_by(Category) %>%
      mutate(
        N = sum(n),
        Proportion = n / N
      ) %>%
      ungroup() %>%
      filter(N > 0)
  })
  
  
  output$socio.plot.ui <- renderUI({
    
    height <- if (input$socio.variable %in%
                  c("m.career", "f.career")) {
      "800px"
    } else if (input$socio.variable %in%
               c("m.education", "f.education")) {
      "600px"
    } else {
      "500px"
    }
    
    plotOutput("socio.plot", height = height)
  })
  
 
  
  output$socio.plot <- renderPlot({
    
    variable <- input$socio.variable
    variable.label <- socio.labels[[variable]]
    data <- socio.data()
    
    if (variable %in%
        c("debtor", "p.tuition", "scholarship")) {
      
     
      
      data <- data %>%
        mutate(Label = paste0(
          Category, "\n(n = ", N, ")"
        ))
      
      ggplot(data,
             aes(x = Label, y = Proportion,
                 fill = Outcome)) +
        geom_col(width = 0.6) +
        geom_text(
          aes(label = ifelse(
            Proportion >= 0.03,
            percent(Proportion, accuracy = 0.1),
            ""
          )),
          position = position_stack(vjust = 0.5),
          color = "white", size = 4.5
        ) +
        scale_fill_manual(values = target.colors) +
        scale_y_continuous(
          labels = percent,
          expand = expansion(mult = c(0, 0.02))
        ) +
        labs(
          title = paste("Student Outcomes by",
                        variable.label),
          x = variable.label,
          y = "Percentage of Students",
          fill = "Student Outcome"
        ) +
        theme_minimal(base_size = 14) +
        theme(
          plot.title = element_text(
            face = "bold", hjust = 0.5),
          legend.position = "bottom",
          panel.grid.major.x = element_blank(),
          panel.grid.minor = element_blank()
        )
      
    } else {
      
      # Parental ed level and career 
      
      if (variable %in%
          c("m.education", "f.education")) {
        
        education.levels <- c(
          "Cannot Read or Write",
          "Less Than High School",
          "High School",
          "Some College",
          "Bachelor's Degree",
          "Master's Degree",
          "Doctorate / PhD",
          "Technical / Specialized Education",
          "Unknown"
        )
        
        data$Category <- factor(
          data$Category,
          levels = rev(education.levels)
        )
        
      } else {
        
        data$Category <- factor(
          data$Category,
          levels = rev(sort(unique(
            as.character(data$Category)
          )))
        )
      }
      
      ggplot(data,
             aes(x = Outcome, y = Category,
                 fill = Proportion)) +
        geom_tile(color = "white", linewidth = 0.8) +
        geom_text(
          aes(
            label = paste0(
              percent(Proportion, accuracy = 0.1),
              "\n(", n, "/", N, ")"
            ),
            color = Proportion >= 0.65
          ),
          size = 3.5
        ) +
        scale_color_manual(
          values = c("FALSE" = "#1E3330",
                     "TRUE" = "white"),
          guide = "none"
        ) +
        scale_fill_gradient(
          low = "#F2F3F0",
          high = "#1E3330",
          limits = c(0, 1),
          labels = percent
        ) +
        labs(
          title = paste("Student Outcomes by",
                        variable.label),
          x = "Student Outcome",
          y = variable.label,
          fill = "Percentage"
        ) +
        theme_minimal(base_size = 13) +
        theme(
          plot.title = element_text(
            face = "bold", hjust = 0.5),
          panel.grid = element_blank(),
          legend.position = "bottom"
        )
    }
  })
  
  # socioeconomic 
  
  output$socio.table <- renderDT({
    
    result <- socio.data() %>%
      transmute(
        Category,
        Outcome,
        Frequency = n,
        Total = N,
        Percentage = round(Proportion * 100, 2)
      )
    
    datatable(
      result,
      rownames = FALSE,
      caption = htmltools::tags$caption(
        style = "font-weight: bold;
               font-size: 18px;
               color: #1E3330;
               text-align: center;
               caption-side: top;",
        "Student Outcomes: Descriptive Statistics"
      ),
      options = list(
        pageLength = 15,
        lengthChange = FALSE,
        ordering = TRUE,
        searching = TRUE
      )
    ) %>%
      formatRound("Percentage", digits = 2) %>%
      formatStyle(
        columns = names(result),
        backgroundColor = "#F2F3F0",
        color = "#1E3330"
      )
  })
  
  
  academic.labels <- c(
    "course" = "Degree Program",
    "attendance" = "Attendance Type",
    "p.grade" = "Previous Qualification Grade",
    "g.level" = "First-Year Grade Level"
  )
  
  academic.data <- reactive({
    
    variable <- input$academic.variable
    
    final.dropout %>%
      transmute(
        Category = .data[[variable]],
        Outcome = target
      )
  })
  

  academic.cat <- reactive({
    
    data <- academic.data() %>%
      count(Category, Outcome) %>%
      tidyr::complete(Category, Outcome,
                      fill = list(n = 0)) %>%
      group_by(Category) %>%
      mutate(
        N = sum(n),
        Proportion = n / N
      ) %>%
      ungroup() %>%
      filter(N > 0)
    
    data
  })
  
  
  output$academic.plot.ui <- renderUI({
    
    height <- if (input$academic.variable == "course") {
      "800px"
    } else {
      "500px"
    }
    
    plotOutput("academic.plot", height = height)
  })
  
  # plot
  
  output$academic.plot <- renderPlot({
    
    variable <- input$academic.variable
    variable.label <- academic.labels[[variable]]
    
    if (variable == "p.grade") {
      
      # Previous grade
      
      ggplot(academic.data(),
             aes(x = Outcome, y = Category,
                 fill = Outcome)) +
        geom_boxplot(width = 0.6, alpha = 0.85) +
        scale_fill_manual(values = target.colors) +
        labs(
          title = "Previous Qualification Grade by Student Outcome",
          x = "Student Outcome",
          y = "Previous Qualification Grade"
        ) +
        theme_minimal(base_size = 14) +
        theme(
          plot.title = element_text(
            face = "bold", hjust = 0.5),
          legend.position = "none",
          panel.grid.minor = element_blank()
        )
      
    } else {
      
      data <- academic.cat()
      
      # 1st year grade level
      
      if (variable == "g.level") {
        
        data$Category <- factor(
          data$Category,
          levels = c(
            "No Grade",
            "Very Poor",
            "Poor",
            "Average",
            "Good",
            "Very Good"
          )
        )
        
        data <- data %>%
          arrange(Category)
      }
      
      # courses by drop
      
      if (variable == "course") {
        
        course.order <- data %>%
          filter(Outcome == "Dropout") %>%
          arrange(Proportion) %>%
          pull(Category)
        
        data$Category <- factor(
          data$Category,
          levels = course.order
        )
        
        data <- data %>%
          arrange(Category)
      }
      

      
      data <- data %>%
        mutate(
          Label = paste0(Category, "\n(n = ", N, ")"),
          Label = factor(Label, levels = unique(Label))
        )
      
      p <- ggplot(data,
                  aes(x = Label, y = Proportion,
                      fill = Outcome)) +
        geom_col(width = 0.7) +
        geom_text(
          aes(label = ifelse(
            Proportion >= 0.05,
            percent(Proportion, accuracy = 0.1),
            ""
          )),
          position = position_stack(vjust = 0.5),
          color = "white",
          size = 4
        ) +
        scale_fill_manual(values = target.colors) +
        scale_y_continuous(
          labels = percent,
          expand = expansion(mult = c(0, 0.02))
        ) +
        labs(
          title = paste("Student Outcomes by",
                        variable.label),
          x = variable.label,
          y = "Percentage of Students",
          fill = "Student Outcome"
        ) +
        theme_minimal(base_size = 14) +
        theme(
          plot.title = element_text(
            face = "bold", hjust = 0.5),
          legend.position = "bottom",
          panel.grid.major.x = element_blank(),
          panel.grid.minor = element_blank()
        )
      
  
      
      if (variable == "course") {
        
        p <- p +
          coord_flip() +
          theme(
            axis.text.y = element_text(size = 10),
            plot.margin = margin(10, 20, 10, 10)
          )
      }
      
      p
    }
  })
  

  
  output$academic.table <- renderDT({
    
    if (input$academic.variable == "p.grade") {
      
      result <- academic.data() %>%
        group_by(Outcome) %>%
        summarise(
          N = n(),
          Mean = mean(Category),
          SD = sd(Category),
          Minimum = min(Category),
          Q1 = quantile(Category, 0.25),
          Median = median(Category),
          Q3 = quantile(Category, 0.75),
          Maximum = max(Category),
          .groups = "drop"
        )
      
    } else {
      
      result <- academic.cat() %>%
        transmute(
          Category,
          Outcome,
          Frequency = n,
          Total = N,
          Percentage = Proportion * 100
        )
      
      if (input$academic.variable == "g.level") {
        
        result$Category <- factor(
          result$Category,
          levels = c(
            "No Grade",
            "Very Poor",
            "Poor",
            "Average",
            "Good",
            "Very Good"
          )
        )
        
        result <- result %>%
          arrange(Category)
      }
    }
    
    result <- result %>%
      mutate(across(where(is.numeric), ~round(.x, 2)))
    
    datatable(
      result,
      rownames = FALSE,
      caption = htmltools::tags$caption(
        style = "font-weight: bold;
               font-size: 18px;
               color: #1E3330;
               text-align: center;
               caption-side: top;",
        "Academic Characteristics: Descriptive Statistics"
      ),
      options = list(
        pageLength = 18,
        lengthChange = FALSE,
        ordering = TRUE,
        searching = TRUE,
        scrollX = TRUE
      )
    ) %>%
      formatStyle(
        columns = names(result),
        backgroundColor = "#F2F3F0",
        color = "#1E3330"
      )
  })
  
  
  
  
}


shinyApp(ui = ui, server = server)
























