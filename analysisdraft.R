setwd("H:/DATA 824/final")

library(readxl)
final.dropout <- read_excel("final.dropout.xlsx")
View(final.dropout)

library(ggplot2)
library(knitr)

#install.packages("DT")
library(DT)



target.colors <- c(
  "#1E3330",
  "#7A5D3D",
  "#BF9F85",
  "#A0A797",
  "#556A67",
  "#7A6E52",
  "#A8A377"
) 

######################################################################################




freq <- table(final.dropout$target)

target.table <- data.frame(
  Outcome = names(freq),
  Frequency = as.numeric(freq),
  Percentage = round(as.numeric(prop.table(freq)) * 100, 2)
)

target.table <- rbind(target.table,
                      data.frame(Outcome = "Total",
                                 Frequency = sum(freq),
                                 Percentage = 100))

datatable(target.table,
          rownames = FALSE,
          caption = htmltools::tags$caption(
            style = "font-weight: bold;
                     font-size: 18px;
                     color: #1E3330;
                     text-align: center;
                     caption-side: top;",
            "Distribution of Student Outcomes"),
          options = list(dom = "t", ordering = FALSE)) %>%
  formatRound("Frequency", digits = 0) %>%
  formatCurrency("Percentage", currency = "%",
                 digits = 2, before = FALSE) %>%
  formatStyle(
    columns = names(target.table),
    backgroundColor = "#F2F3F0",
    color = "#1E3330"
  ) %>%
  formatStyle(
    "Outcome",
    target = "row",
    fontWeight = styleEqual("Total", "bold"),
    backgroundColor = styleEqual("Total", "#A0A797") )







######################################################################################



# Bar graph for target variable


p1 <- ggplot(final.dropout, aes(x = target, fill = target)) +
  geom_bar() +
  geom_text(stat = "count",
            aes(label = paste0(after_stat(count), "\n(",
                               round(after_stat(count / sum(count) * 100), 2),
                               "%)")),
            vjust = -0.5, size = 4) +
  scale_fill_manual(values = c(
    "Dropout" = "#7A5D3D",
    "Enrolled" = "#BF9F85",
    "Graduate" = "#556A67")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Distribution of Student Outcomes",
       x = "Student Outcome",
       y = "Number of Students") +
  theme_minimal() +
  theme(legend.position = "none")

p1




######################################################################################

# Age dist


p2 <- ggplot(final.dropout, aes(x = age)) +
  geom_histogram(binwidth = 2,
                 fill = "#556A67",
                 color = "white",
                 boundary = 0) +
  labs(title = "Distribution of Age",
       x = "Age (Years)",
       y = "Number of Students") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold",
                                  hjust = 0.5))

p2


######################################################################################


# age by outcome 

p3 <- ggplot(final.dropout,
             aes(x = target, y = age, fill = target)) +
  geom_boxplot(alpha = 0.85, width = 0.6) +
  scale_fill_manual(values = target.colors) +
  labs(title = "Age by Student Outcome",
       x = "Student Outcome",
       y = "Age (Years)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold",
                                  hjust = 0.5),
        legend.position = "none")

p3


######################################################################################

# age table

library(dplyr)
library(DT)

age.table <- final.dropout %>%
  group_by(target) %>%
  summarise(
    N = n(),
    Mean = mean(age),
    SD = sd(age),
    Minimum = min(age),
    Q1 = quantile(age, 0.25),
    Median = median(age),
    Q3 = quantile(age, 0.75),
    Maximum = max(age)
  )

datatable(age.table,
          rownames = FALSE,
          colnames = c("Outcome", "N", "Mean", "SD",
                       "Min", "Q1", "Median", "Q3", "Max"),
          caption = htmltools::tags$caption(
            style = "font-weight: bold;
                     font-size: 18px;
                     color: #1E3330;
                     text-align: center;
                     caption-side: top;",
            "Descriptive Statistics: Age by Student Outcome"),
          options = list(dom = "t", ordering = FALSE)) %>%
  formatRound(c("Mean", "SD"), digits = 2) %>%
  formatStyle(
    columns = names(age.table),
    backgroundColor = "#F2F3F0",
    color = "#1E3330"
  )




######################################################################################


## all four of the categorical demo vars

demo <- demo %>%
  group_by(Variable, Category) %>%
  mutate(N = sum(n),
         Label = paste0(Category, "\n(n = ", N, ")")) %>%
  ungroup()

p4 <- ggplot(demo,
             aes(x = Label, y = Proportion, fill = target)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = scales::percent(Proportion,
                                        accuracy = 0.1)),
            position = position_stack(vjust = 0.5),
            color = "white", size = 3.5) +
  facet_wrap(~Variable, scales = "free_x", ncol = 2) +
  scale_fill_manual(values = target.colors) +
  scale_y_continuous(labels = scales::percent,
                     expand = expansion(mult = c(0, 0.02))) +
  labs(title = "Student Outcomes by Demographic Characteristics",
       x = NULL,
       y = "Percentage of Students",
       fill = "Student Outcome:") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    strip.text = element_text(face = "bold", size = 11),
    strip.background = element_rect(fill = "#A0A797",
                                    color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

p4





######################################################################################

## Student Outcomes by Financial Characteristics

finance <- final.dropout %>%
  select(target, debtor, p.tuition, scholarship) %>%
  mutate(across(-target, as.character)) %>%
  pivot_longer(
    cols = -target,
    names_to = "Variable",
    values_to = "Category"
  ) %>%
  mutate(Variable = recode(Variable,
                           debtor = "Debtor Status",
                           p.tuition = "Tuition Paid",
                           scholarship = "Scholarship Status"
  )) %>%
  count(Variable, Category, target) %>%
  group_by(Variable, Category) %>%
  mutate(
    N = sum(n),
    Proportion = n / N,
    Label = paste0(Category, "\n(n = ", N, ")")
  ) %>%
  ungroup()

p5 <- ggplot(finance,
             aes(x = Label, y = Proportion, fill = target)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = scales::percent(Proportion,
                                        accuracy = 0.1)),
            position = position_stack(vjust = 0.5),
            color = "white", size = 3.5) +
  facet_wrap(~Variable, scales = "free_x", ncol = 3) +
  scale_fill_manual(values = target.colors) +
  scale_y_continuous(
    labels = scales::percent,
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(title = "Student Outcomes by Financial Characteristics",
       x = NULL,
       y = "Percentage of Students",
       fill = "Student Outcome:") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    strip.text = element_text(face = "bold", size = 10),
    strip.background = element_rect(fill = "#A0A797",
                                    color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

p5


######################################################################################

## Socioeconomic

education <- education %>%
  mutate(Education = factor(Education,
                            levels = rev(c(
                              "Cannot Read or Write",
                              "Less Than High School",
                              "High School",
                              "Some College",
                              "Bachelor's Degree",
                              "Master's Degree",
                              "Doctorate / PhD",
                              "Technical / Specialized Education",
                              "Unknown"
                            ))
  ))

p6 <- ggplot(education,
             aes(x = target, y = Education,
                 fill = Proportion)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(
    label = paste0(
      scales::percent(Proportion, accuracy = 0.1),
      "\n(", n, "/", N, ")"),
    color = Proportion > 0.5),
    size = 3) +
  facet_wrap(~Parent, ncol = 2) +
  scale_fill_gradient(
    low = "#F2F3F0",
    high = "#1E3330",
    limits = c(0, 1),
    labels = scales::percent
  ) +
  scale_color_manual(
    values = c("FALSE" = "#1E3330", "TRUE" = "white"),
    guide = "none"
  ) +
  labs(title = "Student Outcomes by Parental Education",
       x = "Student Outcome",
       y = "Education Level",
       fill = "Percentage") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    strip.text = element_text(face = "bold"),
    strip.background = element_rect(fill = "#A0A797",
                                    color = NA),
    panel.grid = element_blank(),
    legend.position = "bottom"
  )

p6




################ 

# parent career

career <- final.dropout %>%
  select(target, m.career, f.career) %>%
  mutate(across(-target, as.character)) %>%
  pivot_longer(
    cols = -target,
    names_to = "Parent",
    values_to = "Career"
  ) %>%
  mutate(Parent = recode(Parent,
                         m.career = "Mother's Career",
                         f.career = "Father's Career"
  )) %>%
  count(Parent, Career, target) %>%
  complete(nesting(Parent, Career), target,
           fill = list(n = 0)) %>%
  group_by(Parent, Career) %>%
  mutate(
    N = sum(n),
    Proportion = n / N
  ) %>%
  ungroup()

p7 <- ggplot(career,
             aes(x = target, y = Career,
                 fill = Proportion)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(
    label = paste0(
      scales::percent(Proportion, accuracy = 0.1),
      "\n(", n, "/", N, ")"),
    color = Proportion > 0.5),
    size = 3) +
  facet_wrap(~Parent, ncol = 2) +
  scale_fill_gradient(
    low = "#F2F3F0",
    high = "#1E3330",
    limits = c(0, 1),
    labels = scales::percent
  ) +
  scale_color_manual(
    values = c("FALSE" = "#1E3330", "TRUE" = "white"),
    guide = "none"
  ) +
labs(title = "Student Outcomes by Parental Career Field",
       x = "Student Outcome",
       y = "Career Field",
       fill = "Percentage") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    strip.text = element_text(face = "bold"),
    strip.background = element_rect(fill = "#A0A797",
                                    color = NA),
    panel.grid = element_blank(),
    legend.position = "bottom",
    axis.text.y = element_text(size = 8)
  )

p7


career %>%
  distinct(Parent, Career, N) %>%
  arrange(Parent, desc(N)) %>%
  print(n = Inf)


ggsave("P.Career.Heatmap.png",
       plot = p7,
       width = 12,
       height = 10,
       dpi = 300,
       bg = "white")




######################################################################################


## academic

course.data <- final.dropout %>%
  count(course, target) %>%
  complete(course, target, fill = list(n = 0)) %>%
  group_by(course) %>%
  mutate(
    N = sum(n),
    Proportion = n / N,
    Dropout.Rate = sum(Proportion[target == "Dropout"]),
    Label = paste0(course, " (n = ", N, ")")
  ) %>%
  ungroup()

p8 <- ggplot(course.data,
             aes(x = reorder(Label, Dropout.Rate),
                 y = Proportion, fill = target)) +
  geom_col(width = 0.75) +
  geom_text(aes(label = ifelse(
    Proportion >= 0.05,
    scales::percent(Proportion, accuracy = 0.1), "")),
    position = position_stack(vjust = 0.5),
    color = "white", size = 3) +
  coord_flip() +
  scale_fill_manual(values = target.colors) +
  scale_y_continuous(
    labels = scales::percent,
    expand = expansion(mult = c(0, 0))
  ) +
  labs(title = "Student Outcomes by Degree Program",
       x = NULL,
       y = "Percentage of Students",
       fill = "Student Outcome:") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    axis.text.y = element_text(size = 9)
  )

p8


attendance.data <- final.dropout %>%
  count(attendance, target) %>%
  group_by(attendance) %>%
  mutate(
    N = sum(n),
    Proportion = n / N,
    Label = paste0(attendance, "\n(n = ", N, ")")
  ) %>%
  ungroup()

p9 <- ggplot(attendance.data,
             aes(x = Label, y = Proportion, fill = target)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = scales::percent(Proportion,
                                        accuracy = 0.1)),
            position = position_stack(vjust = 0.5),
            color = "white", size = 4) +
  scale_fill_manual(values = target.colors) +
  scale_y_continuous(
    labels = scales::percent,
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(title = "Student Outcomes by Attendance Type",
       x = "Attendance Type",
       y = "Percentage of Students",
       fill = "Student Outcome:") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

p9

p8 <- p8 + theme(
  plot.margin = margin(10, 20, 10, 10)
)

p8



###########






p10 <- ggplot(final.dropout,
              aes(x = target, y = p.grade, fill = target)) +
  geom_boxplot(width = 0.6, alpha = 0.85) +
  scale_fill_manual(values = target.colors) +
  labs(title = "Previous Qualification Grade by Student Outcome",
       x = "Student Outcome",
       y = "Previous Qualification Grade") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "none",
    panel.grid.minor = element_blank()
  )

p10


grade.table <- final.dropout %>%
  group_by(target) %>%
  summarise(
    N = n(),
    Mean = mean(p.grade),
    SD = sd(p.grade),
    Minimum = min(p.grade),
    Q1 = quantile(p.grade, 0.25),
    Median = median(p.grade),
    Q3 = quantile(p.grade, 0.75),
    Maximum = max(p.grade)
  )

datatable(grade.table,
          rownames = FALSE,
          colnames = c("Outcome", "N", "Mean", "SD",
                       "Min", "Q1", "Median", "Q3", "Max"),
          caption = htmltools::tags$caption(
            style = "font-weight: bold;
                     font-size: 18px;
                     color: #1E3330;
                     text-align: center;
                     caption-side: top;",
            "Descriptive Statistics: Previous Qualification Grade"),
          options = list(dom = "t", ordering = FALSE)) %>%
  formatRound(c("Mean", "SD"), digits = 2) %>%
  formatStyle(
    columns = names(grade.table),
    backgroundColor = "#F2F3F0",
    color = "#1E3330"
  )


grade.data <- final.dropout %>%
  count(g.level, target) %>%
  group_by(g.level) %>%
  mutate(
    N = sum(n),
    Proportion = n / N
  ) %>%
  ungroup() %>%
  mutate(g.level = factor(g.level,
                          levels = c("No Grade",
                                     "Very Poor",
                                     "Poor",
                                     "Average",
                                     "Good",
                                     "Very Good")
  )) %>%
  arrange(g.level) %>%
  mutate(Label = paste0(g.level, "\n(n = ", N, ")"),
         Label = factor(Label, levels = unique(Label)))

p11 <- ggplot(grade.data,
              aes(x = Label, y = Proportion, fill = target)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = ifelse(
    Proportion >= 0.05,
    scales::percent(Proportion, accuracy = 0.1), "")),
    position = position_stack(vjust = 0.5),
    color = "white", size = 3.5) +
  scale_fill_manual(values = target.colors) +
  scale_y_continuous(
    labels = scales::percent,
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(title = "Student Outcomes by First-Year Grade Level",
       x = "First-Year Grade Level",
       y = "Percentage of Students",
       fill = "Student Outcome") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

p11


######################################################################################





























