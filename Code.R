#Setting the working directory
setwd("D:/Uni/Master/2. Semester/archaeopteryx_project")
getwd()


#Importing the character data fo Avialan and Deinonychosaurian
Av <- read.table(
  "results/day4_character_support/H1_character_likelihoods.sitelh",
  header = TRUE,
  comment.char = "#",
  stringsAsFactors = FALSE
)

Dein <- read.table(
  "results/day4_character_support/H2_character_likelihoods.sitelh",
  header = TRUE,
  comment.char = "#",
  stringsAsFactors = FALSE
)


#Confirm that the character numbers match
identical(Av$Site, Dein$Site)


#Create the character-support table
char_support <- data.frame(
  Character = Av$Site,
  lnL_Avialan = Av$LnL,
  lnL_Deinonychosaurian = Dein$LnL
)


#Calculate the difference for every character:
char_support$Delta_lnL <- char_support$lnL_Avialan - char_support$lnL_Deinonychosaurian


#Assign categories
tolerance <- 0.0001

char_support$Favours <- ifelse(
  char_support$Delta_lnL > tolerance,
  "H1 avialan",
  ifelse(
    char_support$Delta_lnL < -tolerance,
    "H2 deinonychosaurian",
    "Tie"
  )
)

#Check the overall difference
sum(char_support$Delta_lnL)
##11.4877
sum(char_support$lnL_Avialan)
##-7636.295
sum(char_support$lnL_Deinonychosaurian)
##-7647.782
sum_Av_support <- sum(
  char_support$Delta_lnL[char_support$Delta_lnL > tolerance]
)
sum_Dein_support <- sum(
  char_support$Delta_lnL[char_support$Delta_lnL < -tolerance]
)
sum_Av_support
sum_Dein_support
sum_Av_support + sum_Dein_support


#Count the characters favouring each hypothesis
table(char_support$Favours)
##H1 avialan: 199
##H2 deinonychosaurian: 175


#Identify the strongest characters
##H1 avialan
head(
  char_support[order(-char_support$Delta_lnL), ],
  10
)
##H2 deinonychosaurian
head(
  char_support[order(char_support$Delta_lnL), ],
  10
)


#Save the complete table
write.csv(
  char_support,
  "results/day4_character_support/character_support_H1_vs_H2.csv",
  row.names = FALSE
)


#Examine the distribution
summary(char_support$Delta_lnL)
sd(char_support$Delta_lnL)


#Identify strongly discriminating characters
strong_characters <- char_support[
  abs(char_support$Delta_lnL) > 0.5,
]

strong_characters <- strong_characters[
  order(-abs(strong_characters$Delta_lnL)),
]

strong_characters
table(strong_characters$Favours)

write.csv(
  strong_characters,
  "results/day4_character_support/strong_characters_over_0.5.csv",
  row.names = FALSE
)


#Calculate the contribution of the ten strongest characters of each:
#Avialan
sum(head(
  char_support[order(-char_support$Delta_lnL), "Delta_lnL"],
  10
))
#Deinonychosaurian
sum(head(
  char_support[order(char_support$Delta_lnL), "Delta_lnL"],
  10
))


#Reparing the CSV-file
path <- "D:/Uni/Master/2. Semester/archaeopteryx_project/results/day4_character_support/strong_characters_over_0.5_self.csv"
lines <- readLines(
  path,
  encoding = "latin1",
  warn = FALSE
)
lines <- iconv(
  lines,
  from = "Windows-1252",
  to = "UTF-8"
)
which(is.na(lines))
lines <- sub('^"', "", lines)
lines <- sub('"$', "", lines)
lines <- gsub('""', '"', lines, fixed = TRUE)


#Importing the completed csv-file 
strong_characters_self <- read.csv(
  text = paste(lines, collapse = "\n"),
  stringsAsFactors = FALSE,
  check.names = FALSE
)



region_order <- c(
  "Cranial",
  "Dental",
  "Axial",
  "Pectoral",
  "Forelimb",
  "Pelvic",
  "Hindlimb"
)


present_regions <- region_order[
  region_order %in% strong_characters_self$Region
]

region_summary <- do.call(
  rbind,
  lapply(
    present_regions,
    function(region_name) {
      
      x <- strong_characters_self[
        strong_characters_self$Region == region_name,
      ]
      
      data.frame(
        Region = region_name,
        Strong_total = nrow(x),
        H1_avialan = sum(x$Favours == "H1 avialan"),
        H2_deinonychosaurian = sum(
          x$Favours == "H2 deinonychosaurian"
        ),
        Positive_H1_support = sum(
          x$Delta_lnL[x$Delta_lnL > 0],
          na.rm = TRUE
        ),
        Negative_H2_support = sum(
          x$Delta_lnL[x$Delta_lnL < 0],
          na.rm = TRUE
        ),
        Net_Delta_lnL = sum(
          x$Delta_lnL,
          na.rm = TRUE
        ),
        Absolute_Delta_lnL = sum(
          abs(x$Delta_lnL),
          na.rm = TRUE
        )
      )
    }
  )
)


region_summary_print <- region_summary

numeric_columns <- sapply(region_summary_print, is.numeric)

region_summary_print[numeric_columns] <- round(
  region_summary_print[numeric_columns],
  3
)

region_summary_print



write.csv(
  region_summary,
  "results/day5_interpretation/anatomical_region_summary.csv",
  row.names = FALSE
)


#Import all the character data
character_support <- read.csv("D:/Uni/Master/2. Semester/archaeopteryx_project/results/day4_character_support/character_support_H1_vs_H2.csv")


#Combine the two datasets
plot_data_final <- merge(
  character_support,
  strong_characters_self[
    , c("Character", "Description", "Region")
  ],
  by = "Character",
  all.x = TRUE,
  sort = FALSE
)


#Create the strong character variable
plot_data_final$Strong <- abs(plot_data_final$Delta_lnL) > 0.5


#Create better categories for interpretation and plotting
plot_data_final$Plot_group <- ifelse(
  plot_data_final$Delta_lnL > 0.5,
  "Strong: avialan",
  ifelse(
    plot_data_final$Delta_lnL < -0.5,
    "Strong: deinonychosaurian",
    "Weakly discriminating"
  )
)


#Five strongest characters favouring the avialan topology
avialan_order <- order(
  plot_data_final$Delta_lnL,
  decreasing = TRUE,
  na.last = NA
)

top_avialan <- plot_data_final[
  head(avialan_order, 5),
]


#Five strongest characters favouring the deinonychosaurian topology
deinonychosaurian_order <- order(
  plot_data_final$Delta_lnL,
  decreasing = FALSE,
  na.last = NA
)

top_deinonychosaurian <- plot_data_final[
  head(deinonychosaurian_order, 5),
]


#Combine strongest characters of both
top_both <- rbind(
  top_avialan,
  top_deinonychosaurian
)

top_both$Label <- paste0(
  "Ch. ",
  top_both$Character
)

top_both[
  ,
  c(
    "Character",
    "Delta_lnL",
    "Region",
    "Description",
    "Label"
  )
]

top_both <- top_both[
  order(
    top_both$Delta_lnL,
    decreasing = TRUE
  ),
]


#Installing/loading the package ggplot2 for plotting
library(ggplot2)


#Plot the character data:
support_colours <- c(
  "Strong: avialan" = "#00BFC4",
  "Strong: deinonychosaurian" = "#F8766D",
  "Weakly discriminating" = "black"
)

character_plot <- ggplot(
  plot_data,
  aes(
    x = Character,
    y = Delta_lnL
  )
) +
  geom_hline(
    yintercept = 0,
    linewidth = 0.5
  ) +
  geom_hline(
    yintercept = c(-0.5, 0.5),
    linetype = "dashed",
    linewidth = 0.4
  ) +
  geom_segment(
    aes(
      xend = Character,
      y = 0,
      yend = Delta_lnL,
      colour = Plot_group
    ),
    linewidth = 0.25,
    alpha = 0.35
  ) +
  geom_point(
    aes(
      shape = Plot_group,
      colour = Plot_group
    ),
    size = 3,
    alpha = 0.85
  ) +
  scale_colour_manual(
    values = support_colours,
    breaks = c(
      "Strong: avialan",
      "Strong: deinonychosaurian",
      "Weakly discriminating"
    )
  ) +
  scale_y_continuous(
    expand = expansion(
      mult = c(0.05, 0.35)
    )
  ) +
  labs(
    x = "Character number",
    y = expression(
      Delta * lnL~"(avialan - deinonychosaurian)"
    ),
    colour = "Character support",
    shape = "Character support"
  ) +
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 13),
    
    legend.title = element_text(
      size = 13,
      face = "bold"
    ),
    legend.text = element_text(size = 12),
    
    legend.position = "inside",
    legend.position.inside = c(0.02, 0.98),
    legend.justification = c(0, 1),
    
    legend.background = element_rect(
      fill = "white",
      colour = "black",
      linewidth = 0.3
    )
  )


#Set a sensible anatomical order:
region_counts$Region <- factor(
  region_counts$Region,
  levels = region_order
)
#Set the hypothesis order:
region_counts$Hypothesis <- factor(
  region_counts$Hypothesis,
  levels = c(
    "Avialan",
    "Deinonychosaurian"
  )
)

#Create the grouped bar chart
library(ggplot2)
region_plot <- ggplot(
  region_counts,
  aes(
    x = Region,
    y = Strong_characters,
    fill = Hypothesis
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = Strong_characters),
    position = position_dodge(width = 0.8),
    vjust = -0.3,
    size = 4.5
  ) +
  scale_fill_manual(
    values = c(
      "Avialan" = "#00BFC4",
      "Deinonychosaurian" = "#F8766D"
    )
  ) +
  scale_y_continuous(
    breaks = 0:12,
    expand = expansion(
      mult = c(0, 0.10)
    )
  ) +
  labs(
    x = "Anatomical region",
    y = "Number of strongly discriminating characters",
    fill = "Favoured topology"
  ) +
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(size = 16),
    
    axis.text.y = element_text(size = 13),
    
    axis.text.x = element_text(
      size = 13,
      angle = 35,
      hjust = 1
    ),
    
    legend.title = element_text(
      size = 13,
      face = "bold"
    ),
    
    legend.text = element_text(size = 12),
    
    legend.position = "inside",
    legend.position.inside = c(0.02, 0.98),
    legend.justification = c(0, 1),
    
    legend.background = element_rect(
      fill = "white",
      colour = "black",
      linewidth = 0.3
    )
  )
#Combine the two plots:
install.packages("patchwork")
library(patchwork)

combined_plot <- (
  character_plot | region_plot
) +
  plot_layout(
    widths = c(2, 1)
  ) +
  plot_annotation(
    tag_levels = "A"
  )

ggsave(
  "results/day5_interpretation/character_support_combined.png",
  plot = combined_plot,
  width = 34,
  height = 17,
  units = "cm",
  dpi = 300
)


#Tree summary:
tree_summary <- data.frame(
  Analysis = c(
    "Unconstrained",
    "H1 avialan",
    "H2 deinonychosaurian"
  ),
  Best_seed = c(
    3823,
    4962,
    4962
  ),
  lnL = c(
    -7635.801202,
    -7636.294767,
    -7647.782820
  ),
  AU_p = c(
    1.000,
    0.581,
    0.250
  ),
  stringsAsFactors = FALSE
)

tree_summary$Delta_from_unconstrained <-
  max(tree_summary$lnL) -
  tree_summary$lnL

tree_summary <- tree_summary[
  ,
  c(
    "Analysis",
    "Best_seed",
    "lnL",
    "Delta_from_unconstrained",
    "AU_p"
  )
]

names(tree_summary) <- c(
  "Analysis",
  "Best seed",
  "lnL",
  "ΔlnL from unconstrained",
  "AU-p"
)


#Difference H1 and H2:
H1_vs_H2_Delta <- (
  tree_summary$lnL[
    tree_summary$Analysis == "H1 avialan"
  ] -
    tree_summary$lnL[
      tree_summary$Analysis == "H2 deinonychosaurian"
    ]
)


#Save the final dataset:
write.csv(
  plot_data_final,
  "results/day5_interpretation/character_support_plot_data.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
plot_data_final <- read.csv(
  "results/day5_interpretation/character_support_plot_data.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE
)


#Calculating the important character statistics:
strong_final <- abs(plot_data_final$Delta_lnL) > 0.5

strong_net <- sum(
  plot_data_final$Delta_lnL[strong_final]
)

weak_net <- sum(
  plot_data_final$Delta_lnL[!strong_final]
)

total_net <- sum(
  plot_data_final$Delta_lnL
)



#Make a complete summary tree:
character_summary <- data.frame(
  Metric = c(
    "Total characters",
    "Strong characters",
    "Strong characters favouring H1",
    "Strong characters favouring H2",
    "Mean Delta_lnL",
    "Median Delta_lnL",
    "Minimum Delta_lnL",
    "Maximum Delta_lnL",
    "Net Delta_lnL from strong characters",
    "Net Delta_lnL from weak characters",
    "Total Delta_lnL",
    "Top ten H1 contribution",
    "Top ten H2 contribution",
    "Net contribution of top twenty"
  ),
  Value = c(
    nrow(plot_data_final),
    sum(strong_final),
    sum(plot_data_final$Delta_lnL > 0.5),
    sum(plot_data_final$Delta_lnL < -0.5),
    mean(plot_data_final$Delta_lnL),
    median(plot_data_final$Delta_lnL),
    min(plot_data_final$Delta_lnL),
    max(plot_data_final$Delta_lnL),
    strong_net,
    weak_net,
    total_net,
    33.0301,
    -30.4420,
    2.5881
  ),
  stringsAsFactors = FALSE
)


character_summary_print <- character_summary

character_summary_print$Value <- round(
  character_summary_print$Value,
  4
)

character_summary_print

#Making tree_summary table
install.packages("gt")
install.packages("webshot2")
library(gt)
library(webshot2)

# plot/create table with desired style 
summary_tree_table_gt <- tree_summary1 |>
  gt() |>
  
  tab_header(
    title = md("**Maximum-likelihood and topology-test results**")
  ) |>
  
  tab_options(
    table.width = px(900),
    data_row.padding = px(8),
    table.font.size = px(22),
    heading.title.font.size = px(22)
  ) |>
  
  cols_label(
    Analysis = "Topology",
    Best_seed = md("Best<br>seed"),
    lnL = md("Log-likelihood<br>(lnL)"),
    Delta_from_unconstrained = md("ΔlnL from<br>unconstrained"),
    AU_p = md("AU-test<br>p-value")
  ) |>
  
  fmt_number(
    columns = lnL,
    decimals = 3
  ) |>
  
  fmt_number(
    columns = Delta_from_unconstrained,
    decimals = 3
  ) |>
  
  fmt_number(
    columns = AU_p,
    decimals = 3
  ) |>
  
  cols_align(
    align = "left",
    columns = Analysis
  ) |>
  
  cols_align(
    align = "center",
    columns = c(
      Best_seed,
      lnL,
      Delta_from_unconstrained,
      AU_p
    )
  ) |>
  
  cols_width(
    Analysis ~ px(240),
    Best_seed ~ px(110),
    lnL ~ px(170),
    Delta_from_unconstrained ~ px(190),
    AU_p ~ px(130)
  ) |>
  
  tab_style(
    style = list(
      cell_fill(color = "grey80"),
      cell_borders(
        sides = "all",
        color = "black",
        weight = px(1)
      ),
      cell_text(weight = "bold")
    ),
    locations = cells_column_labels()
  ) |>
  
  tab_style(
    style = cell_fill(color = "grey92"),
    locations = cells_body(
      columns = Analysis
    )
  ) |>
  
  tab_style(
    style = cell_borders(
      sides = "all",
      color = "black",
      weight = px(1)
    ),
    locations = cells_body()
  )

gtsave(
  summary_tree_table_gt,
  filename = "results/tree_summary_table.png",
  vwidth = 1400,
  vheight = 900
)
