library(dplyr)
library(stringr)
library(RKaggle)
library(bnlearn)
library(ggplot2)
library(ggdag)
library(dagitty)
library(ggraph)

plot_dim <- list(width = 1684, height = 1684 * 9/16)
dir.create('plots')

sysfonts::font_add_google('Space Grotesk', "space_grotesk")

showtext::showtext_auto()

palette <- list(
    'teal' = '#14b8a6',
    'pink' = '#ec4899',
    'grey' = '#888888'
)

# Data ingest ----

diabetes <- RKaggle::get_dataset('uciml/pima-indians-diabetes-database')

glimpse(diabetes)


# Modelling ----

diabetes_hc <- bnlearn::hc(diabetes)
plot(diabetes_hc)

blacklist <- tribble(
    ~from,           ~to,
    # Pregancies, Age, and Diabetes Pedigree Function are exogenous variables,
    # they wouldn't be caused by any of the other variables in the dataset
    "Glucose",       "Pregnancies",
    "Glucose",       "Age",
    "Glucose",       "DiabetesPedigreeFunction",
    "BloodPressure", "Pregnancies",
    "BloodPressure", "Age",
    "BloodPressure", "DiabetesPedigreeFunction",
    "SkinThickness", "Pregnancies",
    "SkinThickness", "Age",
    "SkinThickness", "DiabetesPedigreeFunction",
    "Insulin",       "Pregnancies",
    "Insulin",       "Age",
    "Insulin",       "DiabetesPedigreeFunction",
    "BMI",           "Pregnancies",
    "BMI",           "Age",
    "BMI",           "DiabetesPedigreeFunction",
    "Pregnancies",   "Age",
    # Outcome should not cause anything
    "Outcome",       "Pregnancies",
    "Outcome",       "Glucose",
    "Outcome",       "BloodPressure",
    "Outcome",       "SkinThickness",
    "Outcome",       "Insulin",
    "Outcome",       "BMI",
    "Outcome",       "DiabetesPedigreeFunction",
    "Outcome",       "Age",
    # Other assumptions
    #  SkinThickness shouldn't cause BMI
    "SkinThickness", "BMI"
)

diabetes_hc_w_blacklist <- hc(diabetes, blacklist = as.matrix(blacklist))
plot(diabetes_hc_w_blacklist)


# Graphing ----

# Convert bnlearn object to tidygraph
tg <- bnlearn::arcs(diabetes_hc) %>% 
  as.data.frame() %>% 
  tidygraph::as_tbl_graph(directed = TRUE)
tg_w_bl <- bnlearn::arcs(diabetes_hc_w_blacklist) %>% 
  as.data.frame() %>% 
  tidygraph::as_tbl_graph(directed = TRUE)

# Control node positions on the x, y coordinate plane
node_positions <- tribble(
  ~name,                       ~x,  ~y,
  "Age",                        1,   4,
  "DiabetesPedigreeFunction",   3,   4,
  "Pregnancies",                0,   3,
  "Glucose",                    2,   3,
  "BMI",                        3,   2.3,
  "BloodPressure",              1,   1,
  "Insulin",                    0,   1,
  "SkinThickness",              3,   1,
  "Outcome",                    2,   0
)

# Extra stuff to get the sus relationships in a different colour
tg_annotated <- tg %>%
  activate(edges) %>%
  mutate(
    blacklisted = ifelse(
        paste(.N()$name[from], .N()$name[to]) %in% 
          paste(blacklist$from, blacklist$to),
        'Sus',
        'OK'
    )
  )

layout <- tg_annotated %>%
  activate(nodes) %>%
  # If you don't want coloured edges all you really need is this part...
  left_join(node_positions, by = "name") %>%
  create_layout(layout = "manual", x = .$x, y = .$y) %>%
  # Split this variable name onto multiple lines
  mutate(name = ifelse(name != 'DiabetesPedigreeFunction', name, 'Diabetes\nPedigree\nFunction'))

# Use ggpraph to plot the graph, mapping aesthetics to edges, etc
ggraph(layout) +
    geom_edge_diagonal(
        aes(colour = blacklisted),
        arrow = arrow(length = unit(2, "mm"), type = 'closed'), 
        end_cap = circle(12, "mm")
    ) +
    geom_node_point(size = 30, colour = 'grey20') +
    geom_node_text(
        aes(label = name), 
        colour = palette$teal, 
        family = "space_grotesk", 
        size = 3,
        fontface = "bold"
    ) +
    scale_edge_colour_manual(values = c("Sus" = palette$pink, "OK" = palette$grey)) +
    theme_graph() +
    theme(
        plot.title      = element_text(hjust = 0.5, family = "space_grotesk"), 
        plot.subtitle   = element_text(hjust = 0.5, family = "space_grotesk"), 
        legend.position = 'bottom'
    ) +
    coord_cartesian(
        xlim = c(-0.67, 4.33),
        ylim = c(-0.33, 4.33)
    ) +
    labs(
        title       = 'Learned Bayesian Network before blacklisting',
        subtitle    = 'Pima Indians dataset',
        edge_colour = element_blank()
    )

ggsave(
  file.path('plots', "bn-before-bl.jpg"),
  device = 'jpg',
  width = plot_dim$width,
  height = plot_dim$height * 1.8,
  units = 'px',
  dpi = 250
)

# layout_w_bl <- tg_w_bl %>%
#   left_join(node_positions, by = "name") %>%
#   create_layout(layout = "manual", x = .$x, y = .$y)

# ggraph(layout_w_bl) +
#     geom_edge_diagonal(
#         arrow = arrow(length = unit(2, "mm"), type = 'closed'), 
#         end_cap = circle(12, "mm"),
#         colour = palette$grey
#     ) +
#     geom_node_point(size = 30, colour = 'grey20') +
#     geom_node_text(
#         aes(label = name), 
#         colour = palette$teal, 
#         family = "space_grotesk", 
#         size = 3,
#         fontface = "bold"
#     ) +
#     theme_graph() +
#     theme(
#         plot.title = element_text(hjust = 0.5, family = "space_grotesk"), 
#         plot.subtitle = element_text(hjust = 0.5, family = "space_grotesk")
#     ) +
#     coord_cartesian(
#         xlim = c(-0.67, 4.33),
#         ylim = c(-0.33, 4.33)
#     ) +
#     labs(
#         title = 'Learned Bayesian Network, with prior knowledge',
#         subtitle = 'Pima Indians dataset'
#     )

# Get arc strengths from bnlearn obj
arc_strengths <- arc.strength(diabetes_hc_w_blacklist, data = diabetes, criterion = "bic-g") %>%
  as_tibble()

# Annotate edges with strength before creating layout
tg_w_bl_annotated <- tg_w_bl %>%
  activate(edges) %>%
  mutate(
    strength = arc_strengths$strength[
      match(
        paste(.N()$name[from], .N()$name[to]),
        paste(arc_strengths$from, arc_strengths$to)
      )
    ]
  )

layout_w_bl <- tg_w_bl_annotated %>%
  activate(nodes) %>%
  left_join(node_positions, by = "name") %>%
  create_layout(layout = "manual", x = .$x, y = .$y) %>% 
  mutate(name = ifelse(name != 'DiabetesPedigreeFunction', name, 'Diabetes\nPedigree\nFunction'))

ggraph(layout_w_bl) +
    geom_edge_diagonal(
        aes(alpha = abs(strength)),
        arrow = arrow(length = unit(2, "mm"), type = 'closed'), 
        end_cap = circle(12, "mm"),
    ) +
    geom_node_point(size = 30, colour = 'grey20') +
    geom_node_text(
        aes(label = name), 
        colour = palette$teal, 
        family = "space_grotesk", 
        size = 3,
        fontface = "bold"
    ) +
    scale_edge_alpha(range = c(0.2, 1), guide = "none") +
    theme_graph() +
    theme(
        plot.title      = element_text(hjust = 0.5, family = "space_grotesk"), 
        plot.subtitle   = element_text(hjust = 0.5, family = "space_grotesk"),
        plot.caption    = element_text(hjust = 0.5, family = "space_grotesk"),
        legend.position = 'none'
    ) +
    coord_cartesian(
        xlim = c(-0.67, 4.33),
        ylim = c(-0.33, 4.33)
    ) +
    labs(
        title    = 'Learned Bayesian Network, with prior knowledge',
        subtitle = 'Pima Indians dataset',
        caption  = 'Edge transparency reflects relationship strength,\nmeasured by BIC score contribution.'
    )

ggsave(
  file.path('plots', "bn-after-bl.jpg"),
  device = 'jpg',
  width = plot_dim$width,
  height = plot_dim$height * 1.8,
  units = 'px',
  dpi = 250
)


# # Inference ----

# fitted <- bn.fit(diabetes_hc_w_blacklist, data = diabetes)
# cpquery(fitted, event = (Outcome >= 0.5), evidence = (Glucose > 140), n = 1e6)
# #> [1] 0.6082396

# diabetes %>% 
#   group_by(Outcome) %>% 
#   tally() %>% 
#   mutate(prob = n / sum(n))
