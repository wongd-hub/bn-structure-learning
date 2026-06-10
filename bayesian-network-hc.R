library(dplyr)
library(stringr)
library(RKaggle)
library(bnlearn)
library(ggplot2)
library(ggdag)
library(dagitty)
library(ggraph)

plot_dim <- list(width = 1684, height = 1684 * 9/16)

sysfonts::font_add_google('Space Grotesk', "space_grotesk")

showtext::showtext_auto()

# Data ingest ----

diabetes <- RKaggle::get_dataset('uciml/pima-indians-diabetes-database')

glimpse(diabetes)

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



as.character(diabetes_hc_w_blacklist)

dag <- dagitty(paste0("dag {", 
  paste(apply(arcs(diabetes_hc_w_blacklist), 1, function(x) paste(x[1], "->", x[2])), collapse = "; "),
"}"))

ggdag(dag) +
  theme_dag() +
  theme(text = element_text(family = "space_grotesk"))

bn_to_dagify <- function(bn) {
  
  arc_df <- as.data.frame(arcs(bn))
  
  # Group parents by child
  formulas <- arc_df %>%
    group_by(to) %>%
    summarise(parents = paste(from, collapse = " + ")) %>%
    mutate(formula_str = paste0(to, " ~ ", parents))
  
  # Also add any root nodes (no parents) as isolates
  all_nodes  <- nodes(bn)
  root_nodes <- setdiff(all_nodes, arc_df$to)
  
  formula_strings <- c(
    formulas$formula_str#,
    # root_nodes  # dagify accepts bare node names for roots
  )
  
  # Build the dagify call
  do.call(dagify, lapply(formula_strings, as.formula))
  
}
dag0 <- bn_to_dagify(diabetes_hc)
dag    <- bn_to_dagify(diabetes_hc_w_blacklist)



# override_coords <- function(dagitty, overrides) {
  
#   dagitty %>% 
#     # Replace FROM nodes
#     left_join(coord_overrides, by = join_by(name), suffix = c('', '_new')) %>% 
#     mutate(
#         across(c(x, y), ~coalesce(get(paste0(cur_column(), "_new")), .x))
#     ) %>% 
#     select(-x_new, -y_new) %>% 
#     # Replace TO nodes
#     left_join(
#         coord_overrides %>% 
#           rename(xend = x, yend = y), 
#         by = join_by(to == name), 
#         suffix = c('', '_new')
#     ) %>% 
#     mutate(
#         across(c(xend, yend), ~coalesce(get(paste0(cur_column(), "_new")), .x))
#     ) %>% 
#     select(-xend_new, -yend_new)
  
# }


# coord_overrides <- tribble(
#     ~name, ~x, ~y,
#     'Outcome', 1, -1,
# )

# set.seed(5)
# dag %>%
#   tidy_dagitty() %>%
# #   override_coords(coord_overrides) %>% 
#   ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
#   geom_dag_edges_diagonal(edge_colour = "#888888") +
#   geom_dag_point(colour = "#888888") +
#   geom_dag_text(colour = "orange", family = "space_grotesk", size = 3) +
#   theme_dag() +
#   labs(
#     title = 'Hello world'
#   )

tg <- tidygraph::as_tbl_graph(dag)

node_positions <- tribble(
  ~name,                       ~x,  ~y,
  "Age",                        1,   4,
  "DiabetesPedigreeFunction",   3,   4,
  "Pregnancies",                0,   3,
  "Glucose",                    2,   3,
  "BMI",                        3,   2,
  "BloodPressure",              1,   1,
  "Insulin",                    0,   1,
  "SkinThickness",              3,   1,
  "Outcome",                    2,   0
) %>% 
  mutate(
    across(c(x, y), ~ .x * 0.3)
  )

layout <- create_layout(tg, layout = "manual",
  x = node_positions$x[match(tg %>% pull(name), node_positions$name)],
  y = node_positions$y[match(tg %>% pull(name), node_positions$name)]
)

ggraph(layout) +
    geom_edge_diagonal(
        arrow = arrow(length = unit(2, "mm")), 
        end_cap = circle(12, "mm"),
        colour = "#888888"
    ) +
    geom_node_point(size = 30) +
    geom_node_text(
        aes(label = name), 
        colour = "orange", 
        family = "space_grotesk", 
        size = 3
    ) +
    theme_graph() +
    coord_cartesian(
        xlim = c(-0.2, 1.3),
        ylim = c(-0.1, 1.3)
    )


tg0 <- tidygraph::as_tbl_graph(dag0)

layout0 <- create_layout(tg0, layout = "manual",
  x = node_positions$x[match(tg0 %>% pull(name), node_positions$name)],
  y = node_positions$y[match(tg0 %>% pull(name), node_positions$name)]
)

ggraph(layout0) +
    geom_edge_diagonal(
        arrow = arrow(length = unit(2, "mm")), 
        end_cap = circle(12, "mm"),
        colour = "#888888"
    ) +
    geom_node_point(size = 30) +
    geom_node_text(
        aes(label = name), 
        colour = "orange", 
        family = "space_grotesk", 
        size = 3
    ) +
    theme_graph() +
    coord_cartesian(
        xlim = c(-0.2, 1.3),
        ylim = c(-0.1, 1.3)
    ) +
    labs(
        title = 'Learned Bayesian Network before blacklisting'
    )
