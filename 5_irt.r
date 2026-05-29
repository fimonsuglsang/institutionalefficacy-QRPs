
preds_irt <- list()


for(var in c("awr", "eff", "conforg")){
  feols(data = sops, qrp_irt ~ fieldgrp+stage+gender+conforg+eff+awr | country) %>% 
    ggpredict(terms = c(glue::glue("{var} [0,1]"), "country [USA]")) %>% 
    tibble() %>% 
    mutate(f = glue::glue({var}), name = "Model 1") -> preds_irt[[length(preds_irt)+1]]
  
  feols(data = sops, qrp_irt ~ fieldgrp+stage+gender+conforg+eff+awr+riatt | country) %>% 
    ggpredict(terms = c(glue::glue("{var} [0,1]"), "country [USA]")) %>% 
    tibble() %>% 
    mutate(f = glue::glue({var}), name = "Model 2 (+ RI perceptions)") -> preds_irt[[length(preds_irt)+1]]
  
  feols(data = sops, qrp_irt ~ fieldgrp+stage+gender+conforg+eff+awr+riatt+responsibility | country) %>% 
    ggpredict(terms = c(glue::glue("{var} [0,1]"), "country [USA]")) %>% 
    tibble() %>% 
    mutate(f = glue::glue({var}), name = "Model 3 (+ RI oversight)") -> preds_irt[[length(preds_irt)+1]]
  
  feols(data = sops, qrp_irt ~ fieldgrp+stage+gender+conforg+eff+awr+riatt+responsibility+riself | country) %>% 
    ggpredict(terms = c(glue::glue("{var} [0,1]"), "country [USA]")) %>% 
    tibble() %>% 
    mutate(f = glue::glue({var}), name = "Model 4 (+ RI self confidence)") -> preds_irt[[length(preds_irt)+1]]
}

bind_rows(preds_irt) %>% 
  mutate(
    name = fct_inorder(name),
    x = case_when(x == 0 ~ "Lowest level", x == 1 ~ "Highest level")
  ) -> preds_irt



# IRT approach (figure) --------------------------------------------------------

preds_irt %>% 
  mutate(
    f = case_when(
      f == "conforg" ~ "Confidence in\norganisation",
      f == "eff" ~ "Evaluation of\neffectiveness", 
      f == "awr" ~ "Awareness of\nRI Policies"
    ),
    f = fct_inorder(f)
  ) %>% 
  
  ggplot(aes(x = predicted, y = name)) +
  geom_line() +
  geom_point(aes(shape = x), color = "#003d73", fill = "white", size = 3) +
  
  xlim(-.3,.3) +
  ylab("") +
  xlab("Predicted QRP propensity") +
  
  facet_grid(f~.) +
  scale_y_discrete(limits=rev) +
  scale_shape_manual(values = c(16,21)) +
  jtools::theme_nice(legend.pos = "top") +
  theme(
    axis.text.y = element_text(hjust = 0),
    legend.title = element_blank(),
    panel.grid.major.y = element_blank()
  )

ggsave("./plots/p2_irt.png", width = 16, height = 12, units = "cm", dpi = 600)


# IRT approach, interactions (regressions) ------------------------------------------------------------

bind_rows(
  feols(data = sops, qrp_irt ~ fieldgrp+stage+gender+conforg+eff+awr*riatt | country) %>% 
    ggpredict(terms = c("awr [0,1]", "riatt [all]", "country [USA]")) %>% 
    tibble() %>%  mutate(f = "awr", i = "riatt"),
  feols(data = sops, qrp_irt ~ fieldgrp+stage+gender+conforg+eff*riatt+awr | country) %>% 
    ggpredict(terms = c("eff [0,1]", "riatt [all]", "country [USA]")) %>% 
    tibble() %>%  mutate(f = "eff", i = "riatt"),
  feols(data = sops, qrp_irt ~ fieldgrp+stage+gender+conforg*riatt+eff+awr | country) %>% 
    ggpredict(terms = c("conforg [0,1]", "riatt [all]", "country [USA]")) %>% 
    tibble() %>%  mutate(f = "conforg", i = "riatt"),
  
  
  feols(data = sops, qrp_irt ~ fieldgrp+stage+responsibility+conforg+eff+awr*responsibility | country) %>% 
    ggpredict(terms = c("awr [0,1]", "responsibility [all]")) %>% 
    tibble() %>%  mutate(f = "awr", i = "responsibility"),
  feols(data = sops, qrp_irt ~ fieldgrp+stage+gender+conforg+eff*responsibility+awr | country) %>% 
    ggpredict(terms = c("eff [0,1]", "responsibility [all]", "country [USA]")) %>% 
    tibble() %>%  mutate(f = "eff", i = "responsibility"),
  feols(data = sops, qrp_irt ~ fieldgrp+stage+gender+conforg*responsibility+eff+awr | country) %>% 
    ggpredict(terms = c("conforg [0,1]", "responsibility [all]", "country [USA]")) %>% 
    tibble() %>%  mutate(f = "conforg", i = "responsibility"),
  
  
  feols(data = sops, qrp_irt ~ fieldgrp+stage+gender+conforg+eff+awr*riself | country) %>% 
    ggpredict(terms = c("awr [0,1]", "riself [all]", "country [USA]")) %>% 
    tibble() %>%  mutate(f = "awr", i = "riself"),
  feols(data = sops, qrp_irt ~ fieldgrp+stage+gender+conforg+eff*riself+awr | country) %>% 
    ggpredict(terms = c("eff [0,1]", "riself [all]", "country [USA]")) %>% 
    tibble() %>%  mutate(f = "eff", i = "riself"),
  feols(data = sops, qrp_irt ~ fieldgrp+stage+gender+conforg*riself+eff+awr | country) %>% 
    ggpredict(terms = c("conforg [0,1]", "riself [all]", "country [USA]")) %>% 
    tibble() %>%  mutate(f = "conforg", i = "riself")
) %>% 
  
  mutate(
    group = fct_inorder(group),
    i = fct_inorder(i),
    x = case_when(x == 0 ~ "Lowest level", x == 1 ~ "Highest level")
  ) -> ints_irt



# IRT approach, interactions (figure) ------------------------------------------------------------

ints_irt %>% 
  mutate(
    group = str_remove(group, ".*standard "),
    group = str_remove(group, "from my.*"),
    group = str_replace(group, "1", "1) Most negative"),
    group = str_replace(group, "9", "9) Most positive"),
  ) %>% 
  mutate(
    f = case_when(
      f == "conforg" ~ "Confidence",
      f == "eff" ~ "Evaluation", 
      f == "awr" ~ "Awareness"
    ),
    i = case_when(
      i == "riatt" ~ "General attitude\ntowards RI",
      i == "responsibility" ~ "Responsibility\nperception", 
      i == "riself" ~ "Self-confidence\nregarding RI"
    ),
    f = fct_inorder(f)
  ) %>% 
  
  ggplot(aes(x = predicted, y = group)) +
  geom_line() +
  geom_point(aes(shape = x), color = "#003d73", fill = "white", size = 3) +
  
  ylab("") +
  xlab("Predicted QRP propensity") +
  
  facet_grid(i~f, scales = "free", space = "free_x") +
  scale_y_discrete(limits=rev) +
  scale_x_continuous(expand = c(0, .1), breaks = seq(-.5,1.5,.5)) +
  jtools::theme_nice(legend.pos = "top") +
  scale_shape_manual(values = c(16,21)) +
  
  theme(
    legend.title = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(hjust = 0),
    panel.spacing.x = unit(.5, "cm")
  )

ggsave("./plots/p345_irt.png", width = 16, height = 13.5, units = "cm", dpi = 600)

