
library(tidyverse)
library(fixest)
library(modelsummary)
library(patchwork)
library(ggeffects)



# descriptives ------------------------------------------------------------


modelsummary::datasummary_skim(sops %>% select(qrp_add, qrp_irt, qrp_count, awr, eff, conforg, riatt), output = "flextable") %>% 
  flextable::save_as_docx(path = "tables/desc_cont.docx")

modelsummary::datasummary_skim(sops %>% select(responsibility, riself, fieldgrp, stage, gender), type = "categorical", output = "flextable")  %>% 
  flextable::save_as_docx(path = "tables/desc_cat.docx")

modelsummary::datasummary_skim(sops %>% select(country), type = "categorical", output = "flextable")  %>% 
  flextable::save_as_docx(path = "tables/desc_country.docx")



# regressions -------------------------------------------------------------

modelsummary(
  list(
    "model 1" = feols(data = sops, qrp_add ~ awr+eff+conforg+fieldgrp+stage+gender | country),
    "model 2" = feols(data = sops, qrp_add ~ awr+eff+conforg+fieldgrp+stage+gender+riatt | country),
    "model 3" = feols(data = sops, qrp_add ~ awr+eff+conforg+fieldgrp+stage+gender+riatt+responsibility | country),
    "model 4" = feols(data = sops, qrp_add ~ awr+eff+conforg+fieldgrp+stage+gender+riatt+responsibility+riself | country)
  ),
  stars = T,
  output = "flextable"
) %>% 
  flextable::save_as_docx(path = "tables/t_1.docx")

modelsummary(
  list(
    "Aware" = feols(data = sops, qrp_add ~ fieldgrp+stage+gender+awr*riatt+eff+conforg | country),
    "Evaluation" = feols(data = sops, qrp_add ~ fieldgrp+stage+gender+awr+eff*riatt+conforg | country),
    "Confidence" = feols(data = sops, qrp_add ~ fieldgrp+stage+gender+awr+eff+conforg*riatt | country)
  ),
  stars = T,
  output = "flextable"
) %>% 
  flextable::save_as_docx(path = "tables/t_2.docx")

modelsummary(
  list(
    "Aware" = feols(data = sops, qrp_add ~ fieldgrp+stage+gender+awr*responsibility+eff+conforg | country),
    "Evaluation" = feols(data = sops, qrp_add ~ fieldgrp+stage+gender+awr+eff*responsibility+conforg | country),
    "Confidence" = feols(data = sops, qrp_add ~ fieldgrp+stage+gender+awr+eff+conforg*responsibility | country) 
  ),
  stars = T,
  output = "flextable"
) %>% 
  flextable::save_as_docx(path = "tables/t_3.docx")

modelsummary(
  list(
    "Aware" = feols(data = sops, qrp_add ~ fieldgrp+stage+gender+awr*riself+eff+conforg | country),
    "Evaluation" = feols(data = sops, qrp_add ~ fieldgrp+stage+gender+awr+eff*riself+conforg | country),
    "Confidence" = feols(data = sops, qrp_add ~ fieldgrp+stage+gender+awr+eff+conforg*riself | country)
  ),
  stars = T,
  output = "flextable"
) %>% 
  flextable::save_as_docx(path = "tables/t_4.docx")



# singlereggers -----------------------------------------------------------


library(ggeffects)
library(fixest)

single_regs <- tibble()

for(outc in c("qrpcite", "qrpreview", "qrpreport", "qrpcred", "qrpcnfint", "qrpauthsp", "qrpsupvn", "qrpethapp")){
  
  sops %>% rename(qrp = paste(outc)) %>% mutate(qrp = (qrp-mean(qrp, na.rm = T))/sd(qrp, na.rm = T)) -> sopstemp
  
  for(var in c("awr", "eff", "conforg")){
    feols(data = sopstemp, qrp ~ fieldgrp+stage+gender+conforg+eff+awr | country) %>% 
      broom::tidy() %>% 
      filter(term == "conforg" | term == "awr" | term == "eff") %>% 
      mutate(outc = paste(outc)) %>% 
      bind_rows(single_regs) -> single_regs
  }}

single_regs %>% 
  mutate(
    term = case_when(
      term == "conforg" ~ "Confidence in\norganisation",
      term == "eff" ~ "Evaluation of\neffectiveness", 
      term == "awr" ~ "Awareness of\nRI Policies"
    ),
    term = fct_relevel(term, "Awareness of\nRI Policies", "Evaluation of\neffectiveness", "Confidence in\norganisation"),
    outc = case_when(
      outc == "qrpcite" ~ "Citation", 
      outc == "qrpreview" ~ "Review", 
      outc == "qrpreport" ~ "Contraditions", 
      outc == "qrpcred" ~ "Credit", 
      outc == "qrpcnfint" ~ "Conflict of interest", 
      outc == "qrpauthsp" ~ "Authorship", 
      outc == "qrpsupvn" ~ "Supervision", 
      outc == "qrpethapp" ~ "Ethics"
    ),
    outc = fct_reorder(outc, estimate, mean)
  ) %>% 
  
  ggplot(aes(x = estimate, xmin = estimate-std.error*1.96, xmax = estimate+std.error*1.96, y = outc)) +
  geom_vline(xintercept = 0, linetype = "longdash") +
  geom_pointrange(color = "#003d73", fill = "white") +
  
  ylab("") +
  xlab("QRP admittance difference") +
  
  facet_grid(term~., space = "free", scale = "free") +
  scale_y_discrete(limits=rev) +
  scale_shape_manual(values = c(16,21)) +
  jtools::theme_nice(legend.pos = "top") +
  theme(
    axis.text.y = element_text(hjust = 1),
    legend.title = element_blank(),
    panel.grid.major.y = element_blank()
  )

ggsave("./plots/singleqrp.png", width = 16, height = 13.5, units = "cm", dpi = 600)



# self-confidence and QRPs ------------------------------------------------


modelsummary(
  list(
    "predicting qrps (OLS)" = feols(data = sops, qrp_add ~ riself+fieldgrp+stage+gender | country),
    "predicting awareness (OLS)" = feols(data = sops %>% mutate(awr = (awr-mean(awr, na.rm = T))/sd(awr, na.rm = T)), 
                                         awr ~ riself+fieldgrp+stage+gender | country),
    "predicting evaluation (OLS)" = feols(data = sops %>% mutate(eff = (eff-mean(eff, na.rm = T))/sd(eff, na.rm = T)), 
                                          eff ~ riself+fieldgrp+stage+gender | country),
    "predicting confidence (OLS)" = feols(data = sops %>% mutate(conforg = (conforg-mean(conforg, na.rm = T))/sd(conforg, na.rm = T)), 
                                          conforg ~ riself+fieldgrp+stage+gender | country)
  ),
  stars = T,
  output = "flextable") %>% 
  flextable::save_as_docx(path = "tables/t_5.docx")









