
library(tidyverse)
library(patchwork)
library(fixest)
library(ggeffects)


rawsops %>% 
  select(matches("^qrp\\w*"), -qrplang) %>% 
  sjlabelled::label_to_colnames(1:8) %>% 
  rename_all(~str_remove(., "QRP: ")) %>% 
  pivot_longer(1:8) %>%
  mutate(
    name = str_remove(name, ".* - "),
    name = str_replace(name, "without ethical", "without required ethical"),
    name = str_to_sentence(name)
  ) %>% 
  drop_na() %>% 
  group_by(name, value) %>% count()  %>% 
  group_by(name) %>% mutate(p = n/sum(n)) %>% 
  group_by(name, value) %>% mutate(p = if(value > 2) p else p*-1) %>% 
  ungroup() %>%
  mutate(name = str_replace(name, "(?<=.{18,20} )", "\n")) %>%
  mutate(name = str_replace(name, " contradict your theories", "\ncontradict your theories")) %>%
  mutate(name = str_replace(name, " \n", "\n")) %>%
  
  ggplot() +
  geom_col(
    data = . %>% 
      filter(p>0) %>% 
      as_factor() %>% 
      mutate(
        name = fct_reorder(name, p*-1, sum),
        value = factor(value, c("Often", "Sometimes", "Rarely"))
      ),
    aes(y = name, x = p, fill = value)
  ) + 
  
  geom_col(
    data = . %>% 
      filter(p<0) %>% 
      as_factor() %>% 
      mutate(
        value = str_remove(value, " in my case"),
        name = fct_reorder(name, p, sum),
        value = factor(value, c("Never", "Does not apply"))
      ),
    aes(y = name, x = p, fill = value),
    position = position_dodge()
  ) + 
  
  geom_vline(xintercept = 0) +
  
  geom_text(
    data = . %>% 
      filter(p>.0) %>% 
      group_by(name) %>%  
      summarise(p = sum(p), .groups = "drop") %>% 
      filter(p>.05) %>% 
      as_factor(),
    aes(y = name, x = p, label = paste0(round(p*100, 0), "%")),
    hjust = -.2,
    size = 3,
    color = "black"
  ) +
  geom_text(
    data = . %>% filter(p<0) %>% 
      group_by(name) %>%  
      as_factor(),
    aes(y = name, x = p, label = paste0(round(p*-100, 0), "%"), group = value),
    hjust = 1.3,
    size = 3,
    position = position_dodge(-.9),
    color = "black"
  ) +
  
  scale_y_discrete(limits=rev) +
  
  xlim(-1, 1) +
  
  scale_fill_manual(
    breaks = rev(c("Often", "Sometimes", "Rarely", "Never", "Does not apply")), 
    values = c("gray60", "#003d73", "#ff5d05", "#b92b1f", "#6e031a")
  ) +
  
  jtools::theme_nice(legend.pos = "bottomright") +
  xlab("") +
  ylab("") +
  
  theme(
    axis.text.y = element_text(hjust = 0),
    axis.text.x = element_blank(),
    legend.title = element_blank(),
    legend.text = element_text(size=7),
    legend.key.size = unit(.5,"cm"),
    panel.grid.major = element_blank(),
    plot.title = element_text(hjust = 0.5)
  )
  
  
ggsave("./plots/p1.png", width = 16, height = 9, units = "cm")


