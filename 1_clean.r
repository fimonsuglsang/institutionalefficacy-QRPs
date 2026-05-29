
library(tidyverse)

#download .dta data from here: https://osf.io/xb9rk/files/osfstorage

haven::read_stata("./data/SOPs4RI_UESSEX_WP6_openaccessdataset20220927.dta") -> rawsops

rawsops %>% 
  mutate(across(effwkenv:effpubcom, ~case_when(. == 1 ~ 1, . == 2 ~ 0))) %>% 
  #main vars
  transmute(
    across(qrpcite:qrpethapp, ~case_when(. > 1 ~ .-2)),
    conforg = (conforg*-1+5)/4,
    eff = rowMeans(select(., effwkenv:effpubcom), na.rm = T),
    awr = rowMeans(select(., awrwkenv:awrpubcom), na.rm = T),
    #controls
    country = as_factor(country) %>% na_if("Seen, not answered") %>% as.character(), 
    fieldgrp = as_factor(fieldgrp) %>% na_if("Seen, not answered") %>% as.character(), 
    stage = as_factor(stage) %>% na_if("Seen, not answered") %>% as.character(),
    gender = as_factor(sex) %>% na_if("Seen, not answered") %>% as.character(),
    #RI perceptions
    riatt = (boxtck+(improve*-1+6))-1,
    riself = as_factor(confself) %>% na_if("Seen, not answered") %>% na_if("Not at all confident") %>% as.character(),
    responsibility = as_factor(responsibility) %>% na_if("Seen, not answered") %>% as.character()
  ) -> sops

#count qrp variable
rawsops %>% 
  mutate(across(qrpcite:qrpethapp, ~case_when(. <= 2 ~ 0,. >= 3 ~ 1))) %>% 
  transmute(qrp_count = rowSums(select(., qrpcite:qrpethapp))) %>% 
  bind_cols(sops) -> sops

#IRT qrp variable
rawsops %>% 
  select(matches("^qrp"), -qrplang) %>% 
  mutate(across(qrpcite:qrpethapp, ~case_when(. > 1 ~ .-2))) %>% 
  mirt::mirt(itemtype = "graded") %>% 
  mirt::fscores() %>% 
  as_tibble() %>% 
  transmute(qrp_irt = (F1-mean(F1, na.rm = T))/sd(F1, na.rm = T)) %>% 
  bind_cols(sops) -> sops

#additive QRP variable
rawsops %>% 
  mutate(across(qrpcite:qrpethapp, ~case_when(. > 1 ~ .-2))) %>% 
  rowwise() %>% 
  transmute(
    qrp_add = mean(c(qrpcite, qrpreview, qrpreport, qrpcred, qrpcnfint, qrpauthsp, qrpsupvn, qrpethapp), na.rm = T)
  ) %>% 
  ungroup() %>% 
  mutate(qrp_add = (qrp_add-mean(qrp_add, na.rm = T))/sd(qrp_add, na.rm = T)) %>% 
  bind_cols(sops) -> sops
