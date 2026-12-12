library(readxl)
library(readr)
library(dplyr)
library(tidyverse)


RX <- read_csv("RX_updated.csv")

RX_DDD <- read_xlsx("RXlist_ATC-DDD.xlsx")

RX_DDD<- RX_DDD %>%
  pivot_longer(
    cols = 3:last_col(),
    names_to = ".value",
    names_pattern = "^(DDD|U|Adm).*"
  ) %>%
  mutate(across(c(DDD, U, Adm), ~ na_if(as.character(.x), "")),
         DDD_mg = as.numeric(DDD)*1000) %>%
  arrange(usc_lvl3_desc, unifm_prod_nm)

RX_DDD_clean <- RX_DDD %>%
  filter(!is.na(DDD),
         Adm=="O")

RX_DDD_comb<- RX%>%
  select(1:12) %>%
  left_join(select(RX_DDD_clean, unifm_prod_nm, DDD_mg),
              by = "unifm_prod_nm")

RX_DDD_comb<- RX_DDD_comb %>%
  mutate(totalDDD = round(rx_dosage_amt*days_supply_cnt/DDD_mg, 2))


RX_DDD_comb<- RX_DDD_comb %>%
  mutate(above_DDD = case_when(
    is.na(DDD_mg) ~ NA_character_,
    is.na(rx_dosage_amt) ~ NA_character_,
    rx_dosage_amt > DDD_mg ~ "T",
    TRUE ~ "F"
  ))

RX_DDD_comb_export<-RX_DDD_comb|>
  select(-c(pat_age_nbr, dosage_form_nm, pri_spcl_desc,provider_st_cd))
write_csv(RX_DDD_comb_export, "RX_DDD_comb_export.csv")


summary_DDD <-RX_DDD_comb %>%
  summarise(count = n(),
            .by = c(usc_lvl3_desc, unifm_prod_nm, above_DDD))

summary_DDD<- summary_DDD %>%
  pivot_wider(names_from = above_DDD,
              values_from = count)

summary_DDD<- summary_DDD %>%
  mutate(T=replace_na(T,0),
         F=replace_na(F,0))


summary_DDD<- summary_DDD|>
  mutate(sum=T+F,
        perc_T=T/sum *100) %>%
  arrange(desc(perc_T))

writexl::write_xlsx(summary_DDD, "summary_DDD.xlsx")
writexl::write_xlsx(RX_DDD_clean, "RX_DDD_clean.xlsx")

##############
library(ggplot2)
library(ggrepel)

summary_DDD %>%
  filter(T>0,
         sum >100) %>%
  pivot_longer(cols=c("F","T"),
               names_to="above_DDD",
               values_to = "count")  %>%
  filter(usc_lvl3_desc=="B-LACTAM, INCREASED ACTIVITY") %>%
  ggplot(aes(x=unifm_prod_nm, y=count, fill=above_DDD))+ 
  geom_col(position = "stack")+
  geom_label_repel(
    aes(label = count),
    position = position_stack(vjust = 0.5),
    size = 2.5,
    show.legend = FALSE
  ) +
  coord_flip()+
  labs(
    x="Antibiotics",
    y="#Prescriptions",
    fill="Above DDD?",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="B-LACTAM, INCREASED ACTIVITY"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 5)
  )

summary_DDD %>%
  filter(T>0,
         sum >100) %>%
  pivot_longer(cols=c("F","T"),
               names_to="above_DDD",
               values_to = "count")  %>%
  filter(usc_lvl3_desc=="ANTNFCT, BROAD/MEDIUM SPECTRUM") %>%
  ggplot(aes(x=unifm_prod_nm, y=count, fill=above_DDD))+ 
  geom_col(position = "stack")+
  geom_label_repel(
    aes(label = count),
    position = position_stack(vjust = 0.5),
    size = 2.5,
    show.legend = FALSE
  ) +
  coord_flip()+
  facet_wrap(~usc_lvl3_desc)+
  labs(
    x="Antibiotics",
    y="#Prescriptions",
    fill="Above DDD?",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="ANTNFCT, BROAD/MEDIUM SPECTRUM"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 5)
  )


summary_DDD %>%
  filter(T>0,
         sum >100) %>%
  pivot_longer(cols=c("F","T"),
               names_to="above_DDD",
               values_to = "count")  %>%
  filter(usc_lvl3_desc=="SULFONAMIDES & TRIMETHOPRIM") %>%
  ggplot(aes(x=unifm_prod_nm, y=count, fill=above_DDD))+ 
  geom_col(position = "stack")+
  geom_label_repel(
    aes(label = count),
    position = position_stack(vjust = 0.5),
    size = 2.5,
    show.legend = FALSE
  ) +
  coord_flip()+
  facet_wrap(~usc_lvl3_desc)+
  labs(
    x="Antibiotics",
    y="#Prescriptions",
    fill="Above DDD?",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="SULFONAMIDES & TRIMETHOPRIM"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 5)
  )


##########

RX_DDD_comb%>%
  filter(unifm_prod_nm=="AMOXICILLIN & POT CLAVULANATE")%>%
  ggplot(aes(x=above_DDD, fill=age_cat))+ #or fill by pri_spcl_desc
    geom_bar(position = "stack")+
   labs(
    x="Above DDD?",
    y="#Prescriptions",
    fill="Age Group",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="AMOXICILLIN & POT CLAVULANATE"
  )+
    theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 5)
  )

RX_DDD_comb%>%
  filter(unifm_prod_nm=="AMOXICILLIN & POT CLAVULANATE")%>%
  add_count(pri_spcl_desc, name = "specialty_n") %>%
  mutate(
    specialty = if_else(
      specialty_n >= 100,
      pri_spcl_desc,
      "Other"
    )
  ) %>%
  ggplot(aes(x=above_DDD, fill=specialty))+ 
  geom_bar(position = "stack")+
  labs(
    x="Above DDD?",
    y="#Prescriptions",
    fill="Specialty",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="AMOXICILLIN & POT CLAVULANATE"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 5)
  )



###


RX_DDD_comb%>%
  filter(unifm_prod_nm=="CLARITHROMYCIN")%>%
  ggplot(aes(x=above_DDD, fill=age_cat))+ #or fill by pri_spcl_desc
  geom_bar(position = "stack")+
  labs(
    x="Above DDD?",
    y="#Prescriptions",
    fill="Age Group",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="CLARITHROMYCIN"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 6)
  )

RX_DDD_comb%>%
  filter(unifm_prod_nm=="CLARITHROMYCIN")%>%
  add_count(pri_spcl_desc, name = "specialty_n") %>%
  mutate(
    specialty = if_else(
      specialty_n >= 30,
      pri_spcl_desc,
      "Other"
    )
  ) %>%
  ggplot(aes(x=above_DDD, fill=specialty))+ 
  geom_bar(position = "stack")+
  labs(
    x="Above DDD?",
    y="#Prescriptions",
    fill="Specialty",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="CLARITHROMYCIN"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 5)
  )


###


RX_DDD_comb%>%
  filter(unifm_prod_nm=="AZITHROMYCIN")%>%
  ggplot(aes(x=above_DDD, fill=age_cat))+ #or fill by pri_spcl_desc
  geom_bar(position = "stack")+
  labs(
    x="Above DDD?",
    y="#Prescriptions",
    fill="Age Group",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="AZITHROMYCIN"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 6)
  )

RX_DDD_comb%>%
  filter(unifm_prod_nm=="AZITHROMYCIN")%>%
  add_count(pri_spcl_desc, name = "specialty_n") %>%
  mutate(
    specialty = if_else(
      specialty_n >= 100,
      pri_spcl_desc,
      "Other"
    )
  ) %>%
  ggplot(aes(x=above_DDD, fill=specialty))+ 
  geom_bar(position = "stack")+
  labs(
    x="Above DDD?",
    y="#Prescriptions",
    fill="Specialty",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="AZITHROMYCIN"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 5)
  )



###


RX_DDD_comb%>%
  filter(unifm_prod_nm=="AMOXICILLIN")%>%
  ggplot(aes(x=above_DDD, fill=age_cat))+ #or fill by pri_spcl_desc
  geom_bar(position = "stack")+
  labs(
    x="Above DDD?",
    y="#Prescriptions",
    fill="Age Group",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="AMOXICILLIN"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 6)
  )

RX_DDD_comb%>%
  filter(unifm_prod_nm=="AMOXICILLIN")%>%
  add_count(pri_spcl_desc, name = "specialty_n") %>%
  mutate(
    specialty = if_else(
      specialty_n >= 100,
      pri_spcl_desc,
      "Other"
    )
  ) %>%
  ggplot(aes(x=above_DDD, fill=specialty))+ 
  geom_bar(position = "stack")+
  labs(
    x="Above DDD?",
    y="#Prescriptions",
    fill="Specialty",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="AMOXICILLIN"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 5)
  )



###


RX_DDD_comb%>%
  filter(unifm_prod_nm %in% c("DOXYCYCLINE (MONOHYDRATE)", "DOXYCYCLINE (ROSACEA)", "DOXYCYCLINE CALCIUM", "DOXYCYCLINE HYCLATE"))%>%
  ggplot(aes(x=above_DDD, fill=age_cat))+ #or fill by pri_spcl_desc
  geom_bar(position = "stack")+
  labs(
    x="Above DDD?",
    y="#Prescriptions",
    fill="Age Group",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="DOXYCYCLINE"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 6)
  )

RX_DDD_comb%>%
  filter(unifm_prod_nm %in% c("DOXYCYCLINE (MONOHYDRATE)", "DOXYCYCLINE (ROSACEA)", "DOXYCYCLINE CALCIUM", "DOXYCYCLINE HYCLATE"))%>%
  add_count(pri_spcl_desc, name = "specialty_n") %>%
  mutate(
    specialty = if_else(
      specialty_n >= 100,
      pri_spcl_desc,
      "Other"
    )
  ) %>%
  ggplot(aes(x=above_DDD, fill=specialty))+ 
  geom_bar(position = "stack")+
  labs(
    x="Above DDD?",
    y="#Prescriptions",
    fill="Specialty",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="DOXYCYCLINE"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 5)
  )



###


RX_DDD_comb%>%
  filter(unifm_prod_nm == "SULFAMETHOXAZOLE-TRIMETHOPRIM")%>%
  ggplot(aes(x=above_DDD, fill=age_cat))+ #or fill by pri_spcl_desc
  geom_bar(position = "stack")+
  labs(
    x="Above DDD?",
    y="#Prescriptions",
    fill="Age Group",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="SULFAMETHOXAZOLE-TRIMETHOPRIM"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 6)
  )

RX_DDD_comb%>%
  filter(unifm_prod_nm == "SULFAMETHOXAZOLE-TRIMETHOPRIM")%>%
  add_count(pri_spcl_desc, name = "specialty_n") %>%
  mutate(
    specialty = if_else(
      specialty_n >= 100,
      pri_spcl_desc,
      "Other"
    )
  ) %>%
  ggplot(aes(x=above_DDD, fill=specialty))+ 
  geom_bar(position = "stack")+
  labs(
    x="Above DDD?",
    y="#Prescriptions",
    fill="Specialty",
    title="Distribution of Daily Dosages Relative to WHO DDD",
    subtitle="SULFAMETHOXAZOLE-TRIMETHOPRIM"
  )+
  theme(
    legend.key.size = unit(0.3, "cm"),
    legend.text = element_text(size = 5)
  )
