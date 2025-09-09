library(tidyverse)
library(stringr)

Mentor <- read.csv("Mentorship and its Influence on Medical Students' Choice of Cardiology as a Specialty..csv", header = T)

Mentor1 <- Mentor %>%
  select(-طابع.زمني)

Mentor2 <- Mentor1 %>%
  mutate_if(is.character, ~ na_if(.x, ""))

Mentor3 <- Mentor2 %>%
  mutate_if(is.character, ~ na_if(.x, "Not applicable"))

colnames(Mentor3) <- c(
  "sex",
  "year",
  "age",
  "ethn",
  "had_ment",
  "spec_intrst",
  "cardio_intrst",
  "considered_cardio",
  "ment_same_schl",
  "ment_find",
  "ment_spec",
  "ment_met_freq",
  "ment_rate",
  "ment_infl_carrer",
  "infl_ways",
  "rsrch_w_ment",
  "ment_had_infl_spec",
  "spec_infl_by_ment",
  "ment_encrg_cardio",
  "why_not_cardio",
  "spec_barrier",
  "ment_hlp_w_barrier",
  "ment_supprt",
  "ment_imprtnt",
  "ment_improve_suggest"
)

Mentor3 <- Mentor3 %>%
  mutate(
    sex = factor(sex),
    year = as.numeric(gsub("[^0-9]", "", year)),
    age = factor(age, levels = c("18 - 20", "21 - 23", "24 - 26", "27 - 29"), ordered = T),
    ethn = factor(ethn),
    had_ment = factor(had_ment),
    spec_intrst = factor(spec_intrst),
    cardio_intrst = factor(cardio_intrst),
    considered_cardio = factor(considered_cardio),
    ment_same_schl = factor(ment_same_schl),
    ment_find = factor(ment_find),
    ment_spec = factor(ment_spec),
    ment_met_freq = factor(ment_met_freq, levels = c("Weekly", "Monthly", "Every few months", "Once or twice a year", NA), ordered = T),
    ment_rate = factor(ment_rate, levels = c("Excellent", "Good", "Average", NA), ordered = T ),
    ment_infl_carrer = factor(ment_infl_carrer),
    infl_ways = infl_ways,
    rsrch_w_ment = factor(rsrch_w_ment),
    ment_had_infl_spec = factor(ment_had_infl_spec),
    spec_infl_by_ment = factor(spec_infl_by_ment),
    ment_encrg_cardio = factor(ment_encrg_cardio),
    why_not_cardio = why_not_cardio,
    spec_barrier = spec_barrier,
    ment_hlp_w_barrier= factor(ment_hlp_w_barrier),
    ment_supprt = factor(ment_supprt),
    ment_imprtnt = factor(ment_imprtnt, levels = c("Extremely important", "Very important", "Moderately important"), ordered = T),
    ment_improve_suggest = ment_improve_suggest
  )

Mentor3 <- Mentor3[, c(1:4, 6, 11, 18, 7, 8, 5, 9, 16, 17, 14, 23, 19, 22, 21, 20, 10, 15, 25, 12, 13, 24)] %>%
  mutate(RespondentID = row_number(), .before = sex)

#1st hypothesis test (assoc betw spec students is interested in Vs spec pursued by influence from mentor)
freqtbl_spec_intVSspec_infl_by_ment <- table(Mentor3$spec_intrst, Mentor3$spec_infl_by_ment)
fisher.test(freqtbl_spec_intVSspec_infl_by_ment)
#significant w/ p = 1.963735e-08 (fisher.test(freqtbl_spec_intVSspec_infl_by_ment)$p.value)

#2nd hypothesis test 
freqtbl_spec_infl_by_mentVSment_spec <- table(Mentor3$spec_infl_by_ment, Mentor3$ment_spec)
fisher.test(freqtbl_spec_infl_by_mentVSment_spec)
#significant w/ p = 0.001536 (fisher.test(freqtbl_spec_infl_by_mentVSment_spec)$p.value)

#3rd hypothesis test (assoc betw white / not Vs having mentorship)
  # or               (assoc betw ethn [any] Vs having mentorship)
MentWhite <- Mentor3 %>%
  select(ethn, had_ment) %>%
  mutate(WhiteOrNot = if_else(ethn == "White / Caucasian", "White", "Not White")) %>%
  select(-ethn)

freqtbl_whiteVShad_ment <- table(MentWhite$had_ment, MentWhite$WhiteOrNot)
fisher.test(freqtbl_whiteVShad_ment)
#not sig w/ p = 0.2285 (fisher.test(freqtbl_whiteVShad_ment)$p.value)

freqtbl_ethnVShad_ment <- table(Mentor3$ethn, Mentor3$had_ment)
fisher.test(freqtbl_ethnVShad_ment)
#not sig w/ p = 0.1083 (fisher.test(freqtbl_ethnVShad_ment)$p.value)

#4th hypothesis test (assoc betw sex Vs having mentorship)
freqtbl_sexVShad_ment <- table(Mentor3$sex, Mentor3$had_ment)
fisher.test(freqtbl_sexVShad_ment)
#not sig w/ p = 0.1444 (fisher.test(freqtbl_sexVShad_ment)$p.value)

#5th hypothesis test (assoc betw ethn VS cardio as spec intrst)
MentEthnCardio <- Mentor3 %>%
  select(ethn, spec_intrst) %>%
  mutate(CardioorNOT = if_else(spec_intrst == "Cardiology", "Cardio", "Not Cardio")) %>%
  select(ethn, CardioorNOT)

freqtbl_ethnVScardio <- table(MentEthnCardio$ethn, MentEthnCardio$CardioorNOT)

fisher.test(freqtbl_ethnVScardio)
#not sig w/ p = 0.09351 (fisher.test(freqtbl_ethnVScardio)$p.value)

#6th hypothesis test (assoc betw ment from same school VS ment way found)
fisher.test(table(Mentor3$ment_same_schl, Mentor3$ment_find))
#sig w/ p = 0.0231 (fisher.test(table(Mentor3$ment_same_schl, Mentor3$ment_find)))

#other NON SIG ALL:
fisher.test(table(Mentor3$ment_met_freq, Mentor3$ment_imprtnt))
fisher.test(table(Mentor3$ment_spec, Mentor3$ment_rate))
fisher.test(table(Mentor3$ment_spec, Mentor3$ment_met_freq))
fisher.test(table(Mentor3$ment_same_schl, Mentor3$ment_rate))
fisher.test(table(Mentor3$ment_met_freq, Mentor3$ment_rate))
table(Mentor3$ment_rate == "Excellent" | Mentor3$ment_rate == "Good",
      Mentor3$ment_met_freq == "Weekly" | Mentor3$ment_met_freq == "Monthly")
fisher.test(table(Mentor3$ment_met_freq, Mentor3$ment_hlp_w_barrier))
fisher.test(table(Mentor3$ment_met_freq, Mentor3$ment_supprt))
fisher.test(table(Mentor3$ment_met_freq, Mentor3$ment_same_schl))
fisher.test(table(Mentor3$sex, Mentor3$ment_hlp_w_barrier))
fisher.test(table(Mentor3$considered_cardio, Mentor3$spec_intrst== "Internal Medicine" 
                  | Mentor3$spec_intrst== "Cardiology"))


MentSchlVsSggst2 <- Mentor3 %>%
  select(ment_same_schl, ment_improve_suggest) %>%
  filter(!is.na(ment_same_schl), !is.na(ment_improve_suggest)) %>%
  mutate(ID = 1:length(ment_same_schl), .before = ment_same_schl) %>%
  separate_rows(ment_improve_suggest, sep = ";") %>%
  mutate(value = 1) %>%
  pivot_wider(id_cols = c(ID, ment_same_schl), names_from = ment_improve_suggest,
              values_from = value, values_fill = 0)


#just to know which cols to start seperating and pivoting
###!!!!more advanced manipulation WARNING WARNING WARNING!!!!###
mltpl_A_cols <- c("infl_ways", "why_not_cardio", "spec_barrier", "ment_imprtnt", "ment_improve_suggest")
####

#same = all NON sig tests but good practice to get tables for hypoth test when mutliple response col/var:

MentHlpVsBarrier <- Mentor3 %>%
  select(ment_hlp_w_barrier, spec_barrier) %>%
  filter(!is.na(ment_hlp_w_barrier), !is.na(spec_barrier)) %>%
  mutate(ID = 1:length(ment_hlp_w_barrier), .before = ment_hlp_w_barrier) %>%
  separate_rows(spec_barrier, sep = ";") %>%
  mutate(value = 1) %>%
  pivot_wider(id_cols = c(ID, ment_hlp_w_barrier), names_from = spec_barrier, values_from = value, values_fill = 0)

fisher.test(table(MentHlpVsBarrier$ment_hlp_w_barrier,
                  MentHlpVsBarrier$`Competitiveness of the field`))
fisher.test(table(MentHlpVsBarrier$ment_hlp_w_barrier,
                  MentHlpVsBarrier$`Work-life balance`))
fisher.test(table(MentHlpVsBarrier$ment_hlp_w_barrier,
                  MentHlpVsBarrier$`Financial considerations`))


MentSchlVsSggst <- Mentor3 %>%
  select(ment_same_schl, ment_improve_suggest) %>%
  filter(!is.na(ment_same_schl), !is.na(ment_improve_suggest)) %>%
  mutate(ID = 1:length(ment_same_schl), .before = ment_same_schl) %>%
  separate_rows(ment_improve_suggest, sep = ";") %>%
  mutate(value = 1) %>%
  pivot_wider(id_cols = c(ID, ment_same_schl), names_from = ment_improve_suggest,
              values_from = value, values_fill = 0)

fisher.test(table(MentSchlVsSggst$ment_same_schl,
                  MentSchlVsSggst$`Increased access to mentors`))


MentNotCardVSspecIntrst <- Mentor3 %>%
  select(spec_intrst, why_not_cardio) %>%
  filter(!is.na(spec_intrst), !is.na(why_not_cardio)) %>%
  mutate(ID = 1:length(spec_intrst), .before = spec_intrst) %>%
  separate_rows(why_not_cardio, sep = ";") %>%
  mutate(value = 1) %>%
  pivot_wider(id_cols = c(ID, spec_intrst), names_from = why_not_cardio,
              values_from = value, values_fill = 0)

fisher.test(MentNotCardVSspecIntrst$`Personal interest in another specialty`,
            MentNotCardVSspecIntrst$spec_intrst == "Cardiology" |
              MentNotCardVSspecIntrst$spec_intrst == "Internal Medicine")

MentSpecVsBarriers <- Mentor3 %>%
  select(spec_intrst, spec_barrier) %>%
  filter(!is.na(spec_intrst), !is.na(spec_barrier)) %>%
  mutate(ID = 1:length(spec_intrst), .before = spec_intrst) %>%
  separate_rows(spec_barrier, sep = ";") %>%
  mutate(value = 1) %>%
  pivot_wider(id_cols = c(ID, spec_intrst), names_from = spec_barrier,
              values_from = value, values_fill = 0)

fisher.test(table(MentSpecVsBarriers$spec_intrst,
                  MentSpecVsBarriers$`Work-life balance`))
fisher.test(table(MentSpecVsBarriers$spec_intrst,
                  MentSpecVsBarriers$`Financial considerations`))
fisher.test(table(MentSpecVsBarriers$spec_intrst,
                  MentSpecVsBarriers$`Competitiveness of the field`))
fisher.test(table(MentSpecVsBarriers$spec_intrst == "Cardiology",
                  MentSpecVsBarriers$`Competitiveness of the field`))
fisher.test(table(MentSpecVsBarriers$spec_intrst == "Other",
                  MentSpecVsBarriers$`Lack of mentorship`))




#some descriptive & exploratory:
ggplot(Mentor3, aes(x = age, fill = ethn))+
  geom_bar(position = "fill")+
  facet_grid(cols = vars(sex))

ggplot(Mentor3, aes(x = sex, fill = ethn))+
  geom_bar(position = "fill")+
  facet_grid(rows = vars(age))+
  theme(axis.text.x = element_text(angle = 90, vjust = 1, hjust= 1))+
  coord_flip()

ggplot(Mentor3, aes(x = ))
