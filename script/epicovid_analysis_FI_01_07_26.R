#### Code for statistical analysis and visualizations related to the paper:
#### Food insecurity in Brazil during COVID-19: The Epicovid 2.0 study
#### Code author: Gabriel Perri Esteves.

## For the sake of completion, the code includes some plots/tables/summaries
## not included in the paper.

## Ensure you have begun the R session by opening the project file, and
## not the .R file. Otherwise, folder paths will not work as intended.

## Ensure you have installed the packages below for the code to run correctly.
## Code built under R version 4.5.0.

## packages

library(survey); library(tidyverse); library(gtsummary); library(broom)
library(patchwork); library(car); library(geobr); library(Hmisc)

options(scipen=9999)

## functions

pval_to_jama <- function(p, includePequals = FALSE){ # prettify p values
  
  out <- dplyr::case_when(p < .001 ~ "<.001",
                          p < .01 ~ sprintf("%0.3f", p),
                          p >= .01 ~ sprintf("%0.2f", p))
  
  indices.05 <- which(out == .05)
  
  out[indices.05] <- sprintf("%0.3f", p[indices.05])
  
  out <- stringr::str_replace(out, "^0\\.", ".")
  
  if (includePequals == TRUE){
    
    out <- dplyr::case_when(stringr::str_detect(out, "<") ~ paste0("p", out),
                            TRUE ~ paste0("p=", out))
    
  }
  
  out
  
}

calculate_props <- function(by_var, var_name) { # function to calculate proportions
  props <- svyby(
    formula = ~ebia_class, 
    by = ~by_var, 
    design = epicovid_design,
    FUN = svymean, 
    method = "logit", 
    vartype = "ci"    
  ) 
  
  names(props) <- c(var_name, 'ebia_seg', 'ebia_inseg_leve', 'ebia_inseg_moderada', 'ebia_inseg_grave',
                    'ebia_seg_low', 'ebia_inseg_leve_low', 'ebia_inseg_moderada_low', 'ebia_inseg_grave_low',
                    'ebia_seg_high', 'ebia_inseg_leve_high', 'ebia_inseg_moderada_high', 'ebia_inseg_grave_high')
  
  props <- props |> pivot_longer(
    cols = -var_name,
    names_to = "name",
    values_to = "value"
  ) %>%
    # Separate name into ebia_level and stat (mean, low, high)
    mutate(
      stat = case_when(
        str_ends(name, "_low") ~ "conf.low",
        str_ends(name, "_high") ~ "conf.high",
        TRUE ~ "mean"
      ),
      ebia_level = name %>%
        str_remove("_low$") %>%
        str_remove("_high$")
    ) %>%
    select(var_name, ebia_level, stat, value) %>%
    pivot_wider(
      names_from = stat,
      values_from = value
    )
  
  props <- props |> mutate(ebia_level = fct_relevel(ebia_level, rev(c("ebia_seg", "ebia_inseg_leve",
                                                                      "ebia_inseg_moderada", "ebia_inseg_grave"))))
  
  return(props)
}

## themes for ggplot

theme_sharp <- function() {
  theme_classic(base_size = 12) +
    theme(panel.grid.major.y = element_line(),
          plot.tag = element_text(face="bold"),
          text=element_text(size=12,  family="serif"))
  
}

theme_sharp_small <- function() {
  theme_classic(base_size = 10) +
    theme(panel.grid.major.y = element_line(),
          plot.tag = element_text(face="bold"),
          text=element_text(size=12,  family="serif"))
  
}

theme_sharp2 <- function() {
  theme_classic(base_size = 12) +
    theme(panel.grid.major.x = element_line(),
          plot.tag = element_text(face="bold"),
          text=element_text(size=12,  family="serif"))
}

theme_sharp2_small <- function() {
  theme_classic(base_size = 10) +
    theme(panel.grid.major.x = element_line(),
          plot.tag = element_text(face="bold"),
          text=element_text(size=12,  family="serif"))
}

## datasets

state_lookup <- data.frame( 
  estado1 = c("ACRE","ALAGOAS","AMAPÁ","AMAZONAS","BAHIA",
              "CEARÁ","DF","ESPÍRITO SANTO","GOIÁS","MARANHÃO",
              "MATO GROSSO","MATO GROSSO DO SUL","MINAS GERAIS","PARÁ",
              "PARAÍBA","PARANÁ","PERNAMBUCO","PIAUÍ","RIO DE JANEIRO",
              "RIO GRANDE DO NORTE","RIO GRANDE DO SUL","RONDÔNIA",
              "RORAIMA","SANTA CATARINA","SÃO PAULO","SERGIPE","TOCANTINS"),
  abbrev_state = c("AC","AL","AP","AM","BA",
                   "CE","DF","ES","GO","MA",
                   "MT","MS","MG","PA","PB",
                   "PR","PE","PI","RJ","RN",
                   "RS","RO","RR","SC","SP",
                   "SE","TO")
)

epicovid_dados_full <- read.csv('epicovid_dataset.csv') 

nrow(epicovid_dados_full)

epicovid_dados <- epicovid_dados_full |> # renaming and selecting vars
  rename(n_pessoas_domicilio = g6, 
         sexo_perg = g9_1,
         respondente = g23,
         frequentou_escola = g25,
         educ_completo = g26,
         grau_mais_alto = g29a,
         trabalho = g33,
         raca_cor = g34,
         religiao_perg = g35,
         renda_sm = g44) |> 
  select(g2, g4, g10_1, estado1, cidade1, n_pessoas_domicilio, sexo, sexo_perg, respondente,
         frequentou_escola, n_pessoas_domicilio, educ_completo,
         grau_mais_alto, g12_1, trabalho, raca_cor, 
         religiao, religiao_perg, renda_sm,
         g36:g43, 
         i1:i19, 
         i20a:i20m, 
         i21a:i22,
         g21, cidade1, pesoamostral_cbnew) |>  
  mutate(idade_perg = coalesce(g2, g4, g10_1),
         across(i9:i16, as.numeric),
         ebia_score = i9 + i10 + i11 + i12 + i13 + i14 + i15 + i16,
         ebia_binary = if_else(ebia_score == 0, "Segurança alimentar", "Insegurança alimentar"),
         ebia_binary = fct_relevel(ebia_binary, "Segurança alimentar", "Insegurança alimentar"),
         ebia_class = case_when(ebia_score == 0 ~ "Segurança alimentar",
                                ebia_score >= 1 & ebia_score <= 3 ~ "Insegurança alimentar leve",
                                ebia_score >= 4 & ebia_score <= 5 ~ "Insegurança alimentar moderada",
                                ebia_score >= 6 ~ "Insegurança alimentar grave"
                                ),
         ebia_class = fct_relevel(ebia_class, "Segurança alimentar", "Insegurança alimentar leve",
                                  "Insegurança alimentar moderada", "Insegurança alimentar grave")) |> 
  mutate(
    macroregiao = case_when(
      estado1 %in% c("ACRE", "AMAPÁ", "AMAZONAS", "PARÁ", "RONDÔNIA", "RORAIMA", "TOCANTINS") ~ "Norte",
      estado1 %in% c("ALAGOAS", "BAHIA", "CEARÁ", "MARANHÃO", "PARAÍBA", "PERNAMBUCO", 
                     "PIAUÍ", "RIO GRANDE DO NORTE", "SERGIPE") ~ "Nordeste",
      estado1 %in% c("GOIÁS", "MATO GROSSO", "MATO GROSSO DO SUL", "DF") ~ "Centro-Oeste",
      estado1 %in% c("ESPÍRITO SANTO", "MINAS GERAIS", "RIO DE JANEIRO", "SÃO PAULO") ~ "Sudeste",
      estado1 %in% c("PARANÁ", "RIO GRANDE DO SUL", "SANTA CATARINA") ~ "Sul",
      TRUE ~ NA_character_  # for unexpected values
    )
  ) |> 
  mutate(across(c(educ_completo, grau_mais_alto), as.factor),
         educ_completo = if_else(frequentou_escola == 0, "1", educ_completo),
         grau_mais_alto = if_else(n_pessoas_domicilio == 1, educ_completo, grau_mais_alto),
         n_pessoas_cat = case_when(n_pessoas_domicilio %in% c(1, 2) ~ "1 - 2",
                                   n_pessoas_domicilio %in% c(3, 4) ~ "3 - 4",
                                   n_pessoas_domicilio %in% c(5, 6) ~ "5 - 6",
                                   n_pessoas_domicilio > 6 ~ "> 7"),
         n_pessoas_cat = fct_relevel(n_pessoas_cat, "1 - 2", "3 - 4", "5 - 6", "> 7"),
         renda_sm_cat = case_when(renda_sm == "1" ~ "Até 1 SM",
                                  renda_sm == "2" ~ "1 - 3 SM",
                                  renda_sm == "3" ~ "3 - 5 SM",
                                  renda_sm == "4" ~ "5 - 10 SM",
                                  renda_sm == "5" ~ "> 10 SM",
                                  TRUE ~ NA_character_
                                  ),
         renda_sm_cat = fct_relevel(renda_sm_cat, "Até 1 SM", "1 - 3 SM", "3 - 5 SM", "5 - 10 SM", "> 10 SM"),
         grau_mais_alto = case_when(grau_mais_alto == "1" ~ "Fundamental incompleto",
                                    grau_mais_alto %in% c("2", "3", "4", "5", "6", "7", "8") ~ "Fundamental incompleto",
                                    grau_mais_alto == "9" ~ "Fundamental completo",
                                    grau_mais_alto %in% c("10", "11") ~ "Ensino médio incompleto",
                                    grau_mais_alto == "12" ~ "Ensino médio completo",
                                    grau_mais_alto == "13" ~ "Ensino superior completo",
                                    TRUE ~ NA_character_),
         grau_mais_alto = fct_relevel(grau_mais_alto, "Fundamental incompleto",
                                      "Fundamental completo", "Ensino médio incompleto", "Ensino médio completo", 
                                      "Ensino superior completo"),
         idade_cat = case_when(idade_perg < 18 ~ "< 18",
                               idade_perg >= 18 & idade_perg < 40 ~ "18 - 40",
                               idade_perg >= 40 & idade_perg < 65 ~ "41 - 65",
                               idade_perg >= 65 ~ "> 65"),
         idade_cat_census = case_when(idade_perg <= 19 ~ "<= 19",
                                      idade_perg >= 20 & idade_perg <= 29 ~ "20-29",
                                      idade_perg >= 30 & idade_perg <= 39 ~ "30-39",
                                      idade_perg >= 40 & idade_perg <= 49 ~ "40-49",
                                      idade_perg >= 50 & idade_perg <= 59 ~ "50-59",
                                      idade_perg >= 60 & idade_perg <= 69 ~ "60-69",
                                      idade_perg >= 70 & idade_perg <= 79 ~ "70-79",
                                      TRUE ~ "Ignored/Missing"),
         idade_cat = fct_relevel(idade_cat, "< 18", "18 - 40", "41 - 65", "> 65"),
         macroregiao = fct_relevel(macroregiao, "Norte", "Nordeste", "Centro-Oeste", "Sudeste", "Sul"),
         sexo = if_else(sexo == "1", "Masculino", "Feminino"),
         raca_cor = case_when(raca_cor == "1" ~ "Branca",
                              raca_cor == "2" ~ "Parda",
                              raca_cor == "3" ~ "Preta",
                              raca_cor == "4" ~ "Amarela",
                              raca_cor == "5" ~ "Indígena",
                              TRUE ~ NA_character_),
         raca_cor = as.factor(raca_cor), 
         sexo = as.factor(sexo),
         g12_1 = as.factor(g12_1),
         trabalho = case_when(g12_1 == "0" ~ "Desempregado",
                              trabalho == "1" ~ "Trabalho formal",
                              trabalho == "2" ~ "Profissional liberal",
                              trabalho == "3" ~ "Trabalho autônomo",
                              trabalho == "4" ~ "Trabalho eventual",
                              trabalho == "5" ~ "Trabalho informal",
                              trabalho == "6" ~ "Trabalho voluntário",
                              TRUE ~ NA_character_),
         trabalho = fct_relevel(trabalho, "Trabalho formal",
                                "Profissional liberal",
                                "Trabalho autônomo",
                                "Trabalho eventual",
                                "Trabalho informal",
                                "Trabalho voluntário", "Desempregado")) |> 
  mutate(regiao_ji = case_when(macroregiao == "Norte" | macroregiao == "Nordeste" ~ 1,
                               macroregiao == "Centro-Oeste" | macroregiao == "Sudeste" | 
                                 macroregiao == "Sul" ~ 0),
         renda_ji = case_when(renda_sm_cat == "Até 1 SM" | renda_sm_cat == "1 - 3 SM" ~ 1,
                              renda_sm_cat == "3 - 5 SM" | renda_sm_cat == "5 - 10 SM" | 
                                renda_sm_cat == "> 10 SM" ~ 0),
         n_pessoas_ji = case_when(n_pessoas_cat == "5 - 6" | n_pessoas_cat == "> 7" ~ 1,
                                  n_pessoas_cat == "1 - 2" | n_pessoas_cat == "3 - 4" ~ 0),
         educ_ji = case_when(grau_mais_alto == "Fundamental incompleto" | grau_mais_alto == "Fundamental completo" |
                               grau_mais_alto == "Ensino médio incompleto" ~ 1,
                             grau_mais_alto == "Ensino superior completo" | grau_mais_alto == "Ensino médio completo" ~ 0),
         ji = regiao_ji + renda_ji + n_pessoas_ji,
         ji_educ = regiao_ji + renda_ji + n_pessoas_ji + educ_ji,
         any_fi = ebia_score == 0, "none", "some")

epicovid_dados <- epicovid_dados |> left_join(state_lookup, by = "estado1")

epicovid_dados_weights <- epicovid_dados |> # remove missing weights and variables for weight calculation
  filter(!is.na(idade_perg), !is.na(sexo), !is.na(raca_cor)) |> 
  filter(!is.na(pesoamostral_cbnew))

nrow(epicovid_dados_weights)

# simple counts

epicovid_dados_weights |> group_by(ebia_class) |> count() 
epicovid_dados_weights |> group_by(ebia_class) |> count() |> ungroup() |> mutate(sum=sum(n))

# Factor levels

epicovid_dados_weights <- epicovid_dados_weights |> 
  mutate(macroregiao = fct_relevel(macroregiao, "Sudeste", "Sul", "Centro-Oeste", "Nordeste", "Norte"),
         sexo = fct_relevel(sexo, "Feminino", "Masculino"),
         idade_cat = fct_relevel(idade_cat, "< 18", "18 - 40", "41 - 65", "> 65"),
         raca_cor = fct_relevel(raca_cor, "Branca", "Parda", "Preta", "Amarela", "Indígena"),
         renda_sm_cat = fct_relevel(renda_sm_cat, "Até 1 SM", "1 - 3 SM", "3 - 5 SM", "5 - 10 SM", "> 10 SM"),
         trabalho = fct_relevel(trabalho, "Trabalho formal", "Trabalho autônomo", "Profissional liberal", "Trabalho voluntário",
                                "Trabalho informal", "Trabalho eventual", "Desempregado"),
         n_pessoas_cat = fct_relevel(n_pessoas_cat, "1 - 2", "3 - 4", "5 - 6", "> 7"),
         grau_mais_alto = fct_relevel(grau_mais_alto, "Fundamental incompleto", "Fundamental completo", "Ensino médio incompleto", "Ensino médio completo", "Ensino superior completo"))


## survey design

epicovid_design_all <- svydesign(
  id = ~g21, # primary sampling unit (PSU)
  strata = ~cidade1, # stratification by city
  weights = ~pesoamostral_cbnew, # final post-stratified weights
  data = epicovid_dados_weights,
  nest = TRUE
)

epicovid_design <- epicovid_design_all

# table for characterization (not in paper)

tbl1 <- tbl_svysummary( 
  epicovid_design,
  by = ebia_class,
  statistic = list(all_continuous() ~ "{mean} ({sd})", all_categorical() ~
                     "{p}%"),
  missing = "no",
  label = list(macroregiao = "Region",
               sexo = "Sex of respondent", 
               idade_cat = "Age of respondent",
               raca_cor = "Race/Skin color of respondent",
               renda_sm_cat = "Household income (minimum wages)",
               trabalho = "Work status of respondent",
               n_pessoas_cat = "Number of household residents",
               grau_mais_alto = "Highest educational level in the household"),
  include = c(macroregiao, sexo, idade_cat, raca_cor, 
              renda_sm_cat, trabalho, n_pessoas_cat, grau_mais_alto)
) |> add_overall()

tbl1

tbl2 <- tbl_svysummary( 
  epicovid_design,
  statistic = list(all_continuous() ~ "{mean} ({sd})", all_categorical() ~
                     "{p}%"),
  label = list(macroregiao = "Region",
               sexo = "Sex of respondent", 
               idade_cat = "Age of respondent",
               raca_cor = "Race/Skin color of respondent",
               renda_sm_cat = "Household income (minimum wages)",
               trabalho = "Work status of respondent",
               n_pessoas_cat = "Number of household residents",
               grau_mais_alto = "Highest educational level in the household"),
  include = c(macroregiao, sexo, idade_cat, raca_cor, 
              renda_sm_cat, trabalho, n_pessoas_cat, grau_mais_alto)
)

tbl2

tbl3 <- tbl_summary( 
  epicovid_design$variables,
  statistic = list(all_continuous() ~ "{mean} ({sd})", all_categorical() ~
                     "{n} ({p}%)"),
  label = list(macroregiao = "Region",
               sexo = "Sex of respondent", 
               idade_cat = "Age of respondent",
               raca_cor = "Race/Skin color of respondent",
               renda_sm_cat = "Household income (minimum wages)",
               trabalho = "Work status of respondent",
               n_pessoas_cat = "Number of household residents",
               grau_mais_alto = "Highest educational level in the household"),
  include = c(macroregiao, sexo, idade_cat, raca_cor, 
              renda_sm_cat, trabalho, n_pessoas_cat, grau_mais_alto)
)

tbl3

# writexl::write_xlsx(tbl2 |> as_tibble(), "figuras/sup_tab1_weighted.xlsx")
# writexl::write_xlsx(tbl3 |> as_tibble(), "figuras/sup_tab1_unweighted.xlsx")

# For Table 1 with CIs

n_pessoas_props <- calculate_props(by_var=epicovid_design$variables$n_pessoas_cat, var_name='n_pessoas_cat') |> rename(var = n_pessoas_cat)
regiao_props <- calculate_props(by_var=epicovid_design$variables$macroregiao, var_name='macroregiao') |> rename(var = macroregiao)
renda_props <- calculate_props(by_var=epicovid_design$variables$renda_sm_cat, var_name='renda_sm_cat') |> 
  mutate(conf.low = if_else(conf.low < 0, 0, conf.low)) |> rename(var = renda_sm_cat)

sex_props <- calculate_props(by_var=epicovid_design$variables$sexo, var_name='sexo') |> rename(var = sexo)
age_props <- calculate_props(by_var=epicovid_design$variables$idade_cat, var_name='idade_cat') |> rename(var = idade_cat)
race_props <- calculate_props(by_var=epicovid_design$variables$raca_cor, var_name='raca_cor') |> rename(var = raca_cor)
work_props <- calculate_props(by_var=epicovid_design$variables$trabalho, var_name='trabalho') |> rename(var = trabalho)
educ_props <- calculate_props(by_var=epicovid_design$variables$grau_mais_alto, var_name='grau_mais_alto') |> rename(var = grau_mais_alto)

all_props <- reduce(list(regiao_props, sex_props, age_props, race_props, renda_props, work_props, n_pessoas_props,
                         educ_props), bind_rows) |> 
  mutate(effect = paste0(format(round(mean*100, digits=1), nsmall=1),
                         "% (",
                         format(round(conf.low*100, digits=1), nsmall=1), "; ",
                         format(round(conf.high*100, digits=1), nsmall=1), # Formatando o texto do efeito + 95%CI
                         ")")) |> 
  select(var, ebia_level, effect) |> 
  pivot_wider(names_from=ebia_level, values_from=effect)

# writexl::write_xlsx(all_props, "figuras/table1_atualizado_ci.xlsx")

# proportion of individuals with any level of FI

props_any <- svymean(
  ~any_fi, 
  design = epicovid_design
) 

confint(props_any)

overall_props <- as.data.frame(
  svymean(
    x = ~ebia_class, 
    design = epicovid_design)) |> 
  rownames_to_column("ebia_level") |> 
  mutate(across(mean:SE, .f = ~ .x * 100))

ci_overall_props <- as.data.frame(confint(svymean(
  x = ~ebia_class, 
  design = epicovid_design))) |> 
  rownames_to_column("ebia_level") |> 
  mutate(across(-ebia_level, .f = ~ .x * 100))

overall_props$conf.low <- ci_overall_props[[2]]
overall_props$conf.high <- ci_overall_props[[3]]

overall_props

## EBIA replies per questions

vars <- paste0("i", 9:16)

t_res_renda <- map_dfr(vars, function(var) {
  fmla <- as.formula(paste0("~", var))
  
  res <- svyby(
    formula = fmla,
    by = ~renda_sm_cat,
    design = epicovid_design,
    FUN = svyciprop,
    method = "logit",
    vartype = "ci"
  ) 
  
  names(res) <- c("predictor", "prop", "conf.low", "conf.high")
  
  res <- res |> 
    mutate(effect = paste0(format(round(prop * 100, digits=1), nsmall=1),
                           " (",
                           format(round(conf.low * 100, digits=1), nsmall=1), "; ",
                           format(round(conf.high * 100, digits=1), nsmall=1), # Formatando o texto do efeito + 95%CI
                           ")")) |> 
    select(predictor, effect) 
  
  res$variable <- var
  
  res <- res |> 
    pivot_wider(names_from = predictor, values_from=effect)
  
  res
})

t_res_regiao <- map_dfr(vars, function(var) {
  fmla <- as.formula(paste0("~", var))
  
  res <- svyby(
    formula = fmla,
    by = ~macroregiao,
    design = epicovid_design,
    FUN = svyciprop,
    method = "logit",
    vartype = "ci"
  ) 
  
  names(res) <- c("predictor", "prop", "conf.low", "conf.high")
  
  res <- res |> 
    mutate(effect = paste0(format(round(prop * 100, digits=1), nsmall=1),
                           " (",
                           format(round(conf.low * 100, digits=1), nsmall=1), "; ",
                           format(round(conf.high * 100, digits=1), nsmall=1), # Formatando o texto do efeito + 95%CI
                           ")")) |> 
    select(predictor, effect) 
  
  res$variable <- var
  
  res <- res |> 
    pivot_wider(names_from = predictor, values_from=effect)
  
  res
})

t_res_pessoas <- map_dfr(vars, function(var) {
  fmla <- as.formula(paste0("~", var))
  
  res <- svyby(
    formula = fmla,
    by = ~n_pessoas_cat,
    design = epicovid_design,
    FUN = svyciprop,
    method = "logit",
    vartype = "ci"
  ) 
  
  names(res) <- c("predictor", "prop", "conf.low", "conf.high")
  
  res <- res |> 
    mutate(effect = paste0(format(round(prop * 100, digits=1), nsmall=1),
                           " (",
                           format(round(conf.low * 100, digits=1), nsmall=1), "; ",
                           format(round(conf.high * 100, digits=1), nsmall=1), # Formatando o texto do efeito + 95%CI
                           ")")) |> 
    select(predictor, effect) 
  
  res$variable <- var
  
  res <- res |> 
    pivot_wider(names_from = predictor, values_from=effect)
  
  res
})

t_res_educ <- map_dfr(vars, function(var) {
  fmla <- as.formula(paste0("~", var))
  
  res <- svyby(
    formula = fmla,
    by = ~grau_mais_alto,
    design = epicovid_design,
    FUN = svyciprop,
    method = "logit",
    vartype = "ci"
  ) 
  
  names(res) <- c("predictor", "prop", "conf.low", "conf.high")
  
  res <- res |> 
    mutate(effect = paste0(format(round(prop * 100, digits=1), nsmall=1),
                           " (",
                           format(round(conf.low * 100, digits=1), nsmall=1), "; ",
                           format(round(conf.high * 100, digits=1), nsmall=1), # Formatando o texto do efeito + 95%CI
                           ")")) |> 
    select(predictor, effect) 
  
  res$variable <- var
  
  res <- res |> 
    pivot_wider(names_from = predictor, values_from=effect)
  
  res
})

# writexl::write_xlsx(t_res_renda, "figuras/table_renda.xlsx")
# writexl::write_xlsx(t_res_regiao, "figuras/table_macrorregiao.xlsx")
# writexl::write_xlsx(t_res_pessoas, "figuras/table_pessoas_domicilio.xlsx")
# writexl::write_xlsx(t_res_educ, "figuras/table_educ.xlsx")

## checking missing data

vars_of_interest <- c(
  "macroregiao", 
  "sexo", 
  "idade_cat", 
  "raca_cor", 
  "renda_sm_cat", 
  "trabalho", 
  "n_pessoas_cat", 
  "grau_mais_alto"
)

epi_skim <- skimr::skim(epicovid_design$variables |> select(all_of(c(vars_of_interest, 'ebia_class'))))

epi_skim

## Weighted proportions

epicovid_design <- update(epicovid_design, ebia_class = as.factor(ebia_class))

epicovid_design <- update(epicovid_design, 
                          ebia_class = ordered(ebia_class, levels=c("Segurança alimentar",
                                                                    "Insegurança alimentar leve",
                                                                    "Insegurança alimentar moderada",
                                                                    "Insegurança alimentar grave")))

## analysis by each variable

paleta_prog <- c("#d7eaef", "#b0e5eb", "#71d0e4", "#2196c1", "#0b6ea9")
paleta_neutra <- c("grey80", "#c76c48", "#41484c", "#0ca2d1", "#81a599", "#dc9048")

# region

test_props <- svyby(
  formula = ~ebia_class, 
  by = ~macroregiao, 
  design = epicovid_design,
  FUN = svymean, 
  method = "logit", 
  vartype = "ci")   

regiao_props <- calculate_props(by_var=epicovid_design$variables$macroregiao, var_name='macroregiao')

regiao_props <- overall_props |> mutate(ebia_level = c("ebia_seg", "ebia_inseg_leve",
                                       "ebia_inseg_moderada", "ebia_inseg_grave")) |> 
  select(-SE) |> 
  mutate(macroregiao = "Overall") |>  
  full_join(regiao_props) |> 
  mutate(macroregiao = fct_relevel(macroregiao,
                                   "Overall", "Norte", "Nordeste", "Centro-Oeste", 
                                   "Sudeste", "Sul" 
                                    ))

(
plot_regiao <- ggplot(regiao_props, aes(y=ebia_level, x=mean, xmin=conf.low, xmax=conf.high, fill=macroregiao)) +
  geom_bar(stat="identity", position=position_dodge(-.5), color="black", width=.5, linewidth=.35) +
  geom_errorbar(position=position_dodge(-.5), width=.25, linewidth=.35) +
  coord_cartesian() +
  theme_sharp2_small() +
  scale_fill_manual(values=paleta_neutra,
                    labels=c("Overall", "North", "Northeast", "Center-West", "Southeast", "South")) +
  labs(x=NULL, y=NULL, fill="Region") +
  scale_x_continuous(limits=c(0, .75), breaks=seq(0, .75, .1),
                     labels=paste0(seq(0, .75, .1) * 100, "%")) +
    scale_y_discrete(labels=c("Severe food\ninsecurity",
                              "Moderate food\ninsecurity",
                              "Mild food\ninsecurity",
                              "Food security")) +
    theme(axis.ticks.y = element_blank(),
          legend.key.size = unit(1.25,"line"),
          legend.title = element_text(size=11))
)

# renda

renda_props <- calculate_props(by_var=epicovid_design$variables$renda_sm_cat, var_name='renda_sm_cat') |> 
  mutate(conf.low = if_else(conf.low < 0, 0, conf.low))

(
plot_renda <- ggplot(renda_props, aes(y=ebia_level, x=mean, xmin=conf.low, xmax=conf.high, fill=renda_sm_cat)) +
  geom_bar(stat="identity", position=position_dodge(-.5), color="black", width=.5, linewidth=.35) +
  geom_errorbar(position=position_dodge(-.5), width=.25, linewidth=.35) +
  coord_cartesian() +
  theme_sharp2_small() +
  scale_fill_manual(values=paleta_prog, name="Income",
                    labels=c("< 1 MW", "1 - 3 MW", "3 - 5 MW", "5 - 10 MW", "> 10 MW")) +
  scale_x_continuous(limits=c(0, .93), breaks=seq(0, .93, .1),
                     labels=paste0(seq(0, .93, .1) * 100, "%")) +
  labs(x=NULL, y=NULL, fill="Renda") +
    scale_y_discrete(labels=c("Severe food\ninsecurity",
                              "Moderate food\ninsecurity",
                              "Mild food\ninsecurity",
                              "Food security")) +
    theme(axis.ticks.y = element_blank(),
          legend.key.size = unit(1.25,"line"),
          legend.title = element_text(size=11))
)

# household residents

n_pessoas_props <- calculate_props(by_var=epicovid_design$variables$n_pessoas_cat, var_name='n_pessoas_cat')

(
plot_n_pessoas <- ggplot(n_pessoas_props, aes(y=ebia_level, x=mean, xmin=conf.low, xmax=conf.high, fill=n_pessoas_cat)) +
  geom_bar(stat="identity", position=position_dodge(-.5), color="black", width=.5, linewidth=.35) +
  geom_errorbar(position=position_dodge(-.5), width=.25, linewidth=.35) +
  coord_cartesian() +
  theme_sharp2_small() +
  scale_fill_manual(values=paleta_prog) +
  scale_x_continuous(limits=c(0, .93), breaks=seq(0, .93, .1),
                     labels=paste0(seq(0, .93, .1) * 100, "%")) +
  labs(x="Proportion (%)", y=NULL, fill="Household\nresidents") +
  scale_y_discrete(labels=c("Severe food\ninsecurity",
                              "Moderate food\ninsecurity",
                              "Mild food\ninsecurity",
                              "Food security")) +
  theme(axis.ticks.y = element_blank(),
        legend.key.size = unit(1.25,"line"),
        legend.title = element_text(size=11))
)


(plot_regiao / plot_renda / plot_n_pessoas) +
  plot_annotation(tag_levels = "A")

#ggsave("figuras/fig1_barplots.png", units="in", dpi=600, height=10.5, width=6)

## map plot

states <- read_state(year = 2020) ## we use geobr to download the needed map coordinates

states_centroid <- sf::st_centroid(states) |> sf::st_coordinates()

states_props <- calculate_props(by_var=epicovid_design$variables$abbrev_state, var_name='abbrev_state')

states_props <- states_props |> full_join(states) |> 
  mutate(mean = mean * 100)

states_props$x <- rep(states_centroid[,1], 4)
states_props$y <- rep(states_centroid[,2], 4)

calculate_props(by_var=epicovid_design$variables$abbrev_state, var_name='abbrev_state')

tib_n_pessoas_state <- svyby(~n_pessoas_domicilio, 
      by= ~abbrev_state,
      design=subset(epicovid_design, !is.na(n_pessoas_domicilio)),
      FUN = svymean) |> as_tibble() |> select(abbrev_state:n_pessoas_domicilio)

states_props <- states_props |> full_join(tib_n_pessoas_state)

# Food secure

(
p_sec <- ggplot(subset(states_props, ebia_level == "ebia_seg")) +
  geom_sf(aes(fill = mean, geometry=geometry), color="black", linewidth = 0.1, alpha = 0.9) +
  scale_fill_distiller(
    breaks = c(30, 35, 40, 45, 50, 55, 65),
    type = "seq",         # sequential palette
    palette = "Greens",     # strong red tones
    direction = 1,
    guide = guide_legend(
      keywidth = 1, 
      keyheight = 1)) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.position = c(0.875, 0.2), # x, y in normalized coordinates (0 = left/bottom, 1 = right/top)
    legend.background = element_rect(fill = "white", color = NA, size = 0.5),
    legend.title = element_text(size=10)) +
  labs(fill = "Food security (%)") 
)

# Mild FI
(
p_leve <- ggplot(subset(states_props, ebia_level == "ebia_inseg_leve")) +
  geom_sf(aes(fill = mean, geometry=geometry), color="black", linewidth = 0.1, alpha = 0.9) +
  scale_fill_distiller(
    # breaks = seq(25, 65, 5),
    # labels = c(paste0(seq(25, 65, 5), "%")),
    type = "seq",         # sequential palette
    palette = "YlOrBr",     # strong red tones
    direction = 1,
    guide = guide_legend(
      keywidth = 1.25, 
      keyheight = 1.25)) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.position = c(0.875, 0.2), # x, y in normalized coordinates (0 = left/bottom, 1 = right/top)
    legend.background = element_rect(fill = "white", color = NA, size = 0.5)) +
  labs(fill = "Mild FI (%)") 
)

# Moderate FI
(
p_mod <- ggplot(subset(states_props, ebia_level == "ebia_inseg_moderada")) +
  geom_sf(aes(fill = mean, geometry=geometry), color="black", linewidth = 0.1, alpha = 0.9) +
  scale_fill_distiller(
    # breaks = seq(25, 65, 5),
    # labels = c(paste0(seq(25, 65, 5), "%")),
    type = "seq",         # sequential palette
    palette = "OrRd",     # strong red tones
    direction = 1,
    guide = guide_legend(
      keywidth = 1.25, 
      keyheight = 1.25)) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.position = c(0.875, 0.2), # x, y in normalized coordinates (0 = left/bottom, 1 = right/top)
    legend.background = element_rect(fill = "white", color = NA, size = 0.5)) +
  labs(fill = "Moderate FI (%)") 
)

# Severe FI
(
p_severe <- ggplot(subset(states_props, ebia_level == "ebia_inseg_grave")) +
  geom_sf(aes(fill = mean, geometry=geometry), color="black", linewidth = 0.1, alpha = 0.9) +
  scale_fill_distiller(
    breaks = seq(0, 35, 5),
    #labels = c(paste0(seq(25, 65, 5), "%")),
    type = "seq",         # sequential palette
    palette = "Reds",     # strong red tones
    direction = 1,
    guide = guide_legend(
      keywidth = 1, 
      keyheight = 1)) +
  # geom_point(
  #   aes(x = x, y = y, size = n_pessoas_domicilio),
  #   alpha = 0.7
  # ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.position = c(0.875, 0.2), # x, y in normalized coordinates (0 = left/bottom, 1 = right/top)
    legend.background = element_rect(fill = "white", color = NA, size = 0.5),
    legend.title = element_text(size=10)) +
  labs(fill = "Severe FI (%)") 
)

p_sec + p_leve + p_mod + p_severe

#ggsave("figuras/fi_map.png", dpi=600, units="in", height=9, width=10)

p_sec + p_severe

#ggsave("figuras/fi_map2.png", dpi=600, units="in", height=6, width=9)

(p_sec / p_severe) +
  plot_annotation(tag_levels="a")

#ggsave("figuras/fi_map3.png", dpi=600, units="in", height=9, width=5)

# draw map with states but highlight cities

mun <- read_municipality(year=2020)

mun_props <- calculate_props(by_var=epicovid_design$variables$cidade1, var_name='cidade1')

mun_props <- mun_props |> mutate(cidade1 = tolower(cidade1))

mun <- mun |> mutate(name_muni = tolower(name_muni)) |> rename(cidade1 = name_muni) |> select(cidade1, geometry, abbrev_state)

mun_props <- left_join(mun_props, mun, by="cidade1", relationship = "many-to-many") 

# centroids

mun_centroid <- sf::st_point_on_surface(read_municipality(year = 2020)) |>
  mutate(name_muni = tolower(name_muni)) |> rename(cidade1 = name_muni) |> 
  select(cidade1, geometry, abbrev_state) |>
  rename(centroid = geometry)

mun_props <- left_join(mun_props, mun_centroid, relationship = "many-to-many",
                       by=c("cidade1"))

mun_props$x <- sf::st_coordinates(mun_props$centroid)[,1]
mun_props$y <- sf::st_coordinates(mun_props$centroid)[,2]

mun_props <- mun_props |> mutate(mean = mean*100)

# maps

(
  new_p_1 <- ggplot(subset(states_props, ebia_level == "ebia_seg")) +
    geom_sf(aes(geometry=geometry), color="black", linewidth = 0.1, alpha = 0.9) +
    geom_point(data=subset(mun_props, ebia_level == "ebia_seg"), 
               aes(x = x, y = y, size = mean, color=mean),
               alpha = 0.7
    ) +
    scale_color_distiller(
      breaks = c(30, 35, 40, 45, 50, 55, 65),
      type = "seq",       
      palette = "Greens",   
      direction = 1,
      guide = guide_legend(
        keywidth = 1,
        keyheight = 1)) +
    scale_size_continuous(breaks = c(30, 35, 40, 45, 50, 55, 65), 
                          range=c(.1, 6)) +
    theme(
      axis.text = element_blank(),
      axis.title = element_blank(),
      axis.ticks = element_blank(),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      legend.position = c(0.9, 0.2), # x, y in normalized coordinates (0 = left/bottom, 1 = right/top)
      legend.background = element_rect(fill = "white", color = NA, size = 0.5),
      legend.title = element_text(size=10)) +
    labs(color = "Food\nsecurity (%)", size = "Food\nsecurity (%)") 
)

(
new_p_2 <- ggplot(subset(states_props, ebia_level == "ebia_inseg_grave")) +
  geom_sf(aes(geometry=geometry), color="black", linewidth = 0.1, alpha = 0.9) +
  geom_point(data=subset(mun_props, ebia_level == "ebia_inseg_grave"), 
    aes(x = x, y = y, size = mean, color=mean),
    alpha = 0.7
  ) +
  scale_color_distiller(
    breaks = seq(0, 35, 5),
    type = "seq",         # sequential palette
    palette = "Reds",     # strong red tones
    direction = 1,
    guide = guide_legend(
      keywidth = 1,
      keyheight = 1)) +
  scale_size_continuous(breaks = seq(0, 35, 5), range=c(1, 6.5)) +
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.position = c(0.9, 0.2), # x, y in normalized coordinates (0 = left/bottom, 1 = right/top)
    legend.background = element_rect(fill = "white", color = NA, size = 0.5),
    legend.title = element_text(size=10)) +
  labs(color = "Severe FI (%)", size = "Severe FI (%)") 
)

(new_p_1 / new_p_2) +
  plot_annotation(tag_levels="a")

#ggsave("figuras/fi_map4.png", dpi=600, units="in", height=9, width=6)
#ggsave("figuras/fi_map4.pdf", units = "in", height = 9, width = 6)

## modelling

# setting reference levels

epicovid_design <- update(epicovid_design, macroregiao = relevel(macroregiao, ref = "Sudeste"))
epicovid_design <- update(epicovid_design, renda_sm_cat = relevel(renda_sm_cat, ref = "> 10 SM"))
epicovid_design <- update(epicovid_design, n_pessoas_cat = relevel(n_pessoas_cat, ref = "1 - 2"))
epicovid_design <- update(epicovid_design, grau_mais_alto = relevel(grau_mais_alto, ref = "Ensino superior completo"))

## multivariable reg ordinal model

# sample size

nrow(epicovid_design$variables)
epicovid_design <- subset(epicovid_design, !is.na(ebia_class))
nrow(epicovid_design$variables)
epicovid_design <- subset(epicovid_design, !is.na(macroregiao))
nrow(epicovid_design$variables)
epicovid_design <- subset(epicovid_design, !is.na(renda_sm_cat))
nrow(epicovid_design$variables)
epicovid_design <- subset(epicovid_design, !is.na(n_pessoas_cat))
nrow(epicovid_design$variables)
epicovid_design <- subset(epicovid_design, !is.na(grau_mais_alto))
nrow(epicovid_design$variables)

model_all <- svyolr(ebia_class ~ macroregiao + renda_sm_cat + n_pessoas_cat + grau_mais_alto, design=epicovid_design)

summary(model_all)
Anova(model_all, type="II", test="F")
all_dat <- tidy(model_all, exponentiate=T, conf.int=T) |> filter(coef.type == "coefficient")

## forest plot of model ORs

all_dat <- tidy(model_all, exponentiate=T, conf.int=T) 

all_dat$p <- 2 * (1 - pnorm(abs(summary(model_all)[["coefficients"]][,3])))

all_dat <- all_dat |> 
  filter(coef.type == "coefficient") |> 
  mutate(var = c(rep("regiao", 4), rep("renda", 4), rep("pessoas", 3), rep("grau", 4)),
         term = stringr::str_remove_all(term, "macroregiao|renda_sm_cat|n_pessoas_cat|grau_mais_alto")) |> 
  add_row(term=c("Sudeste", "> 10 SM", "1 - 2", "Ensino Superior Completo"), estimate=1,
          var=c("regiao", "renda", "pessoas", "grau")) |> 
  mutate(term_label = term) |> 
  add_row(term=c("space1", "space1.1", "space2", "space2.1", "space3", "space3.1",
                 "space4", "space4.1")) |> 
  arrange(var) |> 
  mutate(term = fct_relevel(term,  
                            "Fundamental incompleto", "Fundamental completo", "Ensino médio incompleto", "Ensino médio completo", "Ensino Superior Completo", "space4", "space4.1",
                            "> 7", "5 - 6", "3 - 4", "1 - 2", "space2", "space2.1",
                            "Até 1 SM", "1 - 3 SM", "3 - 5 SM", "5 - 10 SM", "> 10 SM", "space1", "space1.1",
                            "Norte", "Nordeste", "Centro-Oeste", "Sul", 'Sudeste', "space3", "space3.1")) |> 
  mutate(effect = paste0(format(round(estimate, digits=2), nsmall=2),
                         " (",
                         format(round(conf.low, digits=2), nsmall=2), "; ",
                         format(round(conf.high, digits=2), nsmall=2), 
                         ")")) |> 
  mutate(effect = case_when(is.na(p) ~ "1.00 (Reference)", .default = effect)) |> 
  mutate(effect = case_when(term %in% c("space1", "space1.1", "space2", "space2.1", "space3", "space3.1",
                                        "space4", "space4.1") ~ NA_character_,
                             .default = effect)) |> 
  mutate(sig = if_else(is.na(p), "not", if_else(p < 0.05, "sig", "not")),
         p = pval_to_jama(p),
         p = if_else(str_detect(effect, "Reference"), "-", p)) |> 
  arrange(term)

# tradução

all_dat <- all_dat |> mutate(term = case_when(term == "Até 1 SM" ~ "< 1", 
                                   term == "1 - 3 SM" ~ "1 - 3",
                                   term == "3 - 5 SM" ~ "4 - 5",
                                   term == "5 - 10 SM" ~ "6 - 10",
                                   term == "> 10 SM" ~ "> 10",
                                   term == "Norte" ~ "North",
                                   term == "Nordeste" ~ "Northeast",
                                   term == "Centro-Oeste" ~ "Center-West",
                                   term == "Sul" ~ "South",
                                   term == "Sudeste" ~ "Southeast",
                                   term == "> 7" ~ "> 6",
                                   term == "Fundamental incompleto" ~ "Inc. Elementary Education", 
                                   term == "Fundamental completo" ~ "Compl. Elementary Education", 
                                   term == "Ensino médio incompleto" ~ "Inc. High School Education", 
                                   term == "Ensino médio completo" ~ "Compl. High School Education", 
                                   term == "Ensino Superior Completo" ~ "Compl. Higher Education",
                                   TRUE ~ term),
                             term = fct_relevel(term, 
                                                "Inc. Elementary Education", "Compl. Elementary Education", 
                                                "Inc. High School Education", "Compl. High School Education", 
                                                "Compl. Higher Education", "space4", "space4.1",
                                                "> 6", "5 - 6", "3 - 4", "1 - 2",
                                                "space3", "space3.1", "< 1", "1 - 3", "4 - 5", "6 - 10",
                                                "> 10", "space2", "space2.1",
                                                "North", "Northeast", "Center-West", "South",
                                                "Southeast", "space1", "space1.1"),
                             term_label = term) |> 
  mutate(term_label = case_when(term %in% c("space1", "space1.1", "space2", "space2.1", "space3", "space3.1",
                                            "space4", "space4.1") ~ NA_character_,
                            .default = term_label)) |> 
  arrange(term) |> 
  mutate(back = as.character(1:27))

# plots

bw_p <- c('grey60', 'white', 'grey60', 'white', 'grey60', 'white', 'white', 'white', 'grey60', 'white', 'grey60', 
          'white', 'white', 'grey60', 'white', 'grey60', 'white', 'grey60', 'white', 'white',
          'grey60', 'white', 'grey60', 'white', 'grey60', 'white', 'grey60')

(
fp_2 <- ggplot(all_dat, aes(x=estimate, y=term, xmin=conf.low, xmax=conf.high,
                            color=sig)) +
  geom_vline(xintercept=c(0.3, 10), alpha=.25) +
  geom_pointrange() +
  geom_vline(xintercept=1, linetype="dashed") +
  scale_x_continuous(trans='log', breaks=c(seq(0.2, 1, .1), seq(2, 10, 1),
                                          20, 30),
                     limits=c(0.3, 20),
                     labels=c(0.2,0.3,"", "", "","","","",1,
                              "","","","","","","","",10, "", "")) +
  scale_color_manual(values=c("black", "#c76c48")) +
  labs(x="Odds ratio (95% CI)", y=NULL) +
  theme_sharp2_small() + 
  guides(color="none") +
  scale_y_discrete(expand = expansion(add=2)) +
  theme(axis.ticks.y = element_blank(),
        axis.line.y = element_blank(),
        axis.text.y = element_blank(),
        panel.grid.major.x = element_blank(),
        text=element_text(size=12,  family="serif"))
)

(
fp_1 <- ggplot(all_dat, aes(y=term)) +
  geom_hline(yintercept=26.45, linetype="solid") +
  geom_hline(yintercept=0.45, linetype="solid") +
  geom_hline(aes(yintercept=term, color=term), size=6, alpha=.1) +
  geom_text(aes(label=term_label, x=0.1), size=4, hjust=0, family="serif") +
  geom_text(aes(label=effect, x=0.7), size=4, hjust=0, family="serif") +
  annotate(geom="text", x=0.1, y=27, size=4, label="Variables", family="serif", hjust=0, fontface="bold") +  
  annotate(geom="text", x=0.7, y=27, size=4, label="OR (95%)", family="serif", hjust=0, fontface="bold") +  
  annotate(geom="text", x=0.1, y=26, size=4, label="Region", family="serif", hjust=0, fontface="bold") +  
  annotate(geom="text", x=0.1, y=19, size=4, label="Income (minimum wage)", family="serif", hjust=0, fontface="bold") +  
  annotate(geom="text", x=0.1, y=12, size=4, label="Household residents", family="serif", hjust=0, fontface="bold") +  
  annotate(geom="text", x=0.1, y=6, size=4, label="Highest education in household", family="serif", hjust=0, fontface="bold") +  
  scale_x_continuous(limits=c(0, 1)) +
  scale_y_discrete(expand = expansion(add=2)) +
  scale_color_manual(values=bw_p) +
  theme_void() +
  guides(color="none") +
  theme(text=element_text(size=12,  family="serif"))
)

(
fp_3 <- ggplot(all_dat, aes(y=term)) +
  geom_hline(yintercept=26.45, linetype="solid") +
  geom_hline(yintercept=0.45, linetype="solid") +
  geom_hline(aes(yintercept=term, color=term), size=6, alpha=.1) +
  geom_text(aes(label=p, x=.75), size=4, hjust=0.5) +
  scale_x_continuous(limits=c(0, 1.5)) +
  annotate(geom="text", x=.75, y=27, size=4, label="P value", family="serif", hjust=0.5, fontface="bold") +  
  theme_void() +
  scale_y_discrete(expand = expansion(add=2)) +
  scale_color_manual(values=bw_p) +
  guides(color="none") +
  theme(text=element_text(size=12,  family="serif"))
)

(fp_1 + fp_2 + fp_3) +
  plot_layout(widths=c(1, .85, .15))

#ggsave("figuras/fp_all2_2026.png", dpi=600, units="in", height=6, width=8)
#ggsave("figuras/fp_all2_2026.pdf", units="in", height=6, width=8)

## JI

# sample size

epicovid_design$variables |> 
  select(ji, ji_educ, regiao_ji, renda_ji, n_pessoas_ji, 
         macroregiao, renda_sm_cat, n_pessoas_cat, grau_mais_alto) |> skimr::skim()

# As categories

epicovid_design <- update(epicovid_design, ji = as.factor(ji))
epicovid_design <- update(epicovid_design, ji_educ = as.factor(ji_educ))

# JI and FI

ji_props <- calculate_props(by_var=epicovid_design$variables$ji_educ, var_name='ji')

(
  equiplot_ji <- ggplot(ji_props, aes(y=ebia_level, x=mean, xmin=conf.low, xmax=conf.high, color=ji)) +
    geom_vline(xintercept=c(0, 0.2, .4, .6, .8), alpha=.35) +
    geom_line(aes(group=ebia_level), color="black", alpha=.75) +
    geom_point(stat="identity", size=5) +
    coord_cartesian() +
    theme_sharp2_small() +
    scale_color_manual(values=c("#15353b", "#005766", "#46929e", "#ffda83", "#ffb403")) +
    scale_x_continuous(limits=c(0, .93), breaks=seq(0, .93, .2),
                       labels=paste0(seq(0, .93, .2) * 100, "%")) +
    labs(x="Proportion (%)", y=NULL, color="Jeopardy Index (JI)") +
    scale_y_discrete(labels=c("Severe FI",
                              "Moderate FI",
                              "Mild FI",
                              "Food security")) +
    theme(panel.grid.minor.x = element_blank(),
          panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_blank(),
          axis.ticks.y = element_blank(),
          axis.line.y = element_blank(),
          legend.position = "bottom",
          plot.tag = element_text(face='bold'))
)

#ggsave("figuras/ji_plot_standalone.pdf", dpi=600, units="in", height=4.5, width=6)
#ggsave("figuras/ji_plot_standalone.png", dpi=600, units="in", height=4.5, width=6)

ji_model <- svyolr(ebia_class ~ ji_educ, design=epicovid_design) 
summary(ji_model)
Anova(ji_model, type="II", test="F")
tidy(ji_model, exponentiate=T, conf.int=T)

ji_table <- ji_props |> mutate(effect = paste0(format(round(mean*100, digits=1), nsmall=1),
                                  "% (",
                                  format(round(conf.low*100, digits=1), nsmall=1), "; ",
                                  format(round(conf.high*100, digits=1), nsmall=1), # Formatando o texto do efeito + 95%CI
                                  ")")) |> 
  select(ji, ebia_level, effect) |> 
  pivot_wider(names_from=ebia_level, values_from=effect)

# writexl::write_xlsx(ji_table, "figuras/ji_tabela.xlsx")

# further intersec analysis
# prevalences across combinations of variables
# macroregiao, renda_sm_cat, n_pessoas_cat, education

epicovid_design <- update(epicovid_design, fi_severe = if_else(ebia_class == "Insegurança alimentar grave", 1, 0))

renda_pessoas_int <- svyby(
  ~ fi_severe,
  ~ renda_sm_cat + n_pessoas_cat,
  design = epicovid_design,
  svymean,
  vartype=c("ci")
) |> 
  mutate(renda_sm_cat = fct_relevel(renda_sm_cat, "> 10 SM", "5 - 10 SM", "3 - 5 SM", "1 - 3 SM", "Até 1 SM"))

renda_regiao_int <- svyby(
  ~ fi_severe,
  ~ renda_sm_cat + macroregiao,
  design = epicovid_design,
  svymean,
  vartype=c("ci")
)  |> 
  mutate(renda_sm_cat = fct_relevel(renda_sm_cat, "> 10 SM", "5 - 10 SM", "3 - 5 SM", "1 - 3 SM", "Até 1 SM")) |> 
  mutate(macroregiao = fct_relevel(macroregiao, "Sudeste", "Sul", "Centro-Oeste", "Nordeste", "Norte"))

pessoas_regiao_int <- svyby(
  ~ fi_severe,
  ~ n_pessoas_cat + macroregiao,
  design = epicovid_design,
  svymean,
  vartype=c("ci") 
)  |>  mutate(macroregiao = fct_relevel(macroregiao, "Sudeste", "Sul", "Centro-Oeste", "Nordeste", "Norte"))

educ_pessoas_int <- svyby(
  ~ fi_severe,
  ~ grau_mais_alto + n_pessoas_cat,
  design = epicovid_design,
  svymean,
  vartype=c("ci") 
) |> 
  mutate(grau_mais_alto = fct_relevel(grau_mais_alto, 
                                      "Ensino superior completo", "Ensino médio completo", "Ensino médio incompleto",
                                      "Fundamental completo", "Fundamental incompleto"))

educ_regiao_int <- svyby(
  ~ fi_severe,
  ~ grau_mais_alto + macroregiao,
  design = epicovid_design,
  svymean,
  vartype=c("ci") 
)  |>  mutate(macroregiao = fct_relevel(macroregiao, "Sudeste", "Sul", "Centro-Oeste", "Nordeste", "Norte"),
              grau_mais_alto = fct_relevel(grau_mais_alto, 
                                           "Ensino superior completo", "Ensino médio completo", "Ensino médio incompleto",
                                           "Fundamental completo", "Fundamental incompleto"))

educ_renda_int <- svyby(
  ~ fi_severe,
  ~ grau_mais_alto + renda_sm_cat,
  design = epicovid_design,
  svymean,
  vartype=c("ci") 
)  |>  mutate(renda_sm_cat = fct_relevel(renda_sm_cat, "> 10 SM", "5 - 10 SM", "3 - 5 SM", "1 - 3 SM", "Até 1 SM"),
              grau_mais_alto = fct_relevel(grau_mais_alto, 
                                           "Ensino superior completo", "Ensino médio completo", "Ensino médio incompleto",
                                           "Fundamental completo", "Fundamental incompleto"))

(
p1 <- ggplot(renda_pessoas_int, aes(x=n_pessoas_cat, y=renda_sm_cat, fill=fi_severe*100)) +
  geom_tile() +
  geom_text(aes(label=paste0(sprintf("%.1f", fi_severe*100), "%")), 
            color=if_else(renda_pessoas_int$fi_severe > .5, "white", "black"), size=3) +
  scale_fill_gradient2(limits=c(0, 60), high='darkred') +
  theme_minimal() +
  scale_x_discrete(labels=c("1 - 2", "3 - 4", "5 - 6", "> 6")) +
  scale_y_discrete(labels=c("> 10", "6 - 10", "4 - 5", "1 - 3", "< 1")) +
  labs(x="Household residents", y="Income", fill="Severe FI (%)") +
  theme(panel.grid.major = element_blank(),
        plot.tag = element_text(face='bold'),
        axis.text = element_text(size = 7),
        legend.position = "bottom")
  
)

(
p2 <- ggplot(renda_regiao_int, aes(x=macroregiao, y=renda_sm_cat, fill=fi_severe*100)) +
  geom_tile() +
  geom_text(aes(label=paste0(sprintf("%.1f", fi_severe*100), "%")), 
            color=if_else(renda_regiao_int$fi_severe > .50, "white", "black"), size=3) +
  scale_fill_gradient2(limits=c(0, 60), high='darkred') +
  theme_minimal() +
  scale_x_discrete(labels=c("Southeast", "South", "Center-West", "Northeast", "North")) +
  scale_y_discrete(labels=c("> 10", "6 - 10", "4 - 5", "1 - 3", "< 1")) +
  labs(x="Region", y="Income", fill="Severe FI (%)") +
    theme(panel.grid.major = element_blank(),
          axis.text = element_text(size = 7),
          legend.position = "bottom")
)

(
p3 <- ggplot(pessoas_regiao_int, aes(x=macroregiao, y=n_pessoas_cat, fill=fi_severe*100)) +
  geom_tile() +
  geom_text(aes(label=paste0(sprintf("%.1f", fi_severe*100), "%")), 
            color=if_else(pessoas_regiao_int$fi_severe > .50, "white", "black"), size=3) +
  scale_fill_gradient2(limits=c(0, 60), high='darkred') +
  theme_minimal() +
  scale_x_discrete(labels=c("Southeast", "South", "Center-West", "Northeast", "North")) +
  scale_y_discrete(labels=c("1 - 2", "3 - 4", "5 - 6", "> 6")) +
  labs(x="Region", y="Household residents", fill="Severe FI (%)") +
  theme(panel.grid.major = element_blank(),
        axis.text = element_text(size = 7),
        legend.position = "bottom")
)

hmap <- (p1 / p2 / p3) +
  plot_layout(guides = "collect") 

(equiplot_ji / hmap) +
  plot_layout(heights = c(.75, 1)) +
  plot_annotation(tag_levels="a")

#ggsave("figuras/ji_plot_heatmap.png", dpi=600, units="in", height=9, width=7)
#ggsave("figuras/ji_plot_heatmap.pdf", dpi=600, units="in", height=9, width=7)

(
  p4 <- ggplot(educ_pessoas_int, aes(y=grau_mais_alto, x=n_pessoas_cat, fill=fi_severe*100)) +
    geom_tile() +
    geom_text(aes(label=paste0(sprintf("%.1f", fi_severe*100), "%")), 
              color=if_else(educ_pessoas_int$fi_severe > .50, "white", "black"), size=3) +
    scale_fill_gradient2(limits=c(0, 60), high='darkred') +
    theme_minimal() +
    scale_y_discrete(labels=c("Compl. Higher Education", "Compl. High School Education",
                              "Inc. High School Education", "Compl. Elementary Education", 
                              "Inc. Elementary Education")) +
    scale_x_discrete(labels=c("1 - 2", "3 - 4", "5 - 6", "> 6")) +
    labs(y="Education", x="Household residents", fill="Severe FI (%)") +
    theme(panel.grid.major = element_blank(),
          axis.text = element_text(size = 7),
          legend.position = "bottom") 
)

(
  p5 <- ggplot(educ_regiao_int, aes(y=grau_mais_alto, x=macroregiao, fill=fi_severe*100)) +
    geom_tile() +
    geom_text(aes(label=paste0(sprintf("%.1f", fi_severe*100), "%")), 
              color=if_else(educ_regiao_int$fi_severe > .50, "white", "black"), size=3) +
    scale_fill_gradient2(limits=c(0, 60), high='darkred') +
    theme_minimal() +
    scale_y_discrete(labels=c("Compl. Higher Education", "Compl. High School Education",
                              "Inc. High School Education", "Compl. Elementary Education", 
                              "Inc. Elementary Education")) +    
    scale_x_discrete(labels=c("Southeast", "South", "Center-West", "Northeast", "North")) +
    labs(y="Education", x="Region", fill="Severe FI (%)") +
    theme(panel.grid.major = element_blank(),
          axis.text = element_text(size = 7),
          legend.position = "bottom") 
)

(
  p6 <- ggplot(educ_renda_int, aes(y=grau_mais_alto, x=renda_sm_cat, fill=fi_severe*100)) +
    geom_tile() +
    geom_text(aes(label=paste0(sprintf("%.1f", fi_severe*100), "%")), 
              color=if_else(educ_renda_int$fi_severe > .50, "white", "black"), size=3) +
    scale_fill_gradient2(limits=c(0, 60), high='darkred') +
    theme_minimal() +
    scale_y_discrete(labels=c("Compl. Higher Education", "Compl. High School Education",
                              "Inc. High School Education", "Compl. Elementary Education", 
                              "Inc. Elementary Education")) +    
    scale_x_discrete(labels=c("> 10", "6 - 10", "4 - 5", "1 - 3", "< 1")) +
    labs(y="Education", x="Income", fill="Severe FI (%)") +
    theme(panel.grid.major = element_blank(),
          axis.text = element_text(size = 7),
          legend.position = "bottom")
)

hmap_2 <- ((p1 / p2 / p3) | (p4 / p5 / p6)) +
  plot_layout(guides = "collect") &
  theme(legend.position='bottom')

hmap_2

#ggsave("figuras/heatmap_standalone.png", dpi=600, units="in", height=5.5, width=8.65)
#ggsave("figuras/heatmap_standalone.pdf", dpi=600, units="in", height=5.5, width=8.65)

# Supplementary Material

# Population comparison

# All households

tbl4_data <- epicovid_dados |> 
  mutate(macroregiao = fct_relevel(macroregiao, "Sudeste", "Sul", "Centro-Oeste", "Nordeste", "Norte"),
         sexo = fct_relevel(sexo, "Feminino", "Masculino"),
         idade_cat = fct_relevel(idade_cat, "< 18", "18 - 40", "41 - 65", "> 65"),
         raca_cor = fct_relevel(raca_cor, "Branca", "Parda", "Preta", "Amarela", "Indígena"),
         renda_sm_cat = fct_relevel(renda_sm_cat, "Até 1 SM", "1 - 3 SM", "3 - 5 SM", "5 - 10 SM", "> 10 SM"),
         trabalho = fct_relevel(trabalho, "Trabalho formal", "Trabalho autônomo", "Profissional liberal", "Trabalho voluntário",
                                "Trabalho informal", "Trabalho eventual", "Desempregado"),
         n_pessoas_cat = fct_relevel(n_pessoas_cat, "1 - 2", "3 - 4", "5 - 6", "> 7"),
         grau_mais_alto = fct_relevel(grau_mais_alto, "Fundamental incompleto", "Fundamental completo", "Ensino médio incompleto", "Ensino médio completo", "Ensino superior completo"))

tbl5_data <- epicovid_design_all$variables |> 
  mutate(macroregiao = fct_relevel(macroregiao, "Sudeste", "Sul", "Centro-Oeste", "Nordeste", "Norte"),
         sexo = fct_relevel(sexo, "Feminino", "Masculino"),
         idade_cat = fct_relevel(idade_cat, "< 18", "18 - 40", "41 - 65", "> 65"),
         raca_cor = fct_relevel(raca_cor, "Branca", "Parda", "Preta", "Amarela", "Indígena"),
         renda_sm_cat = fct_relevel(renda_sm_cat, "Até 1 SM", "1 - 3 SM", "3 - 5 SM", "5 - 10 SM", "> 10 SM"),
         trabalho = fct_relevel(trabalho, "Trabalho formal", "Trabalho autônomo", "Profissional liberal", "Trabalho voluntário",
                                "Trabalho informal", "Trabalho eventual", "Desempregado"),
         n_pessoas_cat = fct_relevel(n_pessoas_cat, "1 - 2", "3 - 4", "5 - 6", "> 7"),
         grau_mais_alto = fct_relevel(grau_mais_alto, "Fundamental incompleto", "Fundamental completo", "Ensino médio incompleto", "Ensino médio completo", "Ensino superior completo"))

tbl6_data <- epicovid_design$variables |> 
  mutate(macroregiao = fct_relevel(macroregiao, "Sudeste", "Sul", "Centro-Oeste", "Nordeste", "Norte"),
         sexo = fct_relevel(sexo, "Feminino", "Masculino"),
         idade_cat = fct_relevel(idade_cat, "< 18", "18 - 40", "41 - 65", "> 65"),
         raca_cor = fct_relevel(raca_cor, "Branca", "Parda", "Preta", "Amarela", "Indígena"),
         renda_sm_cat = fct_relevel(renda_sm_cat, "Até 1 SM", "1 - 3 SM", "3 - 5 SM", "5 - 10 SM", "> 10 SM"),
         trabalho = fct_relevel(trabalho, "Trabalho formal", "Trabalho autônomo", "Profissional liberal", "Trabalho voluntário",
                                "Trabalho informal", "Trabalho eventual", "Desempregado"),
         n_pessoas_cat = fct_relevel(n_pessoas_cat, "1 - 2", "3 - 4", "5 - 6", "> 7"),
         grau_mais_alto = fct_relevel(grau_mais_alto, "Fundamental incompleto", "Fundamental completo", "Ensino médio incompleto", "Ensino médio completo", "Ensino superior completo"))

  
tbl4 <- tbl_summary( 
  tbl4_data,
  statistic = list(all_continuous() ~ "{mean} ({sd})", all_categorical() ~
                     "{n} ({p}%)"),
  label = list(macroregiao = "Region",
               sexo = "Sex of respondent", 
               idade_cat = "Age of respondent",
               raca_cor = "Race/Skin color of respondent",
               renda_sm_cat = "Household income (minimum wages)",
               trabalho = "Work status of respondent",
               n_pessoas_cat = "Number of household residents",
               grau_mais_alto = "Highest educational level in the household"),
  include = c(macroregiao, sexo, idade_cat, raca_cor, 
              renda_sm_cat, trabalho, n_pessoas_cat, grau_mais_alto)
)

# Weights available

tbl5 <- tbl_summary( 
  tbl5_data,
  statistic = list(all_continuous() ~ "{mean} ({sd})", all_categorical() ~
                     "{n} ({p}%)"),
  label = list(macroregiao = "Region",
               sexo = "Sex of respondent", 
               idade_cat = "Age of respondent",
               raca_cor = "Race/Skin color of respondent",
               renda_sm_cat = "Household income (minimum wages)",
               trabalho = "Work status of respondent",
               n_pessoas_cat = "Number of household residents",
               grau_mais_alto = "Highest educational level in the household"),
  include = c(macroregiao, sexo, idade_cat, raca_cor, 
              renda_sm_cat, trabalho, n_pessoas_cat, grau_mais_alto)
)

# Multivariable model

tbl6 <- tbl_summary( 
  tbl6_data,
  statistic = list(all_continuous() ~ "{mean} ({sd})", all_categorical() ~
                     "{n} ({p}%)"),
  label = list(macroregiao = "Region",
               sexo = "Sex of respondent", 
               idade_cat = "Age of respondent",
               raca_cor = "Race/Skin color of respondent",
               renda_sm_cat = "Household income (minimum wages)",
               trabalho = "Work status of respondent",
               n_pessoas_cat = "Number of household residents",
               grau_mais_alto = "Highest educational level in the household"),
  include = c(macroregiao, sexo, idade_cat, raca_cor, 
              renda_sm_cat, trabalho, n_pessoas_cat, grau_mais_alto)
)

# tbl4 |> as_tibble() |> writexl::write_xlsx("figuras/supp_table_samples_1.xlsx")
# tbl5 |> as_tibble() |> writexl::write_xlsx("figuras/supp_table_samples_2.xlsx")
# tbl6 |> as_tibble() |> writexl::write_xlsx("figuras/supp_table_samples_3.xlsx")

## visualizing PO ##

sv_data <- epicovid_design$variables

sf <- function(y) {
  c("Y>=2" = qlogis(mean(y >= 2)),
    "Y>=3" = qlogis(mean(y >= 3)),
    "Y>=4" = qlogis(mean(y >= 4)))
}

s <- with(sv_data,
          summary(as.numeric(ebia_class) ~ macroregiao + renda_sm_cat + n_pessoas_cat + grau_mais_alto,
                  fun = sf))

plot(s)

# normalize: set Y>=2 to 0 for all groups, express Y>=3 and Y>=4 relative to it
s[, "Y>=3"] <- s[, "Y>=3"] - s[, "Y>=2"]
s[, "Y>=4"] <- s[, "Y>=4"] - s[, "Y>=2"]
s[, "Y>=2"] <- 0

plot(s,
     which = 1:3,       # for 3 cutpoints (Y>=2,3,4)
     pch = 1:3,         # different symbols
     xlab = "logit",
     main = "Proportional odds check",
     xlim = range(s[, c("Y>=2","Y>=3","Y>=4")]))

# for JI

sf <- function(y) {
  c("Y>=2" = qlogis(mean(y >= 2)),
    "Y>=3" = qlogis(mean(y >= 3)),
    "Y>=4" = qlogis(mean(y >= 4)))
}

s <- with(sv_data,
          summary(as.numeric(ebia_class) ~ ji,
                  fun = sf))

plot(s)

# normalize: set Y>=2 to 0 for all groups, express Y>=3 and Y>=4 relative to it
s[, "Y>=3"] <- s[, "Y>=3"] - s[, "Y>=2"]
s[, "Y>=4"] <- s[, "Y>=4"] - s[, "Y>=2"]
s[, "Y>=2"] <- 0

plot(s,
     which = 1:3,       # for 3 cutpoints (Y>=2,3,4)
     pch = 1:3,         # different symbols
     xlab = "logit",
     main = "Proportional odds check",
     xlim = range(s[, c("Y>=2","Y>=3","Y>=4")]))

################################################################################