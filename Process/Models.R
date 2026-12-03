#Multilevel models--------------------------------------------------------------
rm(list=ls())
library(dplyr)
getwd()
load("Input/Base_multinivel.Rdata")

#Keep individuals with at least 3 waves
df<-subset(df, three_obs==TRUE)
#df <- df %>%
#group_by(folio) %>%
#filter(n_distinct(ola) >= 3)


# Correlation matrix

# Load required packages
library(dplyr)
library(Hmisc)
library(writexl)

# Select the variables of interest
vars_df <- df %>%
  select(conf_inter, quant_inter, calidad_inter, neg_inter, presn, g18, g32_1)

# Rename columns with descriptive labels
colnames(vars_df) <- c("Outgroup Trust",
                       "Contact quantity",
                       "Positive contact",
                       "Negative contact",
                       "Pro-contact injunctive norms",
                       "Age",
                       "Education")

res <- rcorr(as.matrix(vars_df))

stars <- matrix(ifelse(res$P < .001, "***",
                       ifelse(res$P < .01, "**",
                              ifelse(res$P < .05, "*", ""))),
                nrow = nrow(res$P), dimnames = dimnames(res$P))

out <- matrix(paste0(round(res$r, 2), stars),
              nrow = nrow(res$r), dimnames = dimnames(res$r))
diag(out) <- "1.00"

out_df <- as.data.frame(out)

write_xlsx(out_df, "Output/correlation_matrix.xlsx")

## Variable centering ----------------------------------------------------------
df<- df %>% group_by(folio) %>% mutate(conf_inter_group=mean(conf_inter,na.rm=T))
df$conf_cwc<- df$conf_inter-df$conf_inter_group 
summary(df$conf_cwc)
summary(df$conf_inter_group)

df<- df %>% group_by(folio) %>% mutate(conf_ingroup_group=mean(conf_ingroup,na.rm=T))
df$conf_ingroup_cwc<- df$conf_ingroup-df$conf_ingroup_group 
summary(df$conf_ingroup_cwc)
summary(df$conf_ingroup_group)

df<- df %>% group_by(folio) %>% mutate(quant_inter_group=mean(quant_inter,na.rm=T))
df$quant_inter_cwc<- df$quant_inter-df$quant_inter_group 
summary(df$quant_inter_cwc)
summary(df$quant_inter_group)

df<- df %>% group_by(folio) %>% mutate(calidad_inter_group=mean(calidad_inter,na.rm=T))
df$calidad_inter_cwc<- df$calidad_inter-df$calidad_inter_group 
summary(df$calidad_inter_cwc)
summary(df$calidad_inter_group)

df<- df %>% group_by(folio) %>% mutate(neg_inter_group=mean(neg_inter,na.rm=T))
df$neg_inter_cwc<- df$neg_inter-df$neg_inter_group 
summary(df$neg_inter_cwc)
summary(df$neg_inter_group)

df<- df %>% group_by(folio) %>% mutate(presn_group=mean(presn,na.rm=T))
df$presn_cwc<- df$presn-df$presn_group 
summary(df$presn_cwc)
summary(df$presn_group)

# Descriptive statistic --------------------------------------------------------
library(dplyr)
## Attrition
df %>%
  group_by(ola) %>%
  summarise(n_people = n_distinct(folio)) %>%
  arrange(ola) %>%
  mutate(attrition_from_wave1 = 1 - n_people / first(n_people))

## Intraclass correlation-------------------------------------------------------
df_cl<-subset(df, indigena_es=="No indígena")
df_ind<-subset(df, indigena_es=="Indígena")
library(lme4)
m0 <- lmer(conf_inter ~ 1 + (1 |folio), weights = pond, data=df_cl)
library(sjPlot)
sjPlot::tab_model(m0, title = "Modelo nulo", dv.labels = "Trust in Outgroup")

m0_ind <- lmer(conf_inter ~ 1 + (1 |folio), weights = pond, data=df_ind)
library(sjPlot)
sjPlot::tab_model(m0_ind, title = "Modelo nulo", dv.labels = "Trust in Outgroup")

## Time specification-----------------------------------------------------------
#load packages
library(texreg)
library(GLMMadaptive)
library(lme4)
# non indigenous
#null model
m01c<-lmer(conf_inter~ (1|folio), weights = pond, data=df_cl)


# Year Fixed model
m02c<-lmer(conf_inter~ as.numeric(ola) + (1|folio), weights = pond, data=df_cl)


#Year as categorical
m04c<-lmer(conf_inter~ as.factor(ola) + (1|folio), weights = pond, data=df_cl)




# Indigenous

m01c_ind<-lmer(conf_inter~ (1|folio), weights = pond, data=df_ind)


# Year Fixed model
m02c_ind<-lmer(conf_inter~ as.numeric(ola) + (1|folio), weights = pond, data=df_ind)


#Year as categorical
m04c_ind<-lmer(conf_inter~ as.factor(ola) + (1|folio), weights = pond, data=df_ind)




## Non-Indigenous sample model--------------------------------------------------------

library(lme4)
library(texreg)
library(GLMMadaptive)

## Between variables Model
m6d<- lmer(conf_inter ~as.factor(ola) + g2 + g18 + g32_1 + quant_inter_group +
             calidad_inter_group+neg_inter_group+presn_group+(1|folio), 
           weights = pond, data=df_cl)


## Within variables Model
m3d<- lmer(conf_inter ~as.factor(ola) + g2 + g18 + g32_1 + quant_inter_cwc+
             calidad_inter_cwc+neg_inter_cwc+presn_cwc+(1|folio), 
           weights = pond, data=df_cl)


## Full Model
m9d<- lmer(conf_inter ~as.factor(ola) + g2 + g18 + g32_1 +
             quant_inter_group+
             calidad_inter_group+neg_inter_group+presn_group + quant_inter_cwc+
             calidad_inter_cwc+neg_inter_cwc+presn_cwc + (1|folio), 
           weights = pond, data=df_cl)

## Interaction model
m9di<- lmer(conf_inter ~as.factor(ola) + g2 + g18 + g32_1 +
              quant_inter_group+
              calidad_inter_group+neg_inter_group+presn_group + quant_inter_cwc+
              calidad_inter_cwc+neg_inter_cwc+presn_cwc + calidad_inter_cwc*neg_inter_cwc + calidad_inter_group*neg_inter_group + (1|folio), weights = pond, data=df_cl)



## Indigenous sample model--------------------------------------------------------

library(lme4)
library(texreg)
library(GLMMadaptive)

## Between variables Model
m6d_ind<- lmer(conf_inter ~as.factor(ola) + g2 + g18 + g32_1 + quant_inter_group +
                 calidad_inter_group+neg_inter_group+presn_group+(1|folio), 
               weights = pond, data=df_ind)


## Within variables Model
m3d_ind<- lmer(conf_inter ~as.factor(ola) + g2 + g18 + g32_1 + quant_inter_cwc+
                 calidad_inter_cwc+neg_inter_cwc+presn_cwc+(1|folio), 
               weights = pond, data=df_ind)


## Full Model
m9d_ind<- lmer(conf_inter ~as.factor(ola) + g2 + g18 + g32_1 +
                 quant_inter_group+
                 calidad_inter_group+neg_inter_group+presn_group + quant_inter_cwc+
                 calidad_inter_cwc+neg_inter_cwc+presn_cwc + (1|folio), 
               weights = pond, data=df_ind)

## Interaction model
m9di_ind<- lmer(conf_inter ~as.factor(ola) + g2 + g18 + g32_1 +
                  quant_inter_group+
                  calidad_inter_group+neg_inter_group+presn_group + quant_inter_cwc+
                  calidad_inter_cwc+neg_inter_cwc+presn_cwc + calidad_inter_cwc*neg_inter_cwc + calidad_inter_group*neg_inter_group + (1|folio), weights = pond, data=df_ind)




# =====================================================================
# APA TABLES WITH 95% CI AND EXACT p-VALUES (Tables 2-5)
# Run AFTER all models are fitted (m01c ... m9di_ind)
# =====================================================================
library(flextable)
library(officer)
library(magrittr)

# ---------------------------------------------------------------------
# STEP 1. Row labels (what each coefficient is called in the table)
# The NAME on the left must match the coefficient name in the model.
# The order here is the order of the rows in the table.
# Check names with: names(fixef(m9di))
# ---------------------------------------------------------------------
labels_time <- c("(Intercept)"     = "Intercept",
                 "as.numeric(ola)" = "Wave (Numeric)",
                 "as.factor(ola)2" = "Wave 2 (ref = Wave 1)",
                 "as.factor(ola)3" = "Wave 3 (ref = Wave 1)",
                 "as.factor(ola)4" = "Wave 4 (ref = Wave 1)")

labels_full <- c("(Intercept)"      = "Intercept",
                 "as.factor(ola)2"  = "Wave 2 (ref = Wave 1)",
                 "as.factor(ola)3"  = "Wave 3 (ref = Wave 1)",
                 "as.factor(ola)4"  = "Wave 4 (ref = Wave 1)",
                 "g2"               = "Sex",
                 "g18"              = "Age",
                 "g32_1"            = "Educational level",
                 "quant_inter_group"   = "Contact quantity (between)",
                 "calidad_inter_group" = "Positive contact (between)",
                 "neg_inter_group"     = "Negative contact (between)",
                 "presn_group"         = "Injunctive norms (between)",
                 "quant_inter_cwc"     = "Contact quantity (within)",
                 "calidad_inter_cwc"   = "Positive contact (within)",
                 "neg_inter_cwc"       = "Negative contact (within)",
                 "presn_cwc"           = "Injunctive norms (within)",
                 "calidad_inter_cwc:neg_inter_cwc"     = "Negative contact x Positive contact (within)",
                 "calidad_inter_group:neg_inter_group" = "Negative contact x Positive contact (between)")

# ---------------------------------------------------------------------
# STEP 2. One function that builds a table from a list of models
#   models      = list of fitted lmer models (one per column block)
#   model_names = names shown above each pair of columns
#   labels      = one of the label vectors from Step 1
#   digits      = decimals for estimates and CIs
#   caption     = table title
# ---------------------------------------------------------------------
make_apa_table <- function(models, model_names, labels, digits = 2, caption = "") {
  k <- length(models)
  
  # 2a. For each model: estimate [95% CI] and exact p for every coefficient
  res <- lapply(seq_along(models), function(i) {
    co <- coef(summary(models[[i]]))                              # estimate, SE, df, t, p
    ci <- confint(models[[i]], parm = "beta_", method = "Wald")   # 95% CI (fixed effects)
    p  <- co[, "Pr(>|t|)"]
    out <- data.frame(
      term = rownames(co),
      b = sprintf(paste0("%.", digits, "f [%.", digits, "f, %.", digits, "f]"),
                  co[, "Estimate"], ci[, 1], ci[, 2]),
      p = ifelse(p < .001, "< .001", sub("^0", "", sprintf("%.3f", p))),  # ".045" (APA: no leading zero)
      stringsAsFactors = FALSE)
    names(out) <- c("term", paste0("b", i), paste0("p", i))
    out
  })
  
  # 2b. Put all models side by side (blank when a model lacks that term)
  tab <- Reduce(function(x, y) merge(x, y, by = "term", all = TRUE), res)
  missing <- setdiff(tab$term, names(labels))
  if (length(missing) > 0) stop("Add these terms to the labels vector: ",
                                paste(missing, collapse = ", "))
  tab <- tab[match(names(labels), tab$term), ]    # order rows as in 'labels'
  tab$term <- unname(labels)
  tab[is.na(tab)] <- ""
  
  # 2c. Fit statistics and variance components (rows under the coefficients)
  fit <- sapply(models, function(m) {
    vc <- as.data.frame(VarCorr(m))
    c(sprintf("%.2f", AIC(m)), sprintf("%.2f", BIC(m)),
      sprintf("%.2f", as.numeric(logLik(m))), nobs(m), ngrps(m),
      sprintf("%.3f", vc$vcov[1]), sprintf("%.3f", vc$vcov[2]))
  })
  fit_rows <- data.frame(term = c("AIC", "BIC", "Log likelihood", "N observations",
                                  "N participants", "Variance: Intercept", "Variance: Residual"))
  for (i in 1:k) { fit_rows[[paste0("b", i)]] <- fit[, i]; fit_rows[[paste0("p", i)]] <- "" }
  tab <- rbind(tab, fit_rows)
  
  # 2d. Format as a Word table with APA-style lines (top, under headers, bottom)
  line <- fp_border(color = "black", width = 1)
  ft <- flextable(tab) %>%
    set_header_labels(values = as.list(setNames(c("", rep(c("b [95% CI]", "p"), k)), names(tab)))) %>%
    add_header_row(values = c("", model_names), colwidths = c(1, rep(2, k))) %>%
    set_caption(caption) %>%
    border_remove() %>%
    hline_top(border = line, part = "all") %>%                       # top rule + rule under headers
    hline_bottom(border = line, part = "all") %>%                    # bottom rule
    hline(i = length(labels), border = line, part = "body") %>%      # rule above fit statistics
    align(align = "center", part = "all") %>%
    align(j = 1, align = "left", part = "all") %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 10, part = "all") %>%
    autofit()
  ft
}

# ---------------------------------------------------------------------
# STEP 3. Build the four tables (model specifications are unchanged)
# ---------------------------------------------------------------------
names_time <- c("Null model", "Linear time model", "Categorical time model")
names_full <- c("Between model", "Within model", "Full model", "Interaction model")

t2 <- make_apa_table(list(m01c, m02c, m04c), names_time, labels_time, digits = 2,
                     caption = "Table 2. Null Model and Time Specification (Non-Indigenous Sample)")
t3 <- make_apa_table(list(m01c_ind, m02c_ind, m04c_ind), names_time, labels_time, digits = 2,
                     caption = "Table 3. Null Model and Time Specification (Indigenous Sample)")
t4 <- make_apa_table(list(m6d, m3d, m9d, m9di), names_full, labels_full, digits = 3,
                     caption = "Table 4. Longitudinal Multilevel Models (Non-Indigenous Sample)")
t5 <- make_apa_table(list(m6d_ind, m3d_ind, m9d_ind, m9di_ind), names_full, labels_full, digits = 3,
                     caption = "Table 5. Longitudinal Multilevel Models (Indigenous Sample)")

# ---------------------------------------------------------------------
# STEP 4. Table notes (edit the text freely)
# ---------------------------------------------------------------------
note <- paste("Note. b = unstandardized coefficient; CI = 95% Wald confidence interval;",
              "p = exact p-value (Satterthwaite approximation).",
              "Sex: 0 = Female, 1 = Male.")

# ---------------------------------------------------------------------
# STEP 5. Export everything to one Word file (each table is editable)
# ---------------------------------------------------------------------
doc <- read_docx() %>%
  body_add_flextable(t2) %>% body_add_par(note, style = "Normal") %>% body_add_par("") %>%
  body_add_flextable(t3) %>% body_add_par(note, style = "Normal") %>% body_add_par("") %>%
  body_add_flextable(t4) %>% body_add_par(note, style = "Normal") %>% body_add_par("") %>%
  body_add_flextable(t5) %>% body_add_par(note, style = "Normal")

print(doc, target = "Output/tables_3_to_6.docx")
## Plots -----------------------------------------------------------------------

library(interplot)
plot1<-interplot(m = m9di, var1 = "neg_inter_group", var2 = "calidad_inter_group") +  # Add labels for X and Y axes
  xlab("Contact quality levels (average)") +
  ylab("Estimated Coefficient for negative contact frequency") +
  # Change the background
  theme_bw() +
  # Add the title
  ggtitle("Estimated Coefficient of negative contact frequency by contact quality levels") +
  theme(plot.title = element_text(face="bold")) +
  # Add a horizontal line at y = 0
  geom_hline(yintercept = 0, linetype = "dashed")

plot2<-interplot(m = m9di, var1 = "calidad_inter_cwc", var2 = "neg_inter_cwc") +  # Add labels for X and Y axes
  xlab("negative contact frequency change (within)") +
  ylab("Estimated Coefficient for contact quality levels change (within)") +
  #Change the background
  theme_bw() +
  #Add the title
  ggtitle("Estimated Coefficient of contact quality increase over time by negative contact frequency change over time") +
  theme(plot.title = element_text(face="bold")) +
  #Add a horizontal line at y = 0
  geom_hline(yintercept = 0, linetype = "dashed")

plot3<-interplot(m = m9di_ind, var1 = "neg_inter_group", var2 = "calidad_inter_group") +  # Add labels for X and Y axes
  xlab("Contact quality levels (average)") +
  ylab("Estimated Coefficient for negative contact frequency") +
  # Change the background
  theme_bw() +
  # Add the title
  ggtitle("Estimated Coefficient of negative contact frequency by contact quality levels") +
  theme(plot.title = element_text(face="bold")) +
  # Add a horizontal line at y = 0
  geom_hline(yintercept = 0, linetype = "dashed")

graficos <- list(plot1, plot2, plot3)
# Nombres de archivos correspondientes
nombres_archivos <- c("Output/Plot1.png", "Output/Plot2.png", "Output/Plot3_ind.png") # Añade los nombres correspondientes

# Dimensiones
width <- 38.09
height <- 18.95
units <- "cm"

# Guardar cada gráfico
for (i in 1:length(graficos)) {
  ggsave(nombres_archivos[i], plot = graficos[[i]], width = width, height = height, units = units)
}
