rm(list=ls())
getwd()
setwd("C:/Users/Lenovo/Desktop/Financial Inclusion")

# List of required libraries
packages <- c("readxl", "dplyr", "pivottabler", "caret", "modelsummary", 
              "sandwich", "lmtest", "plm", "AER", "tidyr","ggplot2","truncnorm")
# Load all libraries
lapply(packages, library, character.only = TRUE)

df<-as.data.frame(read_xlsx("DatabankWide.xlsx",col_names = T, sheet = 1))
df1<-df%>%select('Country name','Country Code','Year','Region',
                 'Account (% age 15+)','Owns a debit or credit card (% age 15+)',
                 'Mobile money account (% age 15+)','Borrowed any money (% age 15+)',
                 'Used a mobile phone or the internet to pay bills (% age 15+)',
                 'Saved at a financial institution (% age 15+)','Borrowed from a formal financial institution (% age 15+)',
                 'Used a debit or credit card (% age 15+)','Made or received a digital payment (% age 15+)',
                 'Saved any money (% age 15+)')

# Rename columns to remove spaces
names(df1)<-gsub(" ","_",names(df1))
df2<-df1%>%filter(Country_Code%in%c("CAN","BRA","CHN","IND","RUS","ZAF","EGY","IDN","MYS","PHL","THA","VNM","TUR","MEX","AUS","DEU","FRA","GBR","JPN","KOR","USA","AUT","CHE","SWE","ESP","SGP","NOR","NZL","NLD","ITA","DNK","BEL","ARG","ETH","IRN","ARE")& Year%in%c('2014','2017','2021'))

# Import other Response variables
Res_Var_FI<-read_xlsx("Target_Variables.xlsx",col_names = T)
Res_Var_FI_1<-Res_Var_FI%>%filter(Country_Code%in%c("CAN","BRA","CHN","IND","RUS","ZAF","EGY","IDN","MYS","PHL","THA","VNM","TUR","MEX","AUS","DEU","FRA","GBR","JPN","KOR","USA","AUT","CHE","SWE","ESP","SGP","NOR","NZL","NLD","ITA","DNK","BEL","ARG","ETH","IRN","ARE")& Year%in%c('2014','2017','2021'))
Res_Var_FI_2<-Res_Var_FI_1%>%mutate_at(c('ATMs_Per_1L_Adults','Bank_Branches_Per_1L_Adults'),as.numeric)

my_function <- function(join, df1, df2) { 
  df1 %>% left_join(df2, by = join)
}

df3<-my_function(Res_Var_FI_2,df2,join = c("Year", "Country_Code"))

# Impute missing values with the country mean
df3_imputed <- df3 %>%
  group_by(Country_Code) %>%
  mutate(ATMs_Per_1L_Adults = ifelse(is.na(ATMs_Per_1L_Adults), mean(ATMs_Per_1L_Adults, na.rm = TRUE), ATMs_Per_1L_Adults),
         Bank_Branches_Per_1L_Adults =ifelse(is.na(Bank_Branches_Per_1L_Adults), mean(Bank_Branches_Per_1L_Adults, na.rm = TRUE), Bank_Branches_Per_1L_Adults))%>%
  filter(!is.nan(ATMs_Per_1L_Adults) & !is.nan(Bank_Branches_Per_1L_Adults))%>%
  ungroup()  # Remove the grouping

## Note: USA, GBR, ETH Data is not available............


df4_imputed <- df3_imputed %>%
  group_by(Country_Code) %>%
  mutate(`Saved_at_a_financial_institution_(%_age_15+)` = ifelse(is.na(`Saved_at_a_financial_institution_(%_age_15+)`), mean(`Saved_at_a_financial_institution_(%_age_15+)`, na.rm = TRUE), `Saved_at_a_financial_institution_(%_age_15+)`),
         `Borrowed_from_a_formal_financial_institution_(%_age_15+)` =ifelse(is.na(`Borrowed_from_a_formal_financial_institution_(%_age_15+)`), mean(`Borrowed_from_a_formal_financial_institution_(%_age_15+)`, na.rm = TRUE), `Borrowed_from_a_formal_financial_institution_(%_age_15+)`),
         `Used_a_debit_or_credit_card_(%_age_15+)` = ifelse(is.na(`Used_a_debit_or_credit_card_(%_age_15+)`), mean(`Used_a_debit_or_credit_card_(%_age_15+)`, na.rm = TRUE), `Used_a_debit_or_credit_card_(%_age_15+)`),
         `Account_(%_age_15+)` = ifelse(is.na(`Account_(%_age_15+)`), mean(`Account_(%_age_15+)`, na.rm = TRUE), `Account_(%_age_15+)`),
         `Owns_a_debit_or_credit_card_(%_age_15+)` = ifelse(is.na(`Owns_a_debit_or_credit_card_(%_age_15+)`), mean(`Owns_a_debit_or_credit_card_(%_age_15+)`, na.rm = TRUE), `Owns_a_debit_or_credit_card_(%_age_15+)`),
         `Used_a_mobile_phone_or_the_internet_to_pay_bills_(%_age_15+)` = ifelse(is.na(`Used_a_mobile_phone_or_the_internet_to_pay_bills_(%_age_15+)`), mean(`Used_a_mobile_phone_or_the_internet_to_pay_bills_(%_age_15+)`, na.rm = TRUE), `Used_a_mobile_phone_or_the_internet_to_pay_bills_(%_age_15+)`),
         `Made_or_received_a_digital_payment_(%_age_15+)` = ifelse(is.na(`Made_or_received_a_digital_payment_(%_age_15+)`), mean(`Made_or_received_a_digital_payment_(%_age_15+)`, na.rm = TRUE), `Made_or_received_a_digital_payment_(%_age_15+)`))%>%
  ungroup()  # Remove the grouping

df4<-df4_imputed[,c(1:5,8:9,13:16)]


#...........PCA for AEs and EMDEs Seperately..............
df4_EMDE<-df4%>%filter(Country_Code%in%c("BRA","CHN","IND","RUS","ZAF","EGY","IDN","MYS","PHL","THA","VNM","TUR","MEX","ARG","ETH","IRN","ARE"))
df4_AE<-df4%>%filter(!Country_Code%in%c("BRA","CHN","IND","RUS","ZAF","EGY","IDN","MYS","PHL","THA","VNM","TUR","MEX","ARG","ETH","IRN","ARE"))

# use of PCA for Access and usage variables
# standardized scaling of data

scaled_data_EMDE_Access <- scale(df4_EMDE[,c(4:7)])
scaled_data_EMDE_Usage <- scale(df4_EMDE[,c(8:10)])
scaled_data_AE_Access <- scale(df4_AE[,c(4:7)])
scaled_data_AE_Usage <- scale(df4_AE[,c(8:10)])

pca_result_EMDE_access <- prcomp(scaled_data_EMDE_Access, center = TRUE, scale. = TRUE)
pca_result_EMDE_usage <- prcomp(scaled_data_EMDE_Usage, center = TRUE, scale. = TRUE)
pca_result_AE_access <- prcomp(scaled_data_AE_Access, center = TRUE, scale. = TRUE)
pca_result_AE_usage <- prcomp(scaled_data_AE_Usage, center = TRUE, scale. = TRUE)


summary(pca_result_EMDE_access)
summary(pca_result_EMDE_usage)
summary(pca_result_AE_access)
summary(pca_result_AE_usage)

# Change the sign of the loading matrices only for AEs
Loading_Matrix_EMDE_Access <- pca_result_EMDE_access$rotation
Loading_Matrix_EMDE_Usage <- pca_result_EMDE_usage$rotation
Loading_Matrix_AE_Access <- -pca_result_AE_access$rotation
Loading_Matrix_AE_Usage <- -pca_result_AE_usage$rotation

# Original PCA scores
Scores_EMDE_Access <- pca_result_EMDE_access$x
Scores_EMDE_Usage <- pca_result_EMDE_usage$x
Scores_AE_Access <- pca_result_AE_access$x
Scores_AE_Usage <- pca_result_AE_usage$x

# PCA scores after flipping the sign of the loadings for AEs
Scores_EMDE_Access_flipped <- scaled_data_EMDE_Access %*% Loading_Matrix_EMDE_Access
Scores_EMDE_Usage_flipped <- scaled_data_EMDE_Usage %*% Loading_Matrix_EMDE_Usage
Scores_AE_Access_flipped <- scaled_data_AE_Access %*% Loading_Matrix_AE_Access
Scores_AE_Usage_flipped <- scaled_data_AE_Usage %*% Loading_Matrix_AE_Usage

# Confirm the sign flip
all.equal(Scores_EMDE_Access, Scores_EMDE_Access_flipped) # Should return TRUE
all.equal(Scores_EMDE_Usage, Scores_EMDE_Usage_flipped)   # Should return TRUE
all.equal(Scores_AE_Access, -Scores_AE_Access_flipped)     # Should return TRUE
all.equal(Scores_AE_Usage, -Scores_AE_Usage_flipped)       # Should return TRUE

# Extract the first few PCs (first two from Access and Usage)
Access_EMDE_PCs<-data.frame(cbind(df4_EMDE[,1:3],Scores_EMDE_Access_flipped[,1:2]))
Usage_EMDE_PCs<-data.frame(cbind(df4_EMDE[,1:3],Scores_EMDE_Usage_flipped[,1:2]))
Access_AE_PCs<-data.frame(cbind(df4_AE[,1:3],Scores_AE_Access_flipped[,1:2]))
Usage_AE_PCs<-data.frame(cbind(df4_AE[,1:3],Scores_AE_Usage_flipped[,1:2]))



# Data compilation for the independent variables...........

#CCAF & Control variable data import  

df_CCAF<-as.data.frame(read_xlsx("Combined-Data-CCAF-All.xlsx",col_names = T))
Control_Vars_FI<-read_xlsx("Control_Variables_FI_Complete.xlsx",col_names = T)
df_CCAF_Join<-left_join(df_CCAF,Control_Vars_FI[,c(2:3,7)],by = c("Year","Country_Code"))

df_CCAF_1<-df_CCAF_Join%>%filter(Country_Code%in%c("CAN","BRA","CHN","IND","RUS","ZAF","EGY","IDN","MYS","PHL","THA","VNM","TUR","MEX","AUS","DEU","FRA","GBR","JPN","KOR","USA","AUT","CHE","SWE","ESP","SGP","NOR","NZL","NLD","ITA","DNK","BEL","ARG","ETH","IRN","ARE") & Year %in% c('2013','2016','2020'))
df_CCAF_2<-df_CCAF_1%>%group_by(Year,Country_Code)%>%summarise(Volum_USD = sum(Volum_USD),GDP_Current_US_Dollar = sum(as.numeric(GDP_Current_US_Dollar)))%>%
  mutate(Volume_as_per_GDP = (Volum_USD/GDP_Current_US_Dollar)*100)%>%
  ungroup()

#.......Change the scale of Year for merging........
df_CCAF_3<-df_CCAF_2%>%mutate('Year' = Year + 1)

Control_Vars_FI_1<-Control_Vars_FI[,-7]%>%filter(Country_Code%in%c("CAN","BRA","CHN","IND","RUS","ZAF","EGY","IDN","MYS","PHL","THA","VNM","TUR","MEX","AUS","DEU","FRA","GBR","JPN","KOR","USA","AUT","CHE","SWE","ESP","SGP","NOR","NZL","NLD","ITA","DNK","BEL","ARG","ETH","IRN","ARE")& Year %in% c('2014','2017','2021'))

# Merging Explanatory variables

df_control_var<-my_function(df_CCAF_3,Control_Vars_FI_1,join = c("Year", "Country_Code"))
df_control_var_1<-df_control_var%>% mutate_at(c('GDP_Current_US_Dollar','Domestic_Cedit_To_Private_Sector_Per_GDP',
                                                "Educational_Attainment","FDI","Real_GDP_Per_Capita","GDP_Growth",
                                                "Gini_Index","Government_Effectiveness","Inflation" ,"Literacy_Rate",
                                                "Mobile_Penetration","Regulatory_Quality","Trade_Openness","Unemployment_Rate",
                                                "Urbanization","Internet_Penetration","Education_Enrollment"), as.numeric)

df_control_var_2<-df_control_var_1[,c(1:2,5:11,13:14,16:22)]

#...........Gini Index Data Import..........

Gini_Data<-as.data.frame(read_xlsx("Gini_Complete.xlsx",col_names = T))
Gini_Data_1<-Gini_Data%>%filter(Country_Code%in%c("CAN","BRA","CHN","IND","RUS","ZAF","EGY","IDN","MYS","PHL","THA","VNM","TUR","MEX","AUS","DEU","FRA","GBR","JPN","KOR","USA","AUT","CHE","SWE","ESP","SGP","NOR","NZL","NLD","ITA","DNK","BEL","ARG","ETH","IRN","ARE") & Year %in% c('2014','2017','2021'))
df_control_var_final<-my_function(df_control_var_2,Gini_Data_1,join =c("Year", "Country_Code"))

#............Final Control Variable dataset..........

df_control_var_final_EMDE<-df_control_var_final%>%filter(Country_Code%in%c("BRA","CHN","IND","RUS","ZAF","EGY","IDN","MYS","PHL","THA","VNM","TUR","MEX","ARG","ETH","IRN","ARE"))
df_control_var_final_AE<-df_control_var_final%>%filter(!Country_Code%in%c("BRA","CHN","IND","RUS","ZAF","EGY","IDN","MYS","PHL","THA","VNM","TUR","MEX","ARG","ETH","IRN","ARE"))

#..........Final Data Preparation.......................

final_data_EMDE_access<-my_function(Access_EMDE_PCs,df_control_var_final_EMDE,join = c("Year", "Country_Code"))
final_data_EMDE_access<-final_data_EMDE_access%>%filter(Volume_as_per_GDP>0)

final_data_EMDE_Usage<-my_function(Usage_EMDE_PCs,df_control_var_final_EMDE,join = c("Year", "Country_Code"))
final_data_EMDE_Usage<-final_data_EMDE_Usage%>%filter(Volume_as_per_GDP>0)

final_data_AE_access<-my_function(Access_AE_PCs,df_control_var_final_AE,join = c("Year", "Country_Code"))
final_data_AE_access<-final_data_AE_access%>%filter(Volume_as_per_GDP>0)

final_data_AE_usage<-my_function(Usage_AE_PCs,df_control_var_final_AE,join = c("Year", "Country_Code"))
final_data_AE_usage<-final_data_AE_usage%>%filter(Volume_as_per_GDP>0)

#.............Statistical Modelling..........

# Define the variables to be used in the models
variables <- c("log(Volume_as_per_GDP)", 
               "Education_Enrollment", 
               "Mobile_Penetration", 
               "GDP_Growth","Gini_Disp",
               "Unemployment_Rate", 
               "Urbanization")

# Generalized function to run models with the given set of variables
my_function <- function(data, response, variables, effect, model, random.method = NULL) {
  # Create the formula based on the variables passed
  formula <- as.formula(paste(response, "~", paste(variables, collapse = " + ")))
  
  # Fit the panel data model using plm
  plm(formula, data = data, 
      index = c("Country_Code", "Year"), 
      effect = effect, model = model, random.method = random.method)
}

# Function to calculate robust standard errors
my_vcov_robust <- function(model) {
  vcovHC(model, type = "HC1")  # Use "HC1" for robust standard errors
}

# Function to calculate clustered standard errors (clustered by group)
my_vcov_cluster <- function(model) {
  vcovHC(model, cluster = "group", type = "HC1")  # Clustered by panel group (Country_Code)
}

# List of datasets
datasets <- list("AE_Access" = final_data_AE_access,
                 "AE_Usage" = final_data_AE_usage,
                 "EMDE_Access" = final_data_EMDE_access, 
                 "EMDE_Usage" = final_data_EMDE_Usage)

# List of response variables
responses <- c("PC1", "PC2")

# Function to run the specific models with the required variable combinations
run_models_with_custom_variable_combinations <- function(datasets, responses, variables) {
  results <- list()
  vcov_list_default <- list()   # List to store default standard errors
  vcov_list_robust <- list()    # List to store robust standard errors
  vcov_list_clustered <- list() # List to store clustered standard errors
  
  for (response in responses) {
    for (dataset_name in names(datasets)) {
      data <- datasets[[dataset_name]]
      
      # Define the variable combinations for each model
      model1_vars <- variables[1:5]      # First 5 variables
      model2_vars <- variables[1:6]      # First 6 variables
      model3_vars <- c(variables[1:5], variables[7])  # First 5 and 7th variable, excluding the 6th
      model4_vars <- variables           # All variables
      
# Fit models for pooled OLS, FE, and RE for each variable combination
for (i in 1:4) {
        current_vars <- get(paste0("model", i, "_vars")) # Get the correct variable set
        
# Model names
model_name_pooled <- paste("pooled", dataset_name, response, i, sep = "_")
model_name_fe <- paste("FE", dataset_name, response, i, sep = "_")
model_name_re <- paste("RE", dataset_name, response, i, sep = "_")
        
# Fit models
pooled_model <- my_function(data = data, response = response, variables = current_vars, effect = NULL, model = "pooling")
fe_model <- my_function(data = data, response = response, variables = current_vars, effect = "twoway", model = "within")
re_model <- my_function(data = data, response = response, variables = current_vars, effect = "twoway", model = "random", random.method = 'amemiya')
        
# Store models
results[[model_name_pooled]] <- pooled_model
results[[model_name_fe]] <- fe_model
results[[model_name_re]] <- re_model
        
# Default standard errors (NULL for default)
vcov_list_default[[model_name_pooled]] <- NULL
vcov_list_default[[model_name_fe]] <- NULL
vcov_list_default[[model_name_re]] <- NULL
        
# Calculate robust standard errors
vcov_list_robust[[model_name_pooled]] <- my_vcov_robust(pooled_model)
vcov_list_robust[[model_name_fe]] <- my_vcov_robust(fe_model)
vcov_list_robust[[model_name_re]] <- my_vcov_robust(re_model)
        
# Calculate clustered standard errors
vcov_list_clustered[[model_name_pooled]] <- my_vcov_cluster(pooled_model)
vcov_list_clustered[[model_name_fe]] <- my_vcov_cluster(fe_model)
vcov_list_clustered[[model_name_re]] <- my_vcov_cluster(re_model)
        
# Perform pFtest and Hausman test only on the final model with all variables
if (i == 4) {
          pFtest_result <- pFtest(fe_model, pooled_model)
          print(paste("pFtest result for", dataset_name, response, "with all variables", "FE-OLS"))
          print(pFtest_result)
          
          hausman_result <- phtest(fe_model, re_model)
          print(paste("Hausman test result for", dataset_name, response, "with all variables", "FE-RE"))
          print(hausman_result)
        }
      }
    }
  }
  
return(list(models = results, 
              vcovs_default = vcov_list_default, 
              vcovs_robust = vcov_list_robust, 
              vcovs_clustered = vcov_list_clustered))
}

# Run the models for both response variables with the defined variable combinations
model_results <- run_models_with_custom_variable_combinations(datasets, responses, variables)

# Extract models and vcov matrices for different standard errors
models <- model_results$models
vcovs_default <- model_results$vcovs_default
vcovs_robust <- model_results$vcovs_robust
vcovs_clustered <- model_results$vcovs_clustered

# Ensure that the model names and vcov list names match
all(names(models) == names(vcovs_default))
all(names(models) == names(vcovs_robust))
all(names(models) == names(vcovs_clustered))

# Notes for summary table
note <- c(
  "Notes: Standard errors are in brackets.",
  "***Significant at the 1 percent level.", 
  "**Significant at the 5 percent level.",
  "*Significant at the 10 percent level."
)

# Summarizing models for each response variable using modelsummary for different standard errors
# Default standard errors
msummary(models, 
         stars = c('*' = .1, '**' = 0.05, '***' = .01),
         estimate = "{estimate}{stars}",
         statistic = "[{std.error}]",
         gof_omit = 'AIC|BIC|RMSE|Within|Std.Errors|FE',
         notes = c(note, "Default standard errors"))

# Robust standard errors
msummary(models, 
         stars = c('*' = .1, '**' = 0.05, '***' = .01),
         estimate = "{estimate}{stars}",
         statistic = "[{std.error}]",
         gof_omit = 'AIC|BIC|RMSE|Within|Std.Errors|FE',
         vcov = vcovs_robust,  # Robust standard errors
         notes = c(note, "Robust standard errors"))

# Clustered standard errors
msummary(models, 
         stars = c('*' = .1, '**' = 0.05, '***' = .01),
         estimate = "{estimate}{stars}",
         statistic = "[{std.error}]",
         gof_omit = 'AIC|BIC|RMSE|Within|Std.Errors|FE',
         vcov = vcovs_clustered,  # Clustered standard errors
         notes = c(note, "Clustered standard errors"))


#..........Correlation Matrix b/w PCs.......

Access_PC1 <- final_data_access[,4]
Access_PC2 <- final_data_access[,5]
Usage_PC1 <- final_data_usage[,4]
df<-cbind(Access_PC1,Access_PC2,Usage_PC1)
cor(df)


#................Wild Bootstrapping for all models .................
final_data_EMDE_access_1<-final_data_EMDE_access[,c(1:6,12,15,18:19,21,23)]
final_data_EMDE_Usage_1<-final_data_EMDE_Usage[,c(1:6,12,15,18:19,21,23)]
final_data_AE_access_1<-final_data_AE_access[,c(1:6,12,15,18:19,21,23)]
final_data_AE_usage_1<-final_data_AE_usage[,c(1:6,12,15,18:19,21,23)]

final_data_EMDE_access_BRICS_Asean<-final_data_EMDE_access_1%>%filter(Country_Code%in%c("BRA","CHN","IND","RUS","ZAF","IDN","THA","VNM","MYS","PHL"))
final_data_EMDE_Usage_BRICS_Asean<-final_data_EMDE_Usage_1%>%filter(Country_Code%in%c("BRA","CHN","IND","RUS","ZAF","IDN","THA","VNM","MYS","PHL"))


# Define the wild bootstrap procedure with significance levels
wild_bootstrap <- function(dataset, response_var, model_type, variables, effect = NULL, random_method = NULL, B = 999) {
  
# Clean the data: keep only complete cases for relevant columns
dataset_clean <- dataset[complete.cases(dataset), ]
  
# Create the formula dynamically based on the variables passed
formula <- as.formula(paste(response_var, "~", paste(variables, collapse = " + ")))
  
# Fit the model based on model_type and specified effect/random_method
if (model_type == "within") {
    model <- plm(formula, data = dataset_clean, model = model_type, index = c("Country_Code", "Year"), effect = effect)
  } else if (model_type == "random") {
    model <- plm(formula, data = dataset_clean, model = model_type, index = c("Country_Code", "Year"), effect = effect, random.method = random_method)
  } else {
    model <- plm(formula, data = dataset_clean, model = model_type, index = c("Country_Code", "Year"))
  }
  
# Number of bootstrap samples
boot_results <- matrix(NA, nrow = B, ncol = length(coef(model)))
colnames(boot_results) <- names(coef(model))
  
# Initialize storage for R-squared, Adjusted R-squared, and number of observations
r_squared <- numeric(B)
adj_r_squared <- numeric(B)
n_obs <- numeric(B)
  
# Extract residuals and fitted values from the model
residuals_model <- residuals(model)
fitted_model <- fitted(model)
  
# Wild bootstrap procedure
set.seed(123)  # For reproducibility
for (b in 1:B) {
    # Assign truncated N(0,1) weights within clusters
    weights <- ave(residuals_model, dataset_clean$Country_Code, 
                   FUN = function(x) {
                     rtruncnorm(length(x), a = -3, b = 3, mean = 0, sd = 1) # Truncate at [-3, 3]
                   })
    
    # Create bootstrapped residuals
    boot_residuals <- residuals_model * weights
    
    # Create new dependent variable
    y_boot <- fitted_model + boot_residuals
    
    # Fit the model on bootstrapped data
    boot_model <- plm(as.formula(paste("y_boot ~", paste(variables, collapse = " + "))), 
                      data = dataset_clean, 
                      model = model_type, 
                      index = c("Country_Code", "Year"),
                      effect = if (model_type == "within" || model_type == "random") effect else NULL,
                      random.method = if (model_type == "random") random_method else NULL)
    
    # Store bootstrap estimates
    boot_results[b, ] <- coef(boot_model)
    
    # Try to calculate R-squared and Adjusted R-squared, handle errors or absence of these values
    model_summary <- summary(boot_model)
    
    if ("r.squared" %in% names(model_summary)) {
      r_squared[b] <- model_summary$r.squared
    } else {
      r_squared[b] <- NA  # Set to NA if not available
    }
    
    if ("adj.r.squared" %in% names(model_summary)) {
      adj_r_squared[b] <- model_summary$adj.r.squared
    } else {
      adj_r_squared[b] <- NA  # Set to NA if not available
    }
    
    # Store the number of observations (same for all bootstrap iterations)
    n_obs[b] <- nobs(boot_model)
  }
  
# Compute bootstrapped standard errors and confidence intervals
boot_se <- apply(boot_results, 2, sd)
boot_mean <- apply(boot_results, 2, mean)
  
# Calculate p-values based on bootstrapped standard errors
p_values <- 2 * (1 - pnorm(abs(boot_mean / boot_se)))  # Two-tailed p-values
  
# Compute average R-squared, Adjusted R-squared, and number of observations (excluding NA values)
avg_r_squared <- mean(r_squared, na.rm = TRUE)
avg_adj_r_squared <- mean(adj_r_squared, na.rm = TRUE)
avg_n_obs <- mean(n_obs, na.rm = TRUE)
  
# Create a summary table for this model
results_df <- data.frame(
    Model = model_type,
    Coefficients = coef(model),
    'Bootstrapped Mean' = boot_mean,
    `Bootstrapped SE` = boot_se,
    `P-Value` = p_values,
    `Avg R-Squared` = avg_r_squared,
    `Avg Adjusted R-Squared` = avg_adj_r_squared,
    `Avg Number of Obs` = avg_n_obs
  )
  
  return(results_df)
}

# List of datasets and response variables
#datasets <- list(final_data_EMDE_access_1, final_data_EMDE_Usage_1, final_data_AE_access_1, final_data_AE_usage_1)
#dataset_names <- c("final_data_EMDE_access_1", "final_data_EMDE_Usage_1", "final_data_AE_access_1", "final_data_AE_usage_1")

#...........................OR..........................

datasets <- list(final_data_EMDE_access_BRICS_Asean, final_data_EMDE_Usage_BRICS_Asean)
dataset_names <- c("final_data_EMDE_access_BRICS_Asean", "final_data_EMDE_Usage_BRICS_Asean")


response_vars <- c("PC1", "PC2")
models <- c("pooling","within","random")

# Define the variables to iterate through
base_variables <- c("log(Volume_as_per_GDP)", "Education_Enrollment", "Mobile_Penetration", 
                    "GDP_Growth", "Gini_Disp")
additional_variable_1 <- c("Unemployment_Rate")
additional_variable_2 <- c("Urbanization")

# Initialize an empty list to store all results
all_results <- list()

# Loop over each dataset and response variable
for (i in 1:length(datasets)) {
  for (resp in response_vars) {
    for (model in models) {
      # First iteration: Base variables
      result1 <- wild_bootstrap(datasets[[i]], resp, model_type = model, variables = base_variables, effect = "twoway", random_method = "amemiya")
      result1$Dataset <- dataset_names[i]
      result1$Response_Var <- resp
      all_results[[length(all_results) + 1]] <- result1
      
      # Second iteration: Base variables + Unemployment_Rate
      result2 <- wild_bootstrap(datasets[[i]], resp, model_type = model, variables = c(base_variables, additional_variable_1), effect = "twoway", random_method = "amemiya")
      result2$Dataset <- dataset_names[i]
      result2$Response_Var <- resp
      all_results[[length(all_results) + 1]] <- result2
      
      # Third iteration: Base variables + Urbanization (remove Unemployment_Rate)
      result3 <- wild_bootstrap(datasets[[i]], resp, model_type = model, variables = c(base_variables, additional_variable_2), effect = "twoway", random_method = "amemiya")
      result3$Dataset <- dataset_names[i]
      result3$Response_Var <- resp
      all_results[[length(all_results) + 1]] <- result3
      
      # Fourth iteration: All variables
      result4 <- wild_bootstrap(datasets[[i]], resp, model_type = model, variables = c(base_variables, additional_variable_1, additional_variable_2), effect = "twoway", random_method = "amemiya")
      result4$Dataset <- dataset_names[i]
      result4$Response_Var <- resp
      all_results[[length(all_results) + 1]] <- result4
    }
  }
}

# Combine all results into a single table
final_results <- do.call(rbind, all_results)

# Display the results
print(final_results)

# Export the results to Excel or CSV
write.csv(final_results, "Wild_Bootstrapping_BRICS-ASEAN-Test.csv", row.names = TRUE)



#..............Summary statistic...............

library(vtable)

# Print summary table to the console without saving to a file
st(df_control_var_final_AE, 
   summ = list(c('notNA(x)', 'mean(x)', 'median(x)', 'sd(x)')),
   summ.names = list(c('N', 'Mean', 'Median', 'Std. Dev.')))
st(df_control_var_final_EMDE, 
   summ = list(c('notNA(x)', 'mean(x)', 'median(x)', 'sd(x)')),
   summ.names = list(c('N', 'Mean', 'Median', 'Std. Dev.')))

st(df4_AE, 
   summ = list(c('notNA(x)', 'mean(x)', 'median(x)', 'sd(x)')),
   summ.names = list(c('N', 'Mean', 'Median', 'Std. Dev.')))
st(df4_EMDE, 
   summ = list(c('notNA(x)', 'mean(x)', 'median(x)', 'sd(x)')),
   summ.names = list(c('N', 'Mean', 'Median', 'Std. Dev.')))

#...........Correlation Matrix..........

# Combine the relevant columns into a single data frame
combined_data_EMDE <- data.frame(
  Access_EMDE_PC1 = pca_result_EMDE_access$x[,1],
  Access_EMDE_PC2 = pca_result_EMDE_access$x[,2],
  Usage_EMDE_PC1 = pca_result_EMDE_usage$x[,1],
  Usage_EMDE_PC2 = pca_result_EMDE_usage$x[,2]
)
correlation_matrix_EMDE <- cor(combined_data_EMDE)
# View the correlation matrix
View(round(correlation_matrix_EMDE,2))

# Alternatively, print the correlation matrix
print(correlation_matrix)



# Combine the relevant columns into a single data frame
combined_data_AE <- data.frame(
  Access_AE_PC1 = pca_result_AE_access$x[,1],
  Access_AE_PC2 = pca_result_AE_access$x[,2],
  Usage_AE_PC1 = pca_result_AE_usage$x[,1],
  Usage_AE_PC2 = pca_result_AE_usage$x[,2]
)
correlation_matrix_AE <- cor(combined_data_AE)
# View the correlation matrix
View(round(correlation_matrix_AE,2))

# Alternatively, print the correlation matrix
print(correlation_matrix)

#Correlation tables b/w control variables....

Corr_Matrix_EMDE_Access<-cor(final_data_EMDE_access[,c(6,8,10:20,21,23)],use = "pairwise.complete.obs")
Corr_Matrix_AE_Access<-cor(final_data_AE_access[,c(6,8,10:20,21,23)],use = "pairwise.complete.obs")

View(Corr_Matrix_EMDE_Access)
View(Corr_Matrix_AE_Access)

#Correlation Matrix Response Variables......
Corr_Matrix_EMDE<-cor(df4_EMDE[,c(4:10)],use = "pairwise.complete.obs")
Corr_Matrix_AE<-cor(df4_AE[,c(4:10)],use = "pairwise.complete.obs")
View(Corr_Matrix_EMDE)
View(Corr_Matrix_AE)

# Correlation Matrix b/w PCs and original Variables

Corr_Matrix_AE_Access_PCs_Repsonse_Var <- cor(pca_result_AE_access$x[,1:2],df4_AE[,4:7])
Corr_Matrix_EMDE_Access_PCs_Repsonse_Var <- cor(pca_result_EMDE_access$x[,1:2],df4_EMDE[,4:7])
Corr_Matrix_AE_Usage_PCs_Repsonse_Var <- cor(pca_result_AE_usage$x[,1:2],df4_AE[,8:10])
Corr_Matrix_EMDE_Usage_PCs_Repsonse_Var <- cor(pca_result_EMDE_usage$x[,1:2],df4_EMDE[,8:10])

View(Corr_Matrix_AE_Access_PCs_Repsonse_Var)
View(Corr_Matrix_EMDE_Access_PCs_Repsonse_Var)
View(Corr_Matrix_AE_Usage_PCs_Repsonse_Var)
View(Corr_Matrix_EMDE_Usage_PCs_Repsonse_Var)


#..................Robustness Check................

df4_EMDE_1<-df4_EMDE
df4_AE_1<-df4_AE

names(df4_EMDE_1)[6:10] <- c("Account_age_15_plus", 
                           "Owns_debit_or_credit_card_age_15_plus", 
                           "Saved_at_financial_institution_age_15_plus", 
                           "Borrowed_from_formal_financial_institution_age_15_plus",
                           "Used_debit_or_credit_card_age_15_plus")
names(df4_AE_1)[6:10] <- c("Account_age_15_plus", 
                           "Owns_debit_or_credit_card_age_15_plus", 
                           "Saved_at_financial_institution_age_15_plus", 
                           "Borrowed_from_formal_financial_institution_age_15_plus",
                           "Used_debit_or_credit_card_age_15_plus")

EMDE_Access_Original_Var<-my_function(df4_EMDE_1[,1:7],df_control_var_final_EMDE,join = c("Year", "Country_Code"))
EMDE_Access_Original_Var<-EMDE_Access_Original_Var%>%filter(Volume_as_per_GDP>0)

EMDE_Usage_Original_Var<-my_function(df4_EMDE_1[,c(1:3,8:10)],df_control_var_final_EMDE,join = c("Year", "Country_Code"))
EMDE_Usage_Original_Var<-EMDE_Usage_Original_Var%>%filter(Volume_as_per_GDP>0)

AE_Access_Original_Var<-my_function(df4_AE_1[,1:7],df_control_var_final_AE,join = c("Year", "Country_Code"))
AE_Access_Original_Var<-AE_Access_Original_Var%>%filter(Volume_as_per_GDP>0)

AE_usage_Original_Var<-my_function(df4_AE_1[,c(1:3,8:10)],df_control_var_final_AE,join = c("Year", "Country_Code"))
AE_usage_Original_Var<-AE_usage_Original_Var%>%filter(Volume_as_per_GDP>0)



# Filter datasets
EMDE_Access_Original_Var_1 <- EMDE_Access_Original_Var[, c(1:8, 14, 17, 20:21, 23, 25)]
EMDE_Usage_Original_Var_1 <- EMDE_Usage_Original_Var[, c(1:7, 13, 16, 19:20, 22, 24)]
AE_Access_Original_Var_1 <- AE_Access_Original_Var[, c(1:8, 14, 17, 20:21, 23, 25)]
AE_usage_Original_Var_1 <- AE_usage_Original_Var[, c(1:7, 13, 16, 19:20, 22, 24)]

# Wild bootstrap function for Fixed Effects
wild_bootstrap_fixed_effects <- function(dataset, response_var, variables, B = 999) {
  
  dataset_clean <- dataset[complete.cases(dataset), ]
  
  # Create the formula dynamically
  formula <- as.formula(paste(response_var, "~", paste(variables, collapse = " + ")))
  
  # Fit the Fixed Effects model
  model <- plm(formula, data = dataset_clean, model = "within", index = c("Country_Code", "Year"), effect = "twoway")
  
  boot_results <- matrix(NA, nrow = B, ncol = length(coef(model)))
  colnames(boot_results) <- names(coef(model))
  
  r_squared <- numeric(B)
  adj_r_squared <- numeric(B)
  n_obs <- numeric(B)
  
  residuals_model <- residuals(model)
  fitted_model <- fitted(model)
  
  set.seed(123)
    for (b in 1:B) {
      # Assign truncated N(0,1) weights within clusters
      weights <- ave(residuals_model, dataset_clean$Country_Code, 
                     FUN = function(x) {
                       rtruncnorm(length(x), a = -3, b = 3, mean = 0, sd = 1) # Truncate at [-3, 3]
                     })
    boot_residuals <- residuals_model * weights
    y_boot <- fitted_model + boot_residuals
    
    boot_model <- plm(as.formula(paste("y_boot ~", paste(variables, collapse = " + "))), 
                      data = dataset_clean, 
                      model = "within", 
                      index = c("Country_Code", "Year"),
                      effect = "twoway")
    
    boot_results[b, ] <- coef(boot_model)
    model_summary <- summary(boot_model)
    r_squared[b] <- if ("r.squared" %in% names(model_summary)) model_summary$r.squared else NA
    adj_r_squared[b] <- if ("adj.r.squared" %in% names(model_summary)) model_summary$adj.r.squared else NA
    n_obs[b] <- nobs(boot_model)
  }
  
  boot_se <- apply(boot_results, 2, sd)
  boot_mean <- apply(boot_results, 2, mean)
  p_values <- 2 * (1 - pnorm(abs(boot_mean / boot_se)))
  
  avg_r_squared <- mean(r_squared, na.rm = TRUE)
  avg_adj_r_squared <- mean(adj_r_squared, na.rm = TRUE)
  avg_n_obs <- mean(n_obs, na.rm = TRUE)
  
  results_df <- data.frame(
    Response_Var = response_var,
    Coefficients = coef(model),
    `Bootstrapped Mean` = boot_mean,
    `Bootstrapped SE` = boot_se,
    `P-Value` = p_values,
    `Avg R-Squared` = avg_r_squared,
    `Avg Adjusted R-Squared` = avg_adj_r_squared,
    `Avg Number of Obs` = avg_n_obs
  )
  
  return(results_df)
}

# Define datasets and response variables
datasets <- list(
  EMDE_Access_Original_Var_1 = list(dataset = EMDE_Access_Original_Var_1, response_vars = c("Account_age_15_plus", "ATMs_Per_1L_Adults")),
  EMDE_Usage_Original_Var_1 = list(dataset = EMDE_Usage_Original_Var_1, response_vars = c("Borrowed_from_formal_financial_institution_age_15_plus", "Saved_at_financial_institution_age_15_plus")),
  AE_Access_Original_Var_1 = list(dataset = AE_Access_Original_Var_1, response_vars = c("Account_age_15_plus", "ATMs_Per_1L_Adults")),
  AE_usage_Original_Var_1 = list(dataset = AE_usage_Original_Var_1, response_vars = c("Borrowed_from_formal_financial_institution_age_15_plus", "Saved_at_financial_institution_age_15_plus"))
)

base_variables <- c("log(Volume_as_per_GDP)", "Education_Enrollment", "Mobile_Penetration", "GDP_Growth", "Gini_Disp")
additional_variable_1 <- c("Unemployment_Rate")
additional_variable_2 <- c("Urbanization")

# Store results
all_results <- list()

# Loop through datasets and response variables
for (dataset_name in names(datasets)) {
  dataset_info <- datasets[[dataset_name]]
  dataset <- dataset_info$dataset
  response_vars <- dataset_info$response_vars
  
  for (response_var in response_vars) {
    # Base model
    result1 <- wild_bootstrap_fixed_effects(dataset, response_var, variables = base_variables)
    result1$Dataset <- dataset_name  # Assign dataset name to all rows
    all_results[[length(all_results) + 1]] <- result1
    
    # Model with additional variable 1
    result2 <- wild_bootstrap_fixed_effects(dataset, response_var, variables = c(base_variables, additional_variable_1))
    result2$Dataset <- dataset_name
    all_results[[length(all_results) + 1]] <- result2
    
    # Model with additional variable 2
    result3 <- wild_bootstrap_fixed_effects(dataset, response_var, variables = c(base_variables, additional_variable_2))
    result3$Dataset <- dataset_name
    all_results[[length(all_results) + 1]] <- result3
    
    # Model with all additional variables
    result4 <- wild_bootstrap_fixed_effects(dataset, response_var, variables = c(base_variables, additional_variable_1, additional_variable_2))
    result4$Dataset <- dataset_name
    all_results[[length(all_results) + 1]] <- result4
  }
}

# Combine results
final_results <- do.call(rbind, all_results)

# View results
print(final_results)


# Export the results to Excel or CSV
write.csv(final_results, "Wild_Bootstrapping_Original_Var_Test.csv", row.names = TRUE)



#..............Panel Unit Root Test.............
library(tseries)

# Convert to pdata.frame
panel_data <- pdata.frame(final_data_EMDE_access_1, index = c("Country_Code", "Year"))
summary(panel_data)
sum(is.na(panel_data$Volume_as_per_GDP))

llc_test <- purtest(panel_data$Volume_as_per_GDP, test = "invnormal",lags = 1)
summary(ips_test)


# Export the results to Excel or CSV
write.csv(AE_Access_Original_Var, "AE_Access_Original_Var_Graph.csv", row.names = TRUE)
write.csv(AE_usage_Original_Var, "AE_usage_Original_Var_Graph.csv", row.names = TRUE)
write.csv(EMDE_Access_Original_Var, "EMDE_Access_Original_Var_Graph.csv", row.names = TRUE)
write.csv(EMDE_Usage_Original_Var, "EMDE_Usage_Original_Var_Graph.csv", row.names = TRUE)


