#### CODE FOR SELECTION OF FACE STIMULI 


#### THIS DOCUMENT:
### preparations (library loading, download & import)
### calculate SE 
### run meta-analyses 
### identify pictures 


### preparations
#####

## Library Loading
packages <- c("dplyr", 
              "metafor",
              "readxl",
              "utils")

## check, whether library already installed or not - install and load as needed:
apply(as.matrix(packages), MARGIN = 1, FUN = function(x) {
  
  pkg_avail <- nzchar(system.file(package = x))   # check if library is installed on system
  
  if(pkg_avail){
    require(x, character.only = TRUE)             # load the library, if already installed
    
  }else{
    install.packages(x)                           # install the library, if missing
    require(x, character.only = TRUE)             # load after installation
  }
})
rm(packages)


## download file 
utils::download.file(url = "https://faces.mpdl.mpg.de/static/docs/Appendix_%20PerceivedFaceAttractiveness.xlsx", 
                     destfile = file.path(getwd(), 
                                          "PerceivedFaceAttractiveness.xlsx"))
## import file 
FACES_ratings_neutral <- readxl::read_xlsx(path = "PerceivedFaceAttractiveness.xlsx", 
                                           sheet = 1)
FACES_ratings_happy <- readxl::read_xlsx(path = "PerceivedFaceAttractiveness.xlsx", 
                                         sheet = 2)

##### 

### calculate SE 
#####

## sample sizes as detailed in Ebner et al. 2018

## young: 52 (f: 48%)
# young f: 25
round(52*.48, digits = 0)
# young m: 27
round(52*(1-.48), digits = 0)

## middle: 51 (f: 51%)
# middle f: 26
round(51*.51, digits = 0)
# middle m: 25
round(51*(1-.51), digits = 0)

## old: 51 (f: 53%)
# old f: 27
round(51*.53, digits = 0)
# old m: 24
round(51*(1-.53), digits = 0)

## store sample sizes for calculations of SE 
n_raters <- c(round(52*.48, digits = 0), 
              round(52*(1-.48), digits = 0), 
              round(51*.51, digits = 0), 
              round(51*(1-.51), digits = 0), 
              round(51*.53, digits = 0), 
              round(51*(1-.53), digits = 0))

## NEUTRAL: select SD data
SD_cols <- FACES_ratings_neutral %>% 
  dplyr::select(dplyr::starts_with("SD")) %>% 
  as.data.frame()

## NEUTRAL: calculate SE (SD/sqrt(n-1))
SE_list <- lapply(
  1:ncol(SD_cols), 
  function(col_number){
    SD_cols[,names(SD_cols)[col_number]] / sqrt(n_raters[col_number]-1)
  }
)

## NEUTRAL: store as df
SE_df <- as.data.frame(do.call(cbind, SE_list))
names(SE_df) <- c("SE_ym", "SE_yf", "SE_mm", "SE_mf", "SE_om", "SE_of")

## NEUTRAL: add to existing df 
all_NEUTRAL <- cbind(FACES_ratings_neutral, SE_df)

## HAPPY: select SD data
SD_cols <- FACES_ratings_happy %>% 
  dplyr::select(dplyr::starts_with("SD")) %>% 
  as.data.frame()

## HAPPY: calculate SE (SD/sqrt(n-1))
SE_list <- lapply(
  1:ncol(SD_cols), 
  function(col_number){
    SD_cols[,names(SD_cols)[col_number]] / sqrt(n_raters[col_number]-1)
  }
)

## HAPPY: store as df
SE_df <- as.data.frame(do.call(cbind, SE_list))
names(SE_df) <- c("SE_ym", "SE_yf", "SE_mm", "SE_mf", "SE_om", "SE_of")

## HAPPY: add to existing df 
all_HAPPY <- cbind(FACES_ratings_happy, SE_df)

## select data 
YF_neutral <- all_NEUTRAL %>% 
  dplyr::filter(`Face Age` == "young") %>% 
  dplyr::filter(`Face Gender` == "Female")
YM_neutral <- all_NEUTRAL %>% 
  dplyr::filter(`Face Age` == "young") %>% 
  dplyr::filter(`Face Gender` == "Male")
MF_neutral <- all_NEUTRAL %>% 
  dplyr::filter(`Face Age` == "middleaged") %>% 
  dplyr::filter(`Face Gender` == "Female")
MM_neutral <- all_NEUTRAL %>% 
  dplyr::filter(`Face Age` == "middleaged") %>% 
  dplyr::filter(`Face Gender` == "Male")
OF_neutral <- all_NEUTRAL %>% 
  dplyr::filter(`Face Age` == "older") %>% 
  dplyr::filter(`Face Gender` == "Female")
OM_neutral <- all_NEUTRAL %>% 
  dplyr::filter(`Face Age` == "older") %>% 
  dplyr::filter(`Face Gender` == "Male")

YF_happy <- all_HAPPY %>% 
  dplyr::filter(`Face Age` == "young") %>% 
  dplyr::filter(`Face Gender` == "Female")
YM_happy <- all_HAPPY %>% 
  dplyr::filter(`Face Age` == "young") %>% 
  dplyr::filter(`Face Gender` == "Male")
MF_happy <- all_HAPPY %>% 
  dplyr::filter(`Face Age` == "middleaged") %>% 
  dplyr::filter(`Face Gender` == "Female")
MM_happy <- all_HAPPY %>% 
  dplyr::filter(`Face Age` == "middleaged") %>% 
  dplyr::filter(`Face Gender` == "Male")
OF_happy <- all_HAPPY %>% 
  dplyr::filter(`Face Age` == "older") %>% 
  dplyr::filter(`Face Gender` == "Female")
OM_happy <- all_HAPPY %>% 
  dplyr::filter(`Face Age` == "older") %>% 
  dplyr::filter(`Face Gender` == "Male")


#####

### run meta-analyses 
#####

## define custom function to apply across datasets
analysis_fun <- function(dataset){
  
  MA_results <- lapply(
    1:nrow(dataset), 
    function(picture_ID){
      
      ID_data <- dataset[picture_ID,]
      
      MA <- metafor::rma(yi = unlist(ID_data[,grep(pattern = "Mean_", x = names(ID_data))]), 
                         sei = unlist(ID_data[,grep(pattern = "SE_", x = names(dataset))]), 
                         method = "REML")
      
      data.frame(
        b = summary(MA)$b, 
        tau = sqrt(summary(MA)$tau2)
      )
      
    }
  )
  ## create a df from list of df 
  MA_results_df <- do.call(rbind, MA_results)
  ## add meta-analytic results to the df 
  dataset$MA_mean_ratings <- MA_results_df$b
  dataset$MA_tau_ratings <- MA_results_df$tau
  ## add rating ranks 
  dataset$rating_mean_ranks <- rank(dataset$MA_mean_ratings)
  dataset$median_tau <- rep(median(dataset$MA_tau_ratings), times = nrow(dataset))
  
  ## output 
  dataset
  
}

YF_neutral <- analysis_fun(dataset = YF_neutral)
YM_neutral <- analysis_fun(dataset = YM_neutral)
MF_neutral <- analysis_fun(dataset = MF_neutral)
MM_neutral <- analysis_fun(dataset = MM_neutral)
OF_neutral <- analysis_fun(dataset = OF_neutral)
OM_neutral <- analysis_fun(dataset = OM_neutral)

YF_happy <- analysis_fun(dataset = YF_happy)
YM_happy <- analysis_fun(dataset = YM_happy)
MF_happy <- analysis_fun(dataset = MF_happy)
MM_happy <- analysis_fun(dataset = MM_happy)
OF_happy <- analysis_fun(dataset = OF_happy)
OM_happy <- analysis_fun(dataset = OM_happy)

##### 

### identify pictures 

## check agreement across raters 

check_tau <- data.frame(
  category = c(
    "YF_neutral", 
    "YM_neutral", 
    "MF_neutral", 
    "MM_neutral", 
    "OF_neutral", 
    "OM_neutral", 
    "YF_happy", 
    "YM_happy", 
    "MF_happy", 
    "MM_happy", 
    "OF_happy", 
    "OM_happy"
  ), 
  tau = c(unique(YF_neutral$median_tau), 
          unique(YM_neutral$median_tau), 
          unique(MF_neutral$median_tau), 
          unique(MM_neutral$median_tau), 
          unique(OF_neutral$median_tau), 
          unique(OM_neutral$median_tau), 
          unique(YF_happy$median_tau),
          unique(YM_happy$median_tau),
          unique(MF_happy$median_tau),
          unique(MM_happy$median_tau),
          unique(OF_happy$median_tau),
          unique(OM_happy$median_tau))
)

## inspect results
# View(check_tau) # raters agreed most on YF faces

## choose between happy / neutral based on the range 
range_data <- data.frame(
  category = c(
    "YF_neutral", 
    "YF_happy"
  ), 
  range = c(
    # netrual
    YF_neutral[YF_neutral$rating_mean_ranks == nrow(YF_neutral),]$MA_mean_ratings - 
      YF_neutral[YF_neutral$rating_mean_ranks == 1,]$MA_mean_ratings, 
    # happy
    YF_happy[YF_happy$rating_mean_ranks == nrow(YF_happy),]$MA_mean_ratings - 
      YF_happy[YF_happy$rating_mean_ranks == 1,]$MA_mean_ratings
  )
)
range_data %>% 
  dplyr::filter(range == max(range_data$range)) %>% 
  dplyr::select(category) # range is larger for YF_neutral


## least attractive:
YF_neutral %>% dplyr::filter(rating_mean_ranks == 1)

## 33.33%
YF_neutral %>% dplyr::filter(rating_mean_ranks == round(nrow(YF_neutral) * 0.3333, 0))

## 66.67%
YF_neutral %>% dplyr::filter(rating_mean_ranks == round(nrow(YF_neutral) * 0.6667, 0))

## most attractive:
YF_neutral %>% dplyr::filter(rating_mean_ranks == nrow(YF_neutral))

