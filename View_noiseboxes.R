
library(pacman)
p_load(tidyverse,lubridate, readxl,here)

annotations.input<-read_csv(r"(D:\BW Aud files for characterization\Coastal Acoustic Monitoring Project - BW Audible Calls\ChedBay\ChedB_2019_01\ChedB_2019_01_Annotations.csv)") #compiled annotation csv without artifacts

data <- annotations.input

noise.boxes <- tibble(`fieldkey:`= data$`fieldkey:`,
                      Soundfile = data$Soundfile,
                      filename= data$filename,
                      Channel = data$Channel,
                      `Sampling freq (Hz)`= data$`Sampling freq (Hz)`,
                      `Latitude (deg)`=data$`Latitude (deg)`,
                      `Longitude (deg)`= data$`Longitude (deg)`,
                      `Recorder ID`= data$`Recorder ID`,
                      `Recorder depth` = data$`Recorder depth`,
                      `Start date and time (UTC)` = data$`Start date and time (UTC)`,
                      `Annotation date and time (local)` = data$`Annotation date and time (local)`,
                      `Recorder type` = data$`Recorder type`,
                      Deployment = data$Deployment,
                      Station = data$Station,
                      Operator = data$Operator,
                      `Left time (sec)` = (data$`Left time (sec)`-1)-(data$`Right time (sec)`-data$`Left time (sec)`),
                      `Right time (sec)` = data$`Left time (sec)`-1,
                      `Top freq (Hz)`=data$`Top freq (Hz)`,
                      `Bottom freq (Hz)`= data$`Bottom freq (Hz)`,
                      Species= "NOB",
                      `Call type` = "NOB",
                      `rms SPL` = data$`rms SPL`,
                      SEL =  data$SEL,
                      V23 =  data$V23,
                      V24 =  data$V24,
                      V25 = "NOB",
                      V26 =  data$V26,
                      V27 =  data$V27)

compile <- rbind(data, noise.boxes)

annotation_fill <-compile %>%
  #  select(!V24) %>% 
  mutate(filename = paste0(filename,"_chan0 annotations"),
         `Sampling freq (Hz)` = "16000.0",   # CHANGE TO THE SAMPLE RATE
         `Start date and time (UTC)` = format(`Start date and time (UTC)`,'%Y-%m-%d %H:%M:%OS3'),
         `Annotation date and time (local)` = format(`Annotation date and time (local)`,'%Y-%m-%d %H:%M:%OS3'),
         `Latitude (deg)` = "0.0",
         `Longitude (deg)` = "0.0",
         `Recorder depth` = paste0("-0.0"))

names(annotation_fill)[colnames(annotation_fill)== "V23"]<-"" #remove column name for "Help Not Requested"
names(annotation_fill)[colnames(annotation_fill)== "V25"]<-"" #remove column name for "Call Category"
names(annotation_fill)[colnames(annotation_fill)== "V26"]<-"" #remove column name for "Awesomeness"
names(annotation_fill)[colnames(annotation_fill)== "V27"]<-"" #remove column name for Something?
names(annotation_fill)[colnames(annotation_fill)== "V24"]<-"" #remove column name for Something?

annotation_fill[is.na(annotation_fill)] <- ""




anno_split<-split(annotation_fill, f=annotation_fill$filename) %>%  #split the annotation by filename
  lapply(function(x) { x["filename"] <- NULL; x })

#write individual annotations into a new folder called noise boxes with the wav files
sapply(names(anno_split), 
       function (x) write.table(anno_split[[x]], file=paste0(r"(D:\BW Aud files for characterization\Coastal Acoustic Monitoring Project - BW Audible Calls\ChedBay\ChedB_2019_01\noise boxes\)",x, ".log"),sep = "\t", row.names = FALSE, quote = FALSE))
#rename the original annotation folder as 'original annotations', then rename the noise boxes folder as 'annotations' while working with it, and reverting back to noise boxes when done