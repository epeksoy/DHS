
setwd("~/rolling.classify") # Set the working directory

########################## 3.1 ROLLING CLASSIFY METHOD ############################

rolling.classify(write.png.file = TRUE, classification.method = "nsc", mfw=100,
                 training.set.sampling = "normal.sampling", slice.size = 500, slice.overlap = 450) 

########################## 3.2 ROLLING DELTA METHOD ############################
rolling.delta()
