##new
OrgImgPathname <- "C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/orthofoto/udpakket_GEODKO"
f7 <- "2025_1km_6316_560.tfw" #pixel size=0.125m
setwd(OrgImgPathname)
trans_param <- read.table(f7)
trans_param <- round(trans_param,digits = 3)
mat1 <- matrix(nrow=2,ncol=2)
mat1[1,1] <- trans_param$V1[1]
mat1[1,2] <- trans_param$V1[2]
mat1[2,1] <- trans_param$V1[3]
mat1[2,2] <- trans_param$V1[4]
mat1
lat <- c(trans_param$V1[5],trans_param$V1[6])
lat

#img_coo <- c(orig_x,orig_y) 
img_coo <- c(orig_x_img,orig_y_img)
img_coo

#function transformation LK from ik
LK_from_ik <- function() {
  LK <- mat1%*%img_coo + lat
  return (LK)
} #end of function

orig_EN<-LK_from_ik()
orig_EN
###########################

##Backtransformation


#function transformation LK from ik
ik_from_LK <- function() {
  img_coo <- t(mat1)%*%(LK-lat)
  return (img_coo)
} #end of function

E0=   #orig_uds
N0=   #
  
x=
y=

lat <- c(E0,N0) 
img_coo <- c(x,y)

