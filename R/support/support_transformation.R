##new
OrgImgPathname <- "C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/orthofoto/udpakket_GEODKO"
f7 <- "2025_1km_6316_560.tfw" #pixel size=0.125m
setwd(OrgImgPathname)
trans_param <- read.table(f7)
trans_param <- round(trans_param,digits = 3)
trans_param
mat1 <- matrix(nrow=2,ncol=2)
mat1[1,1] <- trans_param$V1[1]
mat1[1,2] <- trans_param$V1[2]
mat1[2,1] <- trans_param$V1[3]
mat1[2,2] <- trans_param$V1[4]
mat1
lat <- c(trans_param$V1[5],trans_param$V1[6])
lat

#img_coo <- c(orig_x,orig_y) 
# orig_x_img
# orig_y_img
# img_coo <- c(orig_x_img,orig_y_img)
# img_coo

#function transformation LK from ik
LK_from_ik <- function() {
  LK <- mat1%*%img_coo + lat
  return (LK)
} #end of function

# orig_EN <- LK_from_ik()
# orig_EN
###########################

##Backtransformation


#function transformation LK from ik
ik_from_LK <- function() {
  img_coo <- t(mat1)%*%(LK-lat)
  return (img_coo)
} #end of function

LK=c(560120.12, 6316553.9)  #vertex nr in polygon83
img_coo <- ik_from_LK() 
img_coo
img_coo2  <- 64*img_coo 
x=round(img_coo2[1,1])
y=round(-img_coo2[2,1]) 
x
y
nr=83
vertex=17 #vertex nr in polygon83
img_coo_lst <- list(nr,vertex,x,y)
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f2="83_img.txt"
write.table(img_coo_lst,file=f2, append = TRUE,col.names = FALSE,quote = TRUE)
#read
data2 <- read.table(f2)
data2 
###########################################
setwd("C:/Users/Joachim/R_programs/topomap/topomap_v1.4.3/results/2025_1km_6316_560/man")
f1="b8_adj_coord_nonortho_only.txt"
b8_adj_coord <- read.table(f1)
b8_adj_coord
img_coo <- c(b8_adj_coord$x[1],-b8_adj_coord$y[1])
img_coo
###################################
#b15_v75
LK=c(560115.26, 6316393.4)  #vertex nr in polygon83
img_coo <- ik_from_LK() 
img_coo
img_coo2  <- 64*img_coo 
x=round(img_coo2[1,1])
y=round(-img_coo2[2,1]) 
x
y
nr=75
vertex=1 #vertex nr in polygon83
img_coo_lst <- list(nr,vertex,x,y)
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f2="75_img.txt"
write.table(img_coo_lst,file=f2, append = TRUE,col.names = FALSE,quote = TRUE)
#read
data2 <- read.table(f2)
data2 
#

setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_coo")
f3="b15_75.txt"
LK_75 <- read.table(f3) #read LK
LK_75
n_LK <- length(LK_75$V2)
img_75 <- matrix(ncol = 4, nrow=n_LK)
vec <- 1 : n_LK
for (i in vec) {
  LK=c(LK_75[i,2],LK_75[i,3])
  cat("LK= ",LK,"\n")
  img_coo <- ik_from_LK() #call function
  img_coo
  img_coo2  <- 64*img_coo 
  x=round(img_coo2[1,1])
  y=round(-img_coo2[2,1]) 
  cat("x= ",x,"\n")
  cat("y= ",y,"\n")
  img_75[i,1] <- 75
  img_75[i,2] <- i
  img_75[i,3] <- x
  img_75[i,4] <- y
}
img_75
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f4="75_img.txt"
write.table(img_75, f4)
##

#b315_v76
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_coo")
f3="b315_v76.txt"
LK_76 <- read.table(f3) #read LK
LK_76
n_LK <- length(LK_76$V2)
img_76 <- matrix(ncol = 4, nrow=n_LK)
vec <- 1 : n_LK
for (i in vec) {
  LK=c(LK_76[i,2],LK_76[i,3])
  cat("LK= ",LK,"\n")
  img_coo <- ik_from_LK() #call function
  img_coo
  img_coo2  <- 64*img_coo 
  x=round(img_coo2[1,1])
  y=round(-img_coo2[2,1]) 
  cat("x= ",x,"\n")
  cat("y= ",y,"\n")
  img_76[i,1] <- 76
  img_76[i,2] <- i
  img_76[i,3] <- x
  img_76[i,4] <- y
}
img_76
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f4="76_img.txt"
write.table(img_76, f4)

##v61
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_coo")
f4="v61.txt"
LK_61<- read.table(file=f4, header = F) #read LK
LK_61
n_LK <- length(LK_61$V2)
img_61 <- matrix(ncol = 4, nrow=n_LK)
vec <- 1 : n_LK
for (i in vec) {
  LK=c(LK_61[i,2],LK_61[i,3])
  cat("LK= ",LK,"\n")
  img_coo <- ik_from_LK() #call function
  img_coo
  img_coo2  <- 64*img_coo 
  x=round(img_coo2[1,1])
  y=round(-img_coo2[2,1]) 
  cat("x= ",x,"\n")
  cat("y= ",y,"\n")
  img_61[i,1] <- 61
  img_61[i,2] <- i
  img_61[i,3] <- x
  img_61[i,4] <- y
}
img_61
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f4="61_img.txt"
write.table(img_61, f4)
##################
#v104
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_coo")
f4="v104.txt"
LK_104<- read.table(file=f4, header = F) #read LK
LK_104
n_LK <- length(LK_104$V2)
img_104 <- matrix(ncol = 4, nrow=n_LK)
vec <- 1 : n_LK
for (i in vec) {
  LK=c(LK_104[i,2],LK_104[i,3])
  cat("LK= ",LK,"\n")
  img_coo <- ik_from_LK() #call function
  img_coo
  img_coo2  <- 64*img_coo 
  x=round(img_coo2[1,1])
  y=round(-img_coo2[2,1]) 
  cat("x= ",x,"\n")
  cat("y= ",y,"\n")
  img_104[i,1] <- 104
  img_104[i,2] <- i
  img_104[i,3] <- x
  img_104[i,4] <- y
}
img_104
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f4="104_img.txt"
write.table(img_104, f4)
####################################################################
#v84
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_coo")
f4="v84.txt"
LK_obj<- read.table(f4, header = T) #read LK
LK_obj
n_LK <- length(LK_obj$X)
n_LK2 <- n_LK -1
img_obj <- matrix(ncol = 4, nrow=n_LK2)
obj=84
vec <- 1 : n_LK2
for (i in vec) {
  LK=c(LK_obj[i,1],LK_obj[i,2])
  cat("LK= ",LK,"\n")
  img_coo <- ik_from_LK() #call function
  img_coo
  img_coo2  <- 64*img_coo 
  x=round(img_coo2[1,1])
  y=round(-img_coo2[2,1]) 
  cat("x= ",x,"\n")
  cat("y= ",y,"\n")
  img_obj[i,1] <- obj
  img_obj[i,2] <- i
  img_obj[i,3] <- x
  img_obj[i,4] <- y
}
img_obj
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f4="59_img.txt"
write.table(img_obj, f4)
#################################################################################
#v59
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_coo")
f4="v59.txt"
obj=59
LK_obj<- read.table(f4, header = T) #read LK
LK_obj
n_LK <- length(LK_obj$X)
n_LK2 <- n_LK -1
img_59 <- matrix(ncol = 4, nrow=n_LK2)
vec <- 1 : n_LK2
for (i in vec) {
  LK=c(LK_obj[i,1],LK_obj[i,2])
  cat("LK= ",LK,"\n")
  img_coo <- ik_from_LK() #call function
  img_coo
  img_coo2  <- 64*img_coo 
  x=round(img_coo2[1,1])
  y=round(-img_coo2[2,1]) 
  cat("x= ",x,"\n")
  cat("y= ",y,"\n")
  img_obj[i,1] <- obj
  img_obj[i,2] <- i
  img_obj[i,3] <- x
  img_obj[i,4] <- y
}
img_obj
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f4="59_img.txt"
write.table(img_obj, f4)
##
#v98
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_coo")
f4="v98.txt"
obj=98
LK_obj<- read.table(f4, header = F) #read LK
LK_obj
n_LK <- length(LK_obj$V1)
n_LK2 <- n_LK -1
img_obj <- matrix(ncol = 4, nrow=n_LK2)
vec <- 1 : n_LK2
for (i in vec) {
  LK=c(LK_obj[i,2],LK_obj[i,3])
  cat("LK= ",LK,"\n")
  img_coo <- ik_from_LK() #call function
  img_coo
  img_coo2  <- 64*img_coo 
  x=round(img_coo2[1,1])
  y=round(-img_coo2[2,1]) 
  cat("x= ",x,"\n")
  cat("y= ",y,"\n")
  img_obj[i,1] <- obj
  img_obj[i,2] <- i
  img_obj[i,3] <- x
  img_obj[i,4] <- y
}
img_obj
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f4="98_img.txt"
write.table(img_obj, f4)
##v82
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_coo")
f4="v82.txt"
obj=82
LK_obj<- read.table(f4, header = F) #read LK
LK_obj
n_LK <- length(LK_obj$V1)
n_LK2 <- n_LK -1
img_obj <- matrix(ncol = 4, nrow=n_LK2)
vec <- 1 : n_LK2
for (i in vec) {
  LK=c(LK_obj[i,2],LK_obj[i,3])
  cat("LK= ",LK,"\n")
  img_coo <- ik_from_LK() #call function
  img_coo
  img_coo2  <- 64*img_coo 
  x=round(img_coo2[1,1])
  y=round(-img_coo2[2,1]) 
  cat("x= ",x,"\n")
  cat("y= ",y,"\n")
  img_obj[i,1] <- obj
  img_obj[i,2] <- i
  img_obj[i,3] <- x
  img_obj[i,4] <- y
}
img_obj
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f4="82_img.txt"
write.table(img_obj, f4)
##
#v94
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_coo")
f4="v94.txt"
obj=94
LK_obj<- read.table(f4, header = F) #read LK
LK_obj
n_LK <- length(LK_obj$V1)
n_LK2 <- n_LK -1
img_obj <- matrix(ncol = 4, nrow=n_LK2)
vec <- 1 : n_LK2
for (i in vec) {
  LK=c(LK_obj[i,2],LK_obj[i,3])
  cat("LK= ",LK,"\n")
  img_coo <- ik_from_LK() #call function
  img_coo
  img_coo2  <- 64*img_coo 
  x=round(img_coo2[1,1])
  y=round(-img_coo2[2,1]) 
  cat("x= ",x,"\n")
  cat("y= ",y,"\n")
  img_obj[i,1] <- obj
  img_obj[i,2] <- i
  img_obj[i,3] <- x
  img_obj[i,4] <- y
}
img_obj
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f4="94_img.txt"
write.table(img_obj, f4)
##
#v65
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_coo")
f4="v65.txt"
obj=65
LK_obj<- read.table(f4, header = F) #read LK
LK_obj
n_LK <- length(LK_obj$V1)
n_LK2 <- n_LK -1
img_obj <- matrix(ncol = 4, nrow=n_LK2)
vec <- 1 : n_LK2
for (i in vec) {
  LK=c(LK_obj[i,2],LK_obj[i,3])
  cat("LK= ",LK,"\n")
  img_coo <- ik_from_LK() #call function
  img_coo
  img_coo2  <- 64*img_coo 
  x=round(img_coo2[1,1])
  y=round(-img_coo2[2,1]) 
  cat("x= ",x,"\n")
  cat("y= ",y,"\n")
  img_obj[i,1] <- obj
  img_obj[i,2] <- i
  img_obj[i,3] <- x
  img_obj[i,4] <- y
}
img_obj
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f4="65_img.txt"
write.table(img_obj, f4)
##
#v57
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_coo")
f4="v57.txt"
obj=57
LK_obj<- read.table(f4, header = F) #read LK
LK_obj
n_LK <- length(LK_obj$V1)
n_LK2 <- n_LK -1
img_obj <- matrix(ncol = 4, nrow=n_LK2)
vec <- 1 : n_LK2
for (i in vec) {
  LK=c(LK_obj[i,2],LK_obj[i,3])
  cat("LK= ",LK,"\n")
  img_coo <- ik_from_LK() #call function
  img_coo
  img_coo2  <- 64*img_coo 
  x=round(img_coo2[1,1])
  y=round(-img_coo2[2,1]) 
  cat("x= ",x,"\n")
  cat("y= ",y,"\n")
  img_obj[i,1] <- obj
  img_obj[i,2] <- i
  img_obj[i,3] <- x
  img_obj[i,4] <- y
}
img_obj
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f4="57_img.txt"
write.table(img_obj, f4)
#

##v83
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_coo")
f4="v83.txt"
obj=83
LK_obj<- read.table(f4, header = F) #read LK
LK_obj
n_LK <- length(LK_obj$V1)
n_LK2 <- n_LK -1
img_obj <- matrix(ncol = 4, nrow=n_LK2)
vec <- 1 : n_LK2
for (i in vec) {
  LK=c(LK_obj[i,2],LK_obj[i,3])
  cat("LK= ",LK,"\n")
  img_coo <- ik_from_LK() #call function
  img_coo
  img_coo2  <- 64*img_coo 
  x=round(img_coo2[1,1])
  y=round(-img_coo2[2,1]) 
  cat("x= ",x,"\n")
  cat("y= ",y,"\n")
  img_obj[i,1] <- obj
  img_obj[i,2] <- i
  img_obj[i,3] <- x
  img_obj[i,4] <- y
}
img_obj
#store
setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
f4="83_img.txt"
write.table(img_obj, f4)
#
#############################################################################
#Transformation of final coordinates in LK
#function transformation LK from ik
#lat[2] <- lat[2] - 400
lat
mat1
LK_from_ik <- function() {
  LK <- mat1%*%img_coo + lat
  return (LK)
} #end of function
#obj_LK <- matrix(nrow=n_obj,ncol=3)
bnr2=23 #type number of building
setwd(home_dir)
fname13=paste("./results/",Img_name,"/b",bnr2,"_coord_adj_plot.txt",sep="")
fname13
obj_img <- read.table(fname13,header = T)
obj_img
names(obj_img) <- c("nr","x","y")
#n_obj <- length(obj_img$V2)
#n_obj <- length(obj_img$Points_x)
n_obj <- length(obj_img$x)
obj_LK <- matrix(nrow=n_obj,ncol=3)
vec = 1 : n_obj

for (i in vec) {
  #img_coo <- c(obj_img$V2[i],-obj_img$V3[i])
  #img_coo <- c(obj_img$Points_x[i],-obj_img$Points_y[i])
  img_coo <- c(obj_img$x[i],-obj_img$y[i])
  img_coo
  orig_EN <- LK_from_ik()
  obj_LK[i,1] <- i
  obj_LK[i,2:3] <- orig_EN
} #end of loop

obj_LK
#store
setwd(home_dir)
fname13=paste("./results/",Img_name,"/b",bnr2,"_LK_plot.txt",sep="")
fname13
write.table(obj_LK,fname13)
#
