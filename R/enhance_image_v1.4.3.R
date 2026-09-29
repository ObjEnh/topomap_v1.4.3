##name of script: enhance_image.R
cat("version_number= ",v_nr,"\n")
#description: cartographic enhancement of extracted class "building"
#author: Joachim Höhle
#instruction: scale of image has to be checked and eventually to be corrected
#instruction: define pixel size2 on ground (at lines 17/18)
#instruction: define area_threshold (at lines 23/24)
#instruction: define structuring element (size, shape))
#instruction: define parameters of adaptive thresholding (w, h, offset)
#GNU General Public License (GPL)
##############################################################################

cat("start of program 'enhance_image.R' ", "\n")
cat("Image name: ",Img_name,"\n")
#stop("test")
##parameters:size of brush [pixels]
#pixel_size2=0.09 # pixel size on the ground in [m] #orthoimage #1, #7
size <- 5 #used in makeBrush
#pixel_size2=0.09 # pixel size on the ground in [m] #orthoimage #1, #7
#pixel_size2=0.283  # pixel size on the ground in [m] #orthoimage #4
pixel_size2=0.125 # pixel size on the ground in [m] #orthoimage #2025_1km_6316_560_1
size_build = 7.071 #length of squared building [m]
#size_build = 6.325 ##length of squared building [m]
#size_build = 5.0 ##length of squared building [m]
area_threshold = round((size_build/pixel_size2)^2) #[pixel^2]
area_threshold_sqm <- round(size_build^2) #area_threshold [m^2]
size <- 5 # used in makeBrush [pel]
shape <- 'diamond' #used in makeBrush
w <- 2; h <- 2 #half width and height of the moving rectangular window (used in func 'thresh'),[pel]
offset <- 0.01 #thresholding offset from the average value (used in thresh)
#area_threshold <- 3086 #orthoimages #1, #7, removes buildings of area < 5mx5m (3086 pixels)

#instruction: calculation of area_threshold 
#area_threshold[qm]=area_threshold[pixel]*GSD^2
#area_threshold[pixel]=area_threshold[qm]/GSD^2
##input of orthoimage with extracted buildings
#setwd(OrgClassResPathname)
#library(terra)
pal2 <- c("white","red")
setwd("C:/Users/Joachim/R_programs/EduServ17Mat_fork/gen_LCM/Lundby_Bakker/Datas")
#setwd("C:/Users/Joachim/R_programs/topomap/topomap_v1.4.3/data")
#LCM_b <-readImage("LCM_b.tif")
#LCM_b <- rast("LCM_b.tif")
#setwd("C:/Users/Joachim/R_programs/EduServ17Mat_fork/gen_LCM/Lundby_Bakker/Datas")
fn="LCM_3samples_30_attr_extr_b.tif" #with DTmodel_not_norm_08_03_2026
#fn="LCM_6samples_30_attr_extr_b_DTmodel_07_08_2026.tif" #with DTmodel_07_08_2026
#fn="LCM_6samples_12_attr_extr_b_DTmodel_18_08_2026.tif" #with DTmodel_18_08_2026
#fn="LCM_RF_30_attr_6samples_extr_b.tif"
#fn="LCM_RF_30_attr_6samples_extr_b_2.tif"
#writeRaster(LCM_12_attr_extr_b,filename = fn, gdal=c("COMPRESS=NONE", "TFW=YES"),datatype='INT1U',overwrite=TRUE) #pal3
LCM_extr_b <- rast(fn)
plot(LCM_extr_b, col=pal2)
#LCM_b <- rast("LCM_b_nn.tif")
#plot(LCM_b, col=pal2)
#values(LCM_b)
values(LCM_extr_b)
## generate matrix
#m <- as.matrix(LCM_b, wide = TRUE)
m <- as.matrix(LCM_extr_b, wide = TRUE)
m <- m[nrow(m):1, ]
## use of EBImage
img2 <- Image(m)
str(img2)
print(img2)
imageData(img2[1:5,1:6])
img2_rot <- EBImage::rotate(img2, -90)
display(img2_rot)
#store/read
#writeImage(img2_rot,"LCM_b2_nn.jpeg", quality=95)
setwd("C:/Users/Joachim/R_programs/topomap/topomap_v1.4.3/data")
writeImage(img2_rot,"LCM_b3_nn_2.jpeg", quality=95)
#writeImage(img2_rot,"LCM_b3_nn.jpeg", quality=95)
#img2_rot <- readImage("LCM_b2.jpeg")
#img2_rot <- readImage("LCM_b3_nn.jpeg")
img2_rot <- readImage("LCM_b3_nn_2.jpeg")
print(img2_rot)
##Generation of enhanced image 'LCM_b' (class building)
kern=makeBrush(size,shape) #filtering
LCMdilate=dilate(img2_rot,kern) #morphological operator dilate
LCMdilaterode=erode(LCMdilate,kern) #morphological operator 'erode' (='closing')
print(LCMdilaterode)
LCMdilaterode_gray <- channel(LCMdilaterode,'gray') #convert to gray image
max(imageData(LCMdilaterode)) 
min(imageData(LCMdilaterode)) 
LCMdilaterode_t <- EBImage::thresh(LCMdilaterode_gray,w,h,offset) #thresholding -> white oulines
LCMdilaterode_t_f <- fillHull(LCMdilaterode_t) #fill with pixels of intensity 1 (white)
LCMdilaterode_t_f_lab <-  bwlabel(LCMdilaterode_t_f) #segmentation by labeling
cat('Number of buildings=',max(LCMdilaterode_t_f_lab),'\n')
sh=computeFeatures.shape(LCMdilaterode_t_f_lab) #compute of area and radius
#store
#stop("manual operation")
# setwd(home_dir3)
# f3 ="shape_features.txt"
# write.table(sh,file=f3)
#sh<-read.table(f3)
sh
area_threshold #threshold for size of area, in pixels
sh_area<-subset(sh,sh[,1] < area_threshold) #calculate objects smaller than s.area

nrow(sh_area)
n_rem <- as.integer(row.names(sh_area))
LCM_cart_enh_building <- rmObjects(LCMdilaterode_t_f_lab,n_rem)
reenumerate(LCM_cart_enh_building)
display(LCM_cart_enh_building)

#calculation of parameters of fitting ellipse
sh2 <- computeFeatures.shape(LCM_cart_enh_building) 
sh2
nrow(sh2)
#output of refined image (buildings > area-threshold)
setwd(home_dir)
#writeImage(LCM_cart_enh_building,paste("./data/",Img_name,"/images/LCM_cart_enh_b3.jpg", sep = "")) 
#writeImage(LCM_cart_enh_building,paste("./data/",Img_name,"/images/LCM_cart_enh_b3_nn.jpg", sep = "")) 
writeImage(LCM_cart_enh_building,paste("./data/",Img_name,"/images/LCM_cart_enh_b3_nn_2.jpg", sep = "")) 
##test for correct removal of small objects
#LCM_comb_b_red=rgbImage(red=LCM_cart_enh_building)
#display(LCM_comb_b_red)

##test with input-orthoimage (check of enhancement)

LCM_building_gray <- channel(img2_rot, 'gray')
display(LCM_building_gray)
display(LCM_cart_enh_building, "raster")

##checking of remaining objects
#LCM_bb=rgbImage(blue=LCM_building_gray, red=LCM_cart_enh_building) 
#display(LCM_bb)
#
LCM_b <- LCM_cart_enh_building
display(LCM_b, "raster")
display(LCM_b, "browser")
#end of generation of refined class "building"

##scaling of image
#cat("Is scaling necessary? type Y or N","\n") 
#answ <- readline("Is scaling necessary? ") #activate if required
#answ = "Y" #do not use for other projects than "ISPRS1", "ISPRS7", "ISPRS4", "ISPRS4_DLR10" 

# if (answ == "Y") {
#   setwd(home_dir2)
#   source(paste("./spObj/spObj_enhance_image_v",v_nr,".R",sep="")) #solution in 'spObj_enhance_image.R' 
# }

#display(LCM_b_2,"raster")
#display(LCM_b_2)
#

cat("end of 'enhance_image.R' - continue with 'extract_single_building.R' ","\n")
setwd(home_dir2)
#stop("stop")
source(paste("extract_single_building_v",v_nr,".R",sep=""))
#end of script 'enhance_image'
################################################################################



