##name of script: extract_single_building.R
cat("version_number= ",v_nr,"\n")
##description: extraction of one object (building)  
#from image "building"-theme of generated land cover map
#orthoimage: ISPRS data "Vaihingen" of areas: #1, #7, #4 (results of ISPRS labeling Benchmark:G4/SVL_5; DLR10)
##instruction: use 'plot of building numbers' in 'support_extract_single_building'
##author: Joachim Höhle
##GNU General Public License (GPL)
cat("###########################################################################","\n")

cat("start of program 'extract_single_building'","\n")
setwd(home_dir)

##selection of processing mode
cat("select mode of processing? - demo: 1, obj_wise: 2, auto: 3","\n") 
answ <- readline("mode of processing? - type 1 or 2 or 3: ") #processing mode

if (answ == "1" && Img_name == "ISPRS7") { #processing of one example
  proc_mode <- "demo" #object b18 (ISPRS7)
  bnr2 <- 18
  part = "no_part"
  k_part = "0"
} 

if (answ == "1" && Img_name == "ISPRS1") { #processing of one example
  proc_mode <- "demo" 
  bnr2 <- 11
  part = "no_part"
  k_part = "0"
}

if (answ == "1" && Img_name == "ISPRS4") { #processing of one example #new
  proc_mode <- "demo"
  bnr2 <- 3
  part = "no_part"
  k_part = "0"
}

if (answ == "1" && Img_name == "ISPRS4_DLR10") { #processing of one example #new
  proc_mode <- "demo"
  bnr2 <- 4
  part = "no_part"
  k_part = "0"
}

if (answ == "2") { 
  proc_mode <- "obj_wise" #object-wise processing
}

if (answ == "3") { 
  proc_mode <- "auto" #automatic processing of several objects (buildings)
}

if (proc_mode == "obj_wise") {
  bnr2 <- readline("type the label of building to be processed: ") #label of building by manual input
  bnr2 <- as.integer(bnr2)
} #end if proc_mode

if (proc_mode == "auto") { 
  bnr2 <- y_auto[k_y_auto]
}

cat("processing mode= ", proc_mode,"\n")

if (substr(bnr2,3,3) == "1" || substr(bnr2,3,3) == "2" || substr(bnr2,3,3) == "3") {
    bnr2_part <- bnr2
} else {
    bnr2_orig <- bnr2
    part <- "no_part"
    bnr2_part <- "NA" #setup for partition
} 

# if (bnr2 >= 100) {
#   part = "no_part"
#   attr_lab = "above100"
# }

#end if_proc_mode

#cat("label of building to be extracted= ", bnr2,"\n")

# if (part == "2parts_1" || part == "2parts_2" || part == "3parts_3") { 
#   bnr2 <- as.numeric(substr(bnr2,1,2))
#   bnr2_orig <- bnr2
# } #end if
# 
# if (part == "no_part") {
#   bnr2_orig <- bnr2
# }

if (bnr2 < 10) {
  attr_lab = "below10"
} else {
  if (bnr2 >= 10) {
    attr_lab = "above10"
  } 
  if (bnr2 >= 100) {
    attr_lab = "above100"
  }
} #end if-else
  
cat("label of building to be extracted= ", bnr2,"\n") #check if new number is necessary
cat("attribute of label= ", attr_lab,"\n") #

##input of enhanced orthoimage
setwd(home_dir)
#LCM_enh_b=readImage(paste("./data/",Img_name,"/images/LCM_cart_enh_b3_scaled_2.jpg",sep = "")) #classification by DT, scaled affine
#LCM_enh_b=readImage(paste("./data/",Img_name,"/images/LCM_cart_enh_b3.jpg",sep = "")) #classification by DT
LCM_enh_b=readImage(paste("./data/",Img_name,"/images/LCM_cart_enh_b3_nn.jpg",sep = "")) #classification by DT
#display(LCM_enh_b, method="browser") #to be used for checking of image
display(LCM_enh_b, method="raster") #optional
LCM_enh_b <- 1 - LCM_enh_b #option: change to negative
dim(LCM_enh_b)
extr_x_max <- dim(LCM_enh_b)[1]
extr_y_max <- dim(LCM_enh_b)[2]
cat("do you want to digitze centre of object ?","\n") #for example, if a building has no PC or object is not mapped (smaller than area_threshold)
#manual digitizing of object center
answ2 <- readline("type Y or N: ") #

if (answ2 == "Y") { 
  
  cat("select branch 1: LCM or 2: orthoimage")
  answ6 <- readline("type branch-nr:  ")
  #stop("determine parameter xc,yc from file shap2, go to line ")
  
  if (answ6 == "1") {
    # use of LCM
    cat("digitize center of building in enhanced LCM","\n")
    loc <- locator(1) #digitize center of object in LCM_extr
    xc_LCM <- loc$x
    yc_LCM <- loc$y
    points(xc_LCM,yc_LCM,pch=3, cex=2,col="red")
    cat("x_obj_centre= ",xc_LCM,"\n")
    cat("y_obj_centre= ",yc_LCM,"\n")
    #
    setwd(OrgImgPathname)
    #writeRaster(img_rgb, "rgb_3band.tif", datatype="INT1U", overwrite=TRUE)
    f4 <- "rgb_3band.tif"
    # img2_rgb <- rast(f4)
    # #plot(img2_rgb)
    # img2_rgb
    #
    #library("EBImage")
    img3_rgb <-readImage(f4) #original image (8000x8000,1kmx1km)
    #str(img3_rgb)
    #head(img3_rgb)
    display(img3_rgb) #see at "Viewer"
    display(img3_rgb,"raster")
    img_x_max <- dim(img3_rgb)[1]
    img_y_max <- dim(img3_rgb)[2]
    #
    ##read coordinates of object-center
    #cat("type in image-coordinates: xc_img, yc_img","\n)
    # xc_LCM <- readline("xc_img= ")
    # xc_LCM <- as.numeric(xc_img)
    # yc_LCM <- readline("yc_img= ")
    # yc_LCM <- as.numeric(yc_img)
    # loc <- locator(1)
    xc_LCM <- loc$x
    yc_LCM <- loc$y
    #points(x,y,pch=3, cex=2,col="red") 
    cat("x_obj_centre= ",xc_LCM,"\n")
    cat("y_obj_centre= ",yc_LCM,"\n")
    #points(xc_img,yc_img,pch=3, asp=1, cex=1.0, col="red")
    ## display of PC and orthoimage in large scale
    dx=dy=289
    #r_max=round(dx/1.2)
    extr_orig_x_img = 0 #origo-coordinates of 'extract' in img_system 
    extr_orig_y_img = 3200
    orig_x_LCM <- extr_orig_x_img
    orig_y_LCM <- extr_orig_y_img
    # orig_x_img <- as.integer(xc_LCM - dx) + orig_x_LCM #origo of image-uds
    # orig_y_img <- as.integer(yc_LCM - dy) + orig_y_LCM
    orig_x_img <- round(xc_LCM - dx) + orig_x_LCM #origo of image-uds
    orig_y_img <- round(yc_LCM - dy) + orig_y_LCM
    orig_x_img
    orig_y_img
    
    if (orig_x_img < 0) { #solves problems at edges of orthoimage
      orig_x_img = 0
    }
    
    # if (orig_y_img < 0) {
    #   orig_y_img = 0 
    # }
    # orig_x_extr=0
    # orig_y_extr=0
    
    extr_orig_x_img <- 0
    extr_orig_y_img <- 3200
    
    if (orig_y_img < extr_orig_y_img) {
      orig_y_img <- extr_orig_y_img 
    }
    
    orig_x_img
    orig_y_img
    
    #wind_x_img <- as.integer(xc_LCM + dx) + orig_x_LCM #new
    wind_x_img <- round(xc_LCM + dx) + orig_x_LCM #new
    #wind_y_img <- as.integer(yc_LCM + dy) + orig_y_LCM #new
    wind_y_img <- round(yc_LCM + dy) + orig_y_LCM #new 
    wind_x_img
    wind_y_img
    
    ##test for extension of maximum 'img' format
    
    if (wind_x_img > img_x_max) {
      wind_x_img <- img_x_max
    }
    
    if (wind_y_img > (extr_y_max + extr_orig_y_img)) {
      wind_y_img <- (extr_y_max + extr_orig_y_img) # to make number of pixels= 6400
    }
    
    ## display enlarged ortho-image and PC of building-outline
    #img_uds <- img_ref[orig_x_img:wind_x_img, orig_y_img:wind_y_img, 1:3]
    img_uds <- img3_rgb[orig_x_img:wind_x_img, orig_y_img:wind_y_img, 1:3] #extracting from 1kmx1km image
    dim(img_uds)
    display(img_uds,method = "raster")
    #display(img_uds,method = "browser") #enables zooming
    #points(xc_LCM-orig_x_img+orig_x_LCM,yc_LCM+orig_y_LCM-orig_y_img,pch=3, asp=1, cex=1.3, col="red")
    #rm(img3_rgb)
    #
    display(LCM_b,"raster")
    print(LCM_b)
    
    # extr_x_max <- dim(LCM_b)[1]
    # extr_y_max <- dim(LCM_b)[2]
    # 
    # extr_x_max_img <- extr_x_max 
    # extr_y_max_img <- orig_y_extr + dim(LCM_b)[2]
    # 
    # uds_orig_x_extr <- orig_x_img - orig_x_extr
    # uds_orig_y_extr <- orig_y_img - orig_y_extr
    # 
    # uds_wind_x_extr <- wind_x_img - orig_x_extr
    # uds_wind_y_extr <- wind_y_img - orig_y_extr
    # 
    # if (uds_wind_x_extr > extr_x_max) {
    #   uds_wind_x_extr <- extr_x_max
    # }
    
    # if (uds_wind_y_extr > extr_y_max_img) {
    #   uds_wind_y_extr <- extr_y_max_img
    # }
    
    # uds_orig_x_extr
    # uds_wind_x_extr
    # uds_orig_y_extr
    # uds_wind_y_extr
    
    orig_x_img
    wind_x_img
    #orig_y_img - orig_y_extr
    #wind_y_extr <- wind_y_img - orig_y_extr #makes number of pixels equal to 'LCM_b_uds'
    #wind_y_extr <- wind_y_img-orig_y_img
    
    #change from coordinate system 'img' to coordinate-system of 'extr'
    uds_orig_x_extr <- orig_x_img - extr_orig_x_img
    uds_orig_y_extr <- orig_y_img - extr_orig_y_img
    uds_wind_x_extr <- wind_x_img - extr_orig_x_img
    uds_wind_y_extr <- wind_y_img - extr_orig_y_img
    
    #orig_x_img:wind_x_img, orig_y_img:wind_y_img
    
    
    #stop("proceed manually-check dimensions")
    display(LCM_b,"raster")
    #LCM_b_uds <- LCM_b[orig_x_img:wind_x_img, 0:wind_y_extr] #extacting from 'extr'
    LCM_b_uds <- LCM_b[uds_orig_x_extr:uds_wind_x_extr, uds_orig_y_extr:uds_wind_y_extr]
    #orig_x_img:wind_x_img, orig_y_img:wind_y_img
    
    dim(LCM_b_uds)
    display(LCM_b_uds,"raster")
    #rm(LCM_enh_b_uds)
    bw <- LCM_b_uds
    bw
    # Normalize bw to [0,1]
    bw <- normalize(bw)
    dim(bw)
    # Split RGB channels
    # r <- channel(rgb, "red")
    # g <- channel(rgb, "green")
    # b <- channel(rgb, "blue")
    display(img_uds)
    dim(img_uds)
    dim(bw)
    r <- channel(img_uds, "red")
    g <- channel(img_uds, "green")
    b <- channel(img_uds, "blue")
    
    #blend:
    #bw acts like a mask (alpha)
    # r_new <- (1 - bw) * r + bw * 1  # red goes to 1
    # g_new <- (1 - bw) * g             # green fades out
    # b_new <- (1 - bw) * b             # blue fades out
    
    #test
    alpha=0.95
    bw_new <- (1-alpha)*bw
    r_new <- (1 - bw_new) * r + bw_new * 1     # red goes to 1
    g_new <- (1 - bw) * g             # green fades out
    b_new <- (1 - bw) * b             # blue fades out
    r_new
    result <- rgbImage(red = r_new, green = g_new, blue = b_new)
    str(result)
    plot(result)
    dim(result)
    
    ##
    #alpha <- bw  # or whatever controls opacity
    
    # r_new <- (1 - alpha) * r + alpha * 1
    # g_new <- (1 - alpha) * g + alpha * 0
    # b_new <- (1 - alpha) * b + alpha * 0
    
    ##
    
    #result=(1−α)⋅original+α⋅red
    
    # alpha=0.4
    # bw_new <- (1-alpha)*bw +r_new
    # display(bw_new,"raster")
    ##
    
    # Recombine
    # result <- rgbImage(red = r_new, green = g_new, blue = b_new)
    # plot(result)
    #test
    obj_na <- paste("uds_b",bnr2,"_combi_class_color",sep="")
    obj_na
    #assign(obj_na, result)
    #obj_na
    #
    combi_data <- list()
    combi_data[[obj_na]] <- result
    #combi_data[["uds_b13_combi_class_color"]]
    #
    #names(combi_data)
    f2 = paste("uds_b",bnr2,"_combi_class_color.rds",sep="")
    f2
    #combi_data[["uds_b16_combi_class_color"]]
    combi_data[[paste("uds_b",bnr2,"_combi_class_color.rds",sep="")]]
    combi_data
    #store
    setwd(home_dir4)
    #getwd()
    #saveRDS(combi_data[[obj_na]], file = "uds_b16_combi_class_color.rds")
    saveRDS(combi_data, file = f2)
    #read
    combi_data <- readRDS("uds_b16_combi_class_color.rds")
    #combi_data <- readRDS(f2)
    str(combi_data)
    str(combi_data@.Data)
    display(combi_data@.Data[,,1],"raster")
    res_combi <- combi_data[[1]]
    display(combi_data[[1]],"raster")
    display(res_combi,"raster")
    # uds_b13_combi_class_color <- result
    # f=paste(home_dir4,"/uds_b",bnr2,"_class+color.tif",sep="")
    # display(uds_b13_combi_class_color,"raster")
    # #store/read
    # writeImage(uds_b13_combi_class_color,f)
    # uds_b13_combi_class_color <- readImage(f)
    #display(uds_b14_combi_class_color,"raster")
    display(res_combi,"raster")
    display(img_uds,method = "raster")
    
    cat("continue with support_line_detection.R ##18 (digitized in LCM_extr","\n")
    cat("and detect lines by digitizing two points per line","\n")
    setwd(home_dir2)
    source(paste("./support/support_line_detection.R", sep=""))
  } #end answ6="1" 
  
  #test
  # print(img2_rot)
  # orig_x_img
  # wind_x_img
  # orig_y_img
  # wind_y_img
  # #new object
  # #class_orig_b7 <- img2_rot[orig_x_img:wind_x_img, (orig_y_img-orig_y_extr):(wind_y_img-orig_y_extr)]
  # class_orig_b7 <- LCM_b[orig_x_img:wind_x_img, (orig_y_img-orig_y_extr):(wind_y_img-orig_y_extr)]
  # print(class_orig_b7)
  # display(class_orig_b7,"raster")
  # #colorMode(class_orig_b6)=Color
  # class_orig_b7_k <-channel(class_orig_b7,"rgb")
  # class_orig_b7_k
  # display(class_orig_b7,"raster")
  # display(img_uds,method = "raster")
  # combined_color_gray_b6 <- combine(class_orig_b7_k,img_uds)
  # class_orig_b7_color3 <- rgbImage(red=class_orig_b7_k,green=class_orig_b7_k, blue=class_orig_b7_k)
  # combined_color_b7 <- combine(class_orig_b7_color3,img_uds)
  # display(combined_color_b7,"raster")
  # ##used approach
  # library(EBImage)
  # colorMode(class_orig_b7)=Grayscale
  # class_orig_b7
  # # Assume:
  #bw = grayscale image (values 0–1)
  # # rgb = color image
  # 
  # # Normalize just in case
  # #bw <- normalize(bw)
  # bw <- normalize(class_orig_b7)
  # bw
  # # Create empty channels
  # zero <- bw * 0
  
  # # Map bw to red channel
  # red_img <- rgbImage(red = bw, green = zero, blue = zero)
  # 
  # display(red_img)
  #
  # Split RGB channels
  # r <- channel(rgb, "red")
  # g <- channel(rgb, "green")
  # b <- channel(rgb, "blue")
  # r <- channel(img_uds, "red")
  # g <- channel(img_uds, "green")
  # b <- channel(img_uds, "blue")
  # 
  # # Add bw signal into red channel
  # r_new <- normalize(r + bw)
  
  # Recombine
  # combined <- rgbImage(red = r_new, green = g, blue = b)
  # 
  # display(combined)
  
  ##used approach, which maintains full color image
  #library(EBImage)
  
  # Normalize bw to [0,1]
  bw <- normalize(bw)
  
  # Split RGB channels
  r <- channel(rgb, "red")
  g <- channel(rgb, "green")
  b <- channel(rgb, "blue")
  
  # Blend:
  # bw acts like a mask (alpha)
  r_new <- (1 - bw) * r + bw * 1     # red goes to 1
  g_new <- (1 - bw) * g             # green fades out
  b_new <- (1 - bw) * b             # blue fades out
  
  # Recombine
  plot(result)
  result <- rgbImage(red = r_new, green = g_new, blue = b_new)
  uds_combi_class_color <- result
  f=paste(home_dir4,"/uds_b",bnr2,"_class+color.tif",sep="")
  f
  #display(uds_combi_class_color,"raster")
  #store/read
  writeImage(uds_combi_class_color,f)
  uds_combi_class_color <- readImage(f)
  display(uds_combi_class_color,"raster")
  str(uds_combi_class_color)
  b3_combi_mat <- imageData(uds_combi_class_color)[,,1]
  #
  b3_combi <- rast(f)
  ext(b3_combi) <- c(0,579,0,579)
  str(b3_combi)
  dim(b3_combi)
  length(b3_combi[,,1])
  b3_combi_R <- b3_combi[,,1]
  str(b3_combi_R)
################################################################################  
  if (answ6 == "2") {
    #use of orthoimage
    #derivation of "OrgImgFilename2"
    library("terra")
    setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/orthofoto/udpakket_GEODKO")
    fname <- "2025_1km_6316_560.tif"
    
    img <- rast(fname)
    # img
    # str(img)
    # head(img)
    # nlyr(img)
    # plot(img)
    # plot(img[[1]])
    # plot(img[[4]])
    # res(img)
    # ncell(img)
    # dim(img[[1]])
    #values(img)[1:10]
    #values(img[[4]])[1:6]
    #plotRGB(img)
    img_rgb <- c(img[[1]],img[[2]],img[[3]])
    #head(img_rgb)
    #rm(img)
    plot(img_rgb)
    setwd(OrgImgPathname)
    #writeRaster(img_rgb, "rgb_3band.tif", datatype="INT1U", overwrite=TRUE)
    f4 <- "rgb_3band.tif"
    img2_rgb <- rast(f4)
    #plot(img2_rgb)
    img2_rgb
    #
    library("EBImage")
    img3_rgb <-readImage(f4)
    #str(img3_rgb)
    #head(img3_rgb)
    display(img3_rgb) #see at "Viewer#
    
    # f5 <- "2025_1km_6316_560.tfw"
    # rgb_3band_tfw <- read.table(f5)
    # rgb_3band_tfw
    # img3_rgb.tfw <- rgb_3band_tfw
    #display(img3_rgb)
    #plot(img3_rgb)
    # OrgImgFilename2 <- "rgb_3band.tif"
    # ##
    # 
    # setwd(OrgImgPathname)
    # img_ref <- readImage(OrgImgFilename2)
    # img_x_max <- dim(img_ref)[1]
    # img_y_max <- dim(img_ref)[2]
    # #display(img_ref,method = "raster")
    # display(img_ref)
    #zoom in (100%)
    #read coordinates of object-center
    # cat("type in image-coordinates: xc_img, yc_img")
    # xc_img <- readline("xc_img= ")
    # xc_img <- as.numeric(xc_img)
    # yc_img <- readline("yc_img= ")
    # yc_img <- as.numeric(yc_img)
    # loc <- locator(1)
    # xc <- loc$x
    # yc <- loc$y
    #points(x,y,pch=3, cex=2,col="red") 
    cat("x_obj_centre= ",xc_img,"\n")
    cat("y_obj_centre= ",yc_img,"\n")
    #points(xc_img,yc_img,pch=3, asp=1, cex=1.0, col="red")
    ## display of PC and orthoimage in large scale
    dx=dy=289
    #r_max=round(dx/1.2)
    orig_x_img<-as.integer(xc_img - dx) #r_max is of variable size
    orig_y_img<-as.integer(yc_img - dy) 
    
    if (orig_x_img < 0) { #solves problems at edges of orthoimage
      orig_x_img = 0
    }
    
    if (orig_y_img < 0) {
      orig_y_img = 0 
    }
    
    orig_x_img
    orig_y_img
    wind_x_img <- as.integer(orig_x_img + 2*dx)
    wind_y_img <- as.integer(orig_y_img + 2*dy)
    
    ##test for extension of maximum image format
    
    if (wind_x_img > img_x_max) {
      wind_x_img <- img_x_max
    }
    
    if (wind_y_img > img_y_max) {
      wind_y_img <- img_y_max
    }
    
    ## display enlarged ortho-image and PC of building-outline
    img_uds <- img_ref[orig_x_img:wind_x_img, orig_y_img:wind_y_img, 1:3]
    display(img_uds,method = "raster")
    #display(img_uds,method = "browser") #enables zooming
    points(xc_img-orig_x_img,yc_img-orig_y_img,pch=3, asp=1, cex=1.3, col="red")
  
  
    cat("continue with 'support_line_detection.R ##18 (digitized in LCM_extr) or 
        ##19.(digitized in orthoimage)' ","\n")
    cat("and detect lines by digitizing two points per line","\n")
    setwd(home_dir2)
    source(paste("./support/support_line_detection.R", sep="")) 
  } #end of answ6="2"
  
} #end of digitizing object-center

##enhancement of raster image
LCM_enh_b_t <- EBImage::thresh(LCM_enh_b,2,2,0.01) #thresholding -> white outlines
display(LCM_enh_b_t, method="raster")
LCM_enh_b_t_f <- fillHull(LCM_enh_b_t)
display(LCM_enh_b_t_f,"raster")
LCM_label_A <- bwlabel(LCM_enh_b_t_f) #labeling for area
cat('number of buildings=', max(LCM_label_A),'\n')
display(LCM_label_A, method="raster")
LCM_enh_b_t_f_t2 <- EBImage::thresh(LCM_enh_b_t_f, 2,2,0.01) #threshholding
display(LCM_enh_b_t_f_t2, method="raster")
LCM_label <- bwlabel(LCM_enh_b_t_f_t2) #labeling for perimeter
display(LCM_label)

##display as negative
LCM_enh_b_t_neg <- (1 - LCM_enh_b_t)
display(LCM_enh_b_t_neg, method="browser") #optional
display(LCM_enh_b_t_neg, method="raster")

##extraction of features (area,radius)
setwd(home_dir)
coor <- computeFeatures.moment(LCM_label) #geometric features (moment)
n9 <- nrow(coor)
#coor[100:n9,]
coor[1:n9,]
cat('number of buildings=',n9,'\n')
shap <- computeFeatures.shape(LCM_label) #geometric features (shape)
shap
n8 <- nrow(shap) #number of buildings to enhance
cat('number of buildings=',n8,'\n')
shap_A <- computeFeatures.shape(LCM_label_A) #geometric features (shape)
shap_A
n7 <- nrow(shap_A)
shap1_A <- matrix(nrow=n7,ncol=10)
y <- 1 : n7

for (n in y){
  shap1_A[,2:7] <- shap_A[,1:6]
}

shap1_A[,1] <- y
shap1_A<-data.frame(shap1_A)
shap1_A[,8:9] <- coor[,1:2]
shap1_A[,10] <- coor[,5]
shap2_A <- subset(shap1_A,shap1_A[,2] >= area_threshold) #removal of buildings < area-threshold
n8 <- nrow(shap2_A)
cat('number of buildings after area-thresholding=',n8,'\n')
rownames(shap2_A) <- 1:n8
names(shap2_A) <- c("bnr","area", "perimeter", "radius.mean", "radius.sd", "radius.min","radius.max","cx","cy","alpha_arc")
shap2_A
shap2_A[100:200,]
y3 <- nrow(shap2_A)
shap2_A_red3 <- shap2_A #if no points are removed
shap2_A_red3 <- shap2_A_red3[1:n8,] 
nrow(shap2_A_red3)
shap2_A_red3
##output of shape-data
f2=paste("./data/",Img_name,"/shap2_A_red3.csv",sep = "")
write.table(shap2_A_red3,f2)

##extraction of one building
cas <- "NA" #case "NA" 
sek <- "NA" #type for line sequence
#bnr2_cor <- bnr2-11 #correction to index (new)
bnr2_cor <- bnr2 #
xc <- shap2_A_red3[bnr2_cor,8] #new
yc <- shap2_A_red3[bnr2_cor,9] #new
points(xc, yc, col="red",asp=1, pch=16, cex=0.8)
omega=180/pi
alpha <- shap2_A_red3[bnr2_cor,10]*omega #approximate orientation angle of object (new)
r_max <- shap2_A_red3[bnr2_cor,7] #new

##plot-parameters of building
plotPar <- c(xc,yc,r_max,alpha)
plotPar_orig <- plotPar
plotPar_orig

##generation of table (bnr/bnr2)
names(shap2_A_red3) <- c("bnr2","area", "perimeter", "radius.mean", "radius.sd", "radius.min",
                         "radius.max","cx","cy","alpha_arc")
nrow(shap2_A_red3)
y1 <- 1: nrow(shap2_A_red3)
obj_nrs <- matrix(nrow = nrow(shap2_A_red3), ncol=2) #table
colnames(obj_nrs) <- c("bnr","bnr2")
names(shap1_A) <- c("bnr","area", "perimeter", "radius.mean", "radius.sd", "radius.min",
                    "radius.max","cx","cy","alpha_arc")
nrow(shap1_A)
vec <- 1 : nrow(shap1_A)
for (i in y1) {
  for (k in vec) { 
    if (shap1_A$area[k] == shap2_A_red3$area[i] ) {
      obj_nrs[i,1] <- shap1_A$bnr[k]
      obj_nrs[i,2] <- shap2_A_red3$bnr2[i] #correct?
    } # end if
  } #end for k
} #end for i

obj_nrs #list with bnr/bnr2 to be used in conversion bnr2<-bnr (and vice versa)

##find 'bnr' by 'bnr2'
cat("bnr2= ", bnr2,"\n")

for (i in y1) {
  
  if (obj_nrs[i,2] == bnr2) {
    bnr <- obj_nrs[[i,1]]
  } #end if
  
} #end for-loop

cat("bnr= ", bnr,"\n")

##label of building after first labeling (bnr)
is_bnr <- LCM_label@.Data == bnr
display(is_bnr)
display(is_bnr,"raster")
#

#conversion to a vector
coords <- data.frame(x=as.numeric(row(is_bnr)),y=as.numeric(col(is_bnr)),is_bnr=as.numeric(is_bnr))
coords <- coords[coords$is_bnr == 1,] #removal of pixels which do not have the label of the building

#plot of PC and checkpoints
r_max2 <- round(1.1*r_max)
#r_max2 <- round(1.3*r_max) #new
plot(coords$x,coords$y,pch=16,cex=0.2,col="black",asp=1,xlim=c(xc-r_max2,xc+r_max2),ylim=c(yc+r_max2,yc-r_max2),xlab=NULL,ylab=NULL,ann=T,main=paste("b",bnr2),axes=TRUE)
#plot(coords$x,coords$y,pch=16,cex=0.2,col="black",asp=1,xlim=c(1,1887),ylim=c(2557,1),xlab=NULL,ylab=NULL,ann=FALSE,main=paste("b",bnr2),axes=TRUE) #small scale
points(xc+r_max, yc+r_max, pch=16, cex=1.5, col="black", asp=1) #point for scaling
points(xc-r_max, yc+r_max, pch=16, cex=1.5, col="black", asp=1) #point for scaling
points(xc-r_max, yc-r_max, pch=16, cex=1.5, col="black", asp=1) #point for scaling
points(xc+r_max, yc-r_max, pch=16, cex=1.5, col="black", asp=1) #point for scaling
points(xc, yc, pch = 3, cex=1.5, col = "red", asp=1) #centre of PC
#
plotPar[5] <- abs(par("usr")[4] - par("usr")[3])
plotPar[5] 
##output as tiff-image
plotPar #check
bnr2
file1 <- paste('./data/',Img_name,'/images/b',bnr2,'_new8.tif',sep = "")
tiff(file1, width=578, height=578, units="px", bg = "white")
r_max2 <- round(1.1*r_max)
# plot(coords$x, coords$y, pch=16, cex=0.2,col="black",
#   asp=1,xlim=c(xc-r_max2,xc+r_max2),ylim=c(yc+r_max2,
#    yc-r_max2),xlab = NULL,ylab=NULL, ann= T, main=paste("b", bnr2), axes=TRUE)

# with points for scaling
plot(coords$x, coords$y, pch=16, cex=0.2,col="black",
    asp=1,xlim=c(xc-r_max2,xc+r_max2),ylim=c(yc+r_max2,
    yc-r_max2),xlab = NULL,ylab=NULL, ann= F, axes=F)
# points(xc, yc, pch = 16, cex=1.5, col = "black", asp=1) #centre of PC
# points(xc+r_max, yc+r_max, pch=16, cex=1.5, col="black", asp=1) #point for scaling
# points(xc-r_max, yc+r_max, pch=16, cex=1.5, col="black", asp=1) #point for scaling
# points(xc-r_max, yc-r_max, pch=16, cex=1.5, col="black", asp=1) #point for scaling
# points(xc+r_max, yc-r_max, pch=16, cex=1.5, col="black", asp=1) #point for scaling
dev.off()
#

##dy-range of window (required for scale factor in program 'sequence_of_lines.R')
ylim <- c(yc+r_max2, yc-r_max2)
ylim[1] - ylim[2]

##calculation of window-size
par("usr")
dy_window_plot <- abs(par("usr")[3] - par("usr")[4]) #range of window

##output plot parameter
setwd(home_dir)
plotPar[5] <- dy_window_plot
plotPar_orig <- plotPar
f1 <- paste("./data/",Img_name,"/param_b",bnr2,".txt",sep="") #change
write.table(plotPar,file=f1)
f2 <- paste("./data/",Img_name,"/param_b",bnr2,sep="")
save(plotPar, file=f2) #parameter xc, yc, r_max, alpha, dy_window_plot
#

#input image
f1 = paste('./data/',Img_name,'/images/b',bnr2,'_new8.tif',sep = "")
b_new8 <- readImage(f1)
display(b_new8, method="raster")
#

##partition of object?
cat("partition of object? - no parts: 0, two parts: 1 (first object) or 2 (second object) or 3 (third object)","\n")

if (proc_mode == "demo") {
  k_part = "0"
} else {
  k_part <- readline("type partition-type= ") #when object must be parted -> type 1 or 2 or 3 
}

if (k_part == "0") { #no partition of object
  part <- "no_part"
}

if (k_part == "1") { #first part
  part <- "2parts_1"
}

if (k_part == "2") { #second part
  part <- "2parts_2"
}

if (k_part == "3") { #third part
  part <- "3parts_3"
}

if (part == "2parts_1" || part == "2parts_2" || part == "3parts_3") {
  
  if (attr_lab == "above100") {
    bnr2_part <- bnr2
    bnr2 <- as.numeric(substr(bnr2,1,3))
    bnr2_orig <- bnr2
    p_pos <- "cor_sep"
  } else {
    bnr2_part <- bnr2
    bnr2 <- as.numeric(substr(bnr2,1,2))
    bnr2_orig <- bnr2
    p_pos <- "cor_sep"
  } #end if-else
    
}

if(part != "no_part" && p_pos == "cor_sep") {
  setwd(home_dir2)
  source(paste("./spObj/spObj_extract_single_building_v",v_nr,".R",sep="")) #special object
}

##output of file with PC-coordinates (required in program 'line_detection.R')
coords[1,]
coords2 <- subset(coords, select=c(x,y))
head(coords2)
N1 <- length(coords$x)
x_dat <- rep(0,N1)
y_dat <- rep(0,N1)
idx <- rep(0,N1)
idxy <- cbind(idx, x_dat, y_dat)
idxy <- coords2 #use of old object name

#idxy
rownames(idxy) <- 1 : N1
head(idxy)
nrow(idxy)
setwd(home_dir)
bnr2
fname2 <- paste("./data/",Img_name,"/idxy_LCM_b",bnr2,".csv", sep="") #image
write.table(idxy, fname2,  sep= " ", row.names=T) ##output of pixel cluster for one building
#end of output

cat("end of script 'extract_single_building.R' ","\n") 
cat("continue with 'line_detection.R' ","\n")
setwd(home_dir2)
source(paste("line_detection_v",v_nr,".R", sep=""))
###################################################################################


