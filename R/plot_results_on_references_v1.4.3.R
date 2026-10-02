##plot of results on references (orthoimage,Ground Truth)
##plot of results on graph
##name of script: plot_results_on_references.R
cat("version_number= ",v_nr,"\n")
##examples: ISPRS data: image ISPRS7/LCM1, ISPRS1/LCM2, ISPRS4/SVL_5, ISPRS4/DLR10
##instruction: use supplementing scripts if necessary 
##author: Joachim Höhle
#GNU General Public License (GPL)
cat("####################################################################","\n")
cat("start of program 'plot_results_on_references.R'","\n")

#input of table with line-pair, vertex-number and final coordinates (x,y)
##plotting of results onto orthoimage 
#large scale
#cases=1,2,3,4,5,6

if (cas == "extr_wd" || cas == "4_long" || cas == "100_all" 
    || cas == "100_all+nonortho") { 
  setwd(home_dir)
  f5 <- paste("./results/",Img_name,"/b",bnr2,"_intsec_linepair_vertex_coord.txt",sep="")
  intsec_linepair_vertex_coord2 <- read.table(f5)
  names(intsec_linepair_vertex_coord2) <- c("line_pair","vertex_nr","x","y")
  cat("table with line-pairs,vertex/corner-number,coordinates(x,y)","\n")
  print(intsec_linepair_vertex_coord2)
  
  #input of table with line-pair, vertex-number and final coordinates (x,y)
  setwd(home_dir)
  f5 <- paste("./results/",Img_name,"/b",bnr2,"_intsec_linepair_vertex_coord.txt",sep="")
  intsec_linepair_vertex_coord2 <- read.table(f5)
  names(intsec_linepair_vertex_coord2) <- c("line_pair","vertex_nr","x","y")
  cat("table with line-pairs,vertex/corner-number,coordinates(x,y)","\n")
  print(intsec_linepair_vertex_coord2)
  #
  f6 <- paste("./results/",Img_name,"/b",bnr2,"_coord_adj_plot.txt",sep="")
  xy_5pts <- read.table(f6)
  xy_5pts <- read.table(f6, )
  names(xy_5pts) <- c("nr","x","y")
  xy_5pts <- xy_5pts[-1]
  xy_5pts
  ##plot of outline with vertices & line-numbers onto enlarged orthoimage
  n_x1 <- length(b13_angle_df2$nr_center)
  #n_x1 <- length(b2_angle_df2$nr_center)
  centers_PC <- matrix(nrow=n_x1,ncol=3) #new
  vec <- 1:n_x1
  for (i in vec) { 
    centers_PC[i,1] <- b13_angle_df2$nr_center[i]
    centers_PC[i,2] <- b13_angle_df2$x_centre[i]
    centers_PC[i,3] <- (-b13_angle_df2$y_centre[i])
  }
  centers_PC
  
  display(img_uds,method = "raster")
  n_x <- length(PC_nr)
  vec_y <- 1 : (n_x + 1)
  #browser()
  points(as.integer(pc3$col-orig_x_img), as.integer(orig_y_extr+pc3$row-orig_y_img), 
           pch=20, asp=1, cex=0.3, col="green")
  points(xc-orig_x_img,orig_y_extr+yc-orig_y_img,pch=3, asp=1, cex=1.3, col="red")
  points(intsec_linepair_vertex_coord2[,3]-orig_x_img,
           (-intsec_linepair_vertex_coord2[,4] - orig_y_img),
           pch=20, asp=1, cex=1.5, col="red")
  lines(xy_5pts[,1]-orig_x_img, (-xy_5pts[,2]-orig_y_img),  col="blue", asp=1, type="l", lwd=2, lty=1)
    
  #loop
  i=1
  
  while(i <= n_x) {
    text(centers_PC[i,2]-orig_x,(-centers_PC[i,3]-orig_y), labels=centers_PC[(i),1],
         pos=2, offset = 0.5, cex = 1, col = "red") 
    i=i+1
  } #end while-loop

  for (i in vec_y) {
    cat("i=",i,"\n") 
    text(intsec_linepair_vertex_coord2[i,3]-orig_x_img,(-intsec_linepair_vertex_coord2[i,4]-orig_y_img), 
           labels = intsec_linepair_vertex_coord2[i,2], 
           pos=2, offset = 0.7, cex = 1, col = "white")
  } #end for-loop
  
  cat("table with line-pairs,vertex/corner-number,coordinates(x,y)","\n")
  print(intsec_linepair_vertex_coord2)
  
  #end of plot of outline with vertexes & line-numbers onto enlarged orthoimage
  
  ##plot of coordinates and connecting lines of object onto orthoimage (large scale)
  setwd(home_dir)
  fname12 <- paste("./results/",Img_name,"/b",bnr2,"_coord_adj_plot.txt",sep="")
  b <- read.table(fname12)
  cat("plot of orthoimage", "\n")
  k1 <- nrow(b)
  names(b) <- c("Points_nr","Points_x","Points_y")
  b$Points_y <- (-b$Points_y) #change to img-system
  #
  cat("plot of building outline on top of orthoimage","\n")
  display(img_uds,method = "raster")
  n_x <- length(PC_nr)
  vec_y <- 1 : n_x
  orig_y <- (-orig_y_math) #change to img-system
  points((xc-orig_x),(yc-orig_y),pch=3, asp=1, cex=1.3, col="red")
  points(pc3$col-orig_x,pc3$row-orig_y,pch=20,asp=1,cex=0.3,col="green")
  lines((b$Points_x-orig_x_img),(b$Points_y-orig_y_img),col="red",asp=1,type="l",lwd=2,lty=1)
  
  #plot of lines one by one
  display(img_uds,method = "raster")
  points((xc-orig_x),(yc-orig_y),pch=3, asp=1, cex=1.3, col="red")
  points(pc3$col-orig_x,pc3$row-orig_y,pch=20,asp=1,cex=0.3,col="green")
  
  #loop
  for (i in vec_y) {
    cat("i=",i,"\n")
    b$Points_x_red[i] <- b$Points_x[i]-orig_x_img
    b$Points_x_red[i+1] <- b$Points_x[i+1]-orig_x_img
    b$Points_y_red[i] <- b$Points_y[i]-orig_y_img
    b$Points_y_red[i+1] <- b$Points_y[i+1]-orig_y_img
    lines(b$Points_x_red[i:(i+1)],b$Points_y_red[i:(i+1)],
          col="white",asp=1,type="l",lwd=2,lty=1)
  } #end for-loop
  
  #end of plot at large scale 
  
  cat("does polygon agree with the orthoimage (large scale) ?","\n")
  
  if (proc_mode == "demo") {
    cat("if demo - type Y ","\n")
  }
  
  answ <- readline ("type Y or N: ")
  
  if (answ == "N") {
    cat ("start again with this object and select other values for 'cas' and/or 'sek' ","\n")
    setwd(home_dir2)
    source(paste("extract_single_building_v",v_nr,".R",sep = ""))  
  }

  ##plot of coordinates and connecting lines of object onto orthoimage (small scale) 
  # setwd(home_dir)
  # fname12 <- paste("./results/",Img_name,"/b",bnr2,"_coord_adj_plot.txt",sep="")
  # b <- read.table(fname12,header=T)
  # cat("plot of orthoimage (small scale)", "\n")
  # k1 <- nrow(b)
  # names(b) <- c("Points_nr","Points_x","Points_y")
  # b$Points_y <- (-b$Points_y) #change to img-system
  # b2 <- b[,2:3]
  # b2
  # b2_mod <- b2
  # #b2_mod[,2] <- b2$Points_y + orig_y_img
  # #b2_mod <- b2_mod[,1:2]
  # b2_mod
  # #plot of final results onto orthoimage (small scale)
  # setwd(OrgImgPathname)
  # img_ref <- suppressWarnings(readImage(OrgImgFilename2))
  # display(img_ref, method = "raster")
  # 
  # i <- 0
  # while(i < k1) {
  #   i <- i+1
  #   lines(b2_mod, col="white", asp=1, type="l", lwd=2, lty=1)
  # } #end while
  # 
  # cat("does the result agree with the orthoimage (small scale) ?","\n")
  # 
  # if (proc_mode == "demo") { 
  #   answ = "Y" #automated
  # } else {
  #   answ <- readline ("type Y or N: ") #interaction required
  # }
  # 
  # if (answ == "N") {
  #   cat ("start again with this object and select other values for 'cas' and/or 'sek' ","\n")
  #   setwd(home_dir2)
  #   source(paste("extract_single_building_v",v_nr,".R",sep = ""))  
  # }
  # 
  # if (answ == "Y") {
  #   
  #   #plot onto Ground Truth (small scale)
  #   setwd(OrgGtsPathname)
  #   img_GTS <- readImage(OrgGtsFilename)
  #   display(img_GTS, method="raster")
  #   display(img_GTS)
  #   i <- 0
  #   while(i < k1) {
  #     i <- i+1
  #     lines(b2, col="red", asp=1, type="l", lwd=2, lty=1)
  #   } #end while
  #   
  #   #plot onto Ground Truth (large scale)
  #   GTS_uds <- img_GTS[orig_x:wind_x, orig_y:wind_y, 1:3]
  #   display(GTS_uds, method="raster")
  #   
  #   for (i in vec_y) {
  #     cat("i=",i,"\n")
  #     b$Points_x_red[i] <- b$Points_x[i]-orig_x
  #     b$Points_x_red[i+1] <- b$Points_x[i+1]-orig_x
  #     b$Points_y_red[i] <- b$Points_y[i]-orig_y
  #     b$Points_y_red[i+1] <- b$Points_y[i+1]-orig_y
  #     lines(b$Points_x_red[i:(i+1)],b$Points_y_red[i:(i+1)],
  #           col="red",asp=1,type="l",lwd=2,lty=1)
  #   } #end for-loop i
  # 
  # } #end if answ="Y")
  
  # cat("Test on agreement with the Ground Truth","\n")
  # 
  # if (proc_mode == "demo") {
  #   cat("if demo - type Y ","\n")
  # }
  # 
  # answ <- readline("does the result agree with the Ground Truth? type Y or N: ")
  # 
  # 
  # if (answ == "Y") { 
  # 
  #   if (Img_name == "ISPRS7") { 
  #   
  #   #plot object onto map (Ground Truth, map_ISPRS7)
  #   par(mai = c(1.02,0.82,0.82,0.42)) #setup of margins/plot region [inches]
  #   x=0
  #   y=0
  #   plot(x,-y, pch=3, cex=1.5,  cex.axis = 1.2, cex.lab=1.5, col="red", asp=1, xlim=c(1,1887), ylim=c(-2557,-1), 
  #        axes = TRUE, ann = T, frame.plot = TRUE, main = paste("building #", bnr2," of image '",Img_name,"'",sep = ""))
  #   
  #   } #end image "ISPRS7"
  # 
  #   if (Img_name == "ISPRS1") { 
  #     #plot object onto map (Ground Truth, map_ISPRS7)
  #     par(mai = c(1.02,0.82,0.82,0.42)) #setup of margins/plot region [inches]
  #     x=0
  #     y=0
  #     plot(x,-y, pch=3, cex=1.5,  cex.axis = 1.2, cex.lab=1.5, col="red", asp=1, xlim=c(1,1919), ylim=c(-2569,-1), 
  #          axes = TRUE, ann = T, frame.plot = TRUE, main = paste("building #", bnr2," of image '",Img_name,"'",sep = ""))
  #   } #end plot on image ISPRS1
  # 
  #   fname12 <- paste("./results/",Img_name,"/b",bnr2,"_coord_adj_plot.txt",sep="")
  #   setwd(home_dir)
  #   b <- read.table(fname12,header=T)
  #   k1 <- nrow(b)
  #   names(b) <- c("Points_nr","Points_x","Points_y")
  #   b3 <- b[,2:3]
  #   print(b3)
  #   cat("plot of building-outline","\n")
  # 
  #   #loop
  #   i <- 0
  #   
  #   while(i < k1) {
  #     i <- i + 1
  #     lines(b3, col="black", asp=1, type="l", lwd=1, lty=1)
  #   } #end loop while
  #   
  # } else { #poor agreement
  #   cat ("start again with this object and select other values for 'cas' and/or 'sek' ","\n")
  #   setwd(home_dir2)
  #   source(paste("extract_single_building_v",v_nr,".R",sep = ""))  
  # } #end if-else
  # 
  #store bnr2 in a file containing all processed buildings
  setwd(home_dir)
  fname15 <- paste("./results/",Img_name,"/b_all.txt",sep="")
  #write.table(bnr2, file= fname15, row.names = F, col.names = F, append=TRUE)
  
  ##processing of other objects (buildings)

  answ2 <- readline("other buildings to process? type Y or N: ")
  
  if (answ2 == "Y" && proc_mode == "auto") {
    
    k_y_auto <- k_y_auto + 1 #next building
    
    if (k_y_auto < n_y_auto) {
      setwd(home_dir2)
      source(paste("extract_single_building_v",v_nr,".R",sep = ""))
    } #end if (k_y_auto < n_y_auto)
      
    if (k_y_auto >= n_y_auto) {
      cat(paste("end of processing object ",bnr2, sep = ""),"\n")
      cat("end of processing mode 'auto' ","\n")
      proc_mode <- "NA"
    } #end if (k_y_auto > n_y_auto)
      
  } #end if answ2 = "Y" && proc_mode = "auto"  

  if (answ2 == "Y" && proc_mode != "auto") { 
    setwd(home_dir2)
    source(paste("extract_single_building_v",v_nr,".R",sep = ""))
  }  #end (answ2 = "Y" && proc_mode = "obj_wise")

  if (answ2 == "N") {
    
    #planning a new processing
    answ5 <- readline("do you want to start a complete new processing? type Y or N: ")
    
    if (answ5 == "Y") { 
      setwd(home_dir)
      fname15 <- paste("./results/",Img_name,"/",sep="")
      setwd(fname15)
      file.remove("b_all.txt") #removal of files with numbers of processed objects (buildings)
      #cat("end of program 'plot_results_on_references.R'","\n")
    } else {
      cat("end of program 'plot_results_on_references.R'","\n")
    } #end if-else
    #cat(paste0(rep("x", 90), collapse = ""), "\n")
  } #end if answ2 = "N"
  cat(paste0(rep("x", 90), collapse = ""), "\n")  
} #end of cases=1,2,3,4
################################################################################

if (cas == "nonortho_only") { 
  setwd(home_dir)
  fname10 <- paste("./data/",Img_name,"/b",bnr2,"_B5_6.txt", sep="")
  B5_6 <- read.table(fname10)
  names(B5_6) = c("lnr","V2","V3","V4","theta_angle","ro_pixel","V8","ortho")
  B5_6
  PC_nr <- B5_6$lnr 
  n_pts <- length(PC_nr) #number of points (vertices)
  b13_angle <- matrix(nrow=n_pts,ncol=4)
  b13_angle[,] <- 0
  b13_angle_df <- data.frame(b13_angle)
  names(b13_angle_df) <- c("nr_center","alpha","x_centre","y_centre")
  b13_angle_df
  phi_deg <- (-B5_6$theta_angle) #change to img-system
  phi_deg
  center_pts
  ro2 <- B5_6$ro_pixel
  ro2_cor <- ro2
  
  #test for avoiding angles 90, 270 due to tan-function 
  n_phi <- length(phi_deg)
  vec9 <- 1 : n_phi
  
  for (i in vec9) {
    angle <- phi_deg[i]
    X <- center_pts$x[i]
    Y <- center_pts$y[i]
    
    if (abs(angle) == 90 || abs(angle) == 270) {
      angle_mod = angle - 0.1 #correction to avoid 90/270 degrees,[degrees]
      cat("angle_mod= ",angle_mod, "\n") 
      phi_deg[i] <- angle_mod
      theta_rad <- phi_deg[i]/omega
      ro2_cor[i] <- cos(theta_rad)*X + sin(theta_rad)*Y
      cat("ro2_cor=  ",ro2_cor[i],"\n")
      B5_6$ro_pixel[i] <- ro2_cor[i]
      B5_6$theta_angle[i] <- (-angle_mod) #back to img-system
    } #end if
  } #end test
  
  B5_6
  phi_deg <- B5_6$theta_angle 
  #B5_6$theta_angle <- phi_deg
  phi_deg
  phi <- (phi_deg/180)*pi
  m <- length(phi_deg) #number of lines in object
  
  #matrix elements for m lines
  A <- matrix(nrow=2*m, ncol=m) #matrix
  A[,] <- 0
  A <- design_mat(m,phi)
  x0 <- B5_6$ro_pixel
  b0 <- A %*% x0 #calculation of intersections
  b0 #approximate coordinates (math-system)
  
  ##output of approximate coordinates of polygon corners (vertices)
  
  setwd(home_dir)
  fname12 <- paste("./data/",Img_name,"/b",bnr2,"_coord_appr.txt",sep="")
  write.table(b0,fname12,sep="  ")
  
  ##plot of intersected points
  #input
  b0_1 <- read.table(fname12,col.names=("xy"))
  b0_1
  #end of plot of all points
  
  ##plot of approximate corner coordinates
  display(img_uds,"raster")
  
  #separated in x and y
  Points_x <- rep(0,n_pts+1)
  Points_x[n_pts+1] <- b0_1[1,1]
  k <- 1
  i <- 1
  n2 <- (n_pts*2-1)
  
  while (i <= n2) {
    Points_x[k] <- b0_1[i,1]
    k <- k+1
    i <- i+2
  } #end loop Points_x
  
  Points_y <- rep(0,n_pts+1)
  Points_y[n_pts+1] <- b0_1[2,1]
  k <- 1
  i <- 2
  n3 <- n_pts*2
  while(i <= n3) {
    Points_y[k] <- b0_1[i,1]
    k <- k+1
    i <- i+2
  } #end while-loop
  #
  
  k1 <- n_pts
  
  #loop
  i <- 0
  
  while(i < k1){
    i <- i + 1
    x <- Points_x[i] - orig_x_img
    y <- Points_y[i] - orig_y_img
    points(x,-y, pch=20, cex=1.5, col="blue", asp=1)
  }
  
  b_xy <- cbind(Points_x,Points_y)
  b_xy
  dimnames(b_xy)[[2]] <- list("x","y")
  cat("approximate coordinates of corners:","\n")
  print(b_xy)
  PC_nr2 <- PC_nr 
  PC_nr2[n_pts+1] <- PC_nr[1]
  PC_nr2
  b_xy2 <- cbind(PC_nr2,b_xy)
  dimnames(b_xy)[[2]] <- list("x","y")
  cat("approximate coordinates of corners:","\n")
  b_xy2 
  setwd(home_dir)
  bnr2
  f5 <- paste("./results/",Img_name,"/man","/b",bnr2,"_intsec_linepair_vertex_coord2.txt",sep="")
  write.table(b_xy2,row.names = TRUE,f5)
  intsec_linepair_vertex_coord2 <- read.table(f5)
  names(intsec_linepair_vertex_coord2) <- c("vertex_nr","x","y")
  cat("table with line-pairs,vertex/corner-number,coordinates(x,y)","\n")
  print(intsec_linepair_vertex_coord2)
  setwd(home_dir)
  fname12 <- paste("./data/",Img_name,"/b",bnr2,"_coord_appr.txt",sep="")
  b0_1 <- read.table(fname12)
  names(b0_1)="xy"
  b0_2 <- b0_1
  print(intsec_linepair_vertex_coord2)
  intsec_linepair_vertex_coord2
  
  ##plot of approximate coordinates on orthoimage (large scale)
  display(img_uds,method = "raster")
  intsec_linepair_vertex_coord2
  points((intsec_linepair_vertex_coord2$x-orig_x_img),-intsec_linepair_vertex_coord2$y-orig_y_img, 
         pch=20, cex=1.5, col="blue", asp=1)
  lines((intsec_linepair_vertex_coord2$x-orig_x_img),-intsec_linepair_vertex_coord2$y-orig_y_img, 
          col="red", asp=1,lwd=2, lty=1)
  cat("are corrections of approximate polygon coordinates necessary? type Y or N: ")
  answ <- readline("answer: ")
  
  if (answ == "Y") {
    setwd(home_dir1)
    source("spObj_plot_results_on_references_v1.4.3.R")
  }
  
  ##plot of approximate coordinates
  display(img_uds,method = "raster")
  intsec_linepair_vertex_coord2
  points((intsec_linepair_vertex_coord2$x-orig_x_img),(-intsec_linepair_vertex_coord2$y-orig_y_img), 
         pch=20, cex=1.5, col="green", asp=1)
  intsec_linepair_vertex_coord2 #preliminary polygon
  lines((intsec_linepair_vertex_coord2$x-orig_x_img),(-intsec_linepair_vertex_coord2$y-orig_y_img), 
        col="red", asp=1,lwd=2, lty=1)
  
  ##continue after correction of special object
  print(b0_2)
  setwd(home_dir)
  fname12 <- paste("./data/",Img_name,"/b",bnr2,"_coord_appr.txt",sep = "")
  write.table(b0_2,fname12)
  
  ##generation of length between vertices
  intsec_linepair_vertex_coord2[n_pts+1,] <- intsec_linepair_vertex_coord2[1,]
  len1<-rep(0,n_pts)
  vec <- 1:n_pts
  
  for (i in vec) { 
    len1[i] <- sqrt((intsec_linepair_vertex_coord2$x[i]-intsec_linepair_vertex_coord2$x[i+1])^2 +
      (intsec_linepair_vertex_coord2$y[i]-intsec_linepair_vertex_coord2$y[i+1])^2)
  }
  
  len1

  ##adjustment of corner coordinates
  # weighted average of angles
  
  phi_deg #preliminary values
  vec7 <- 1:length(phi_deg) 
  
  for (i in vec7) {
    if (phi_deg[i] <= -180)  { 
      phi_deg[i] <- phi_deg[i] + 180 
    }
  }
  
  for (i in vec7) {
    if (phi_deg[i] >= 180)  { 
      phi_deg[i] <- phi_deg[i] - 180 
    }
  }
  
  phi_deg
  phi_deg_mod <- phi_deg
  phi_deg_mod
  #if special, use "support_plot_results_on_reference", #11
  
  ## generation of theta_average (orthogonal lines)
  idx_even <- seq(2, length(phi_deg_mod), by = 2)
  idx_odd  <- idx_even - 1
  diffs <- phi_deg_mod[idx_odd] - phi_deg_mod[idx_even]
  adjustment <- ifelse(diffs > 0, 90, -90)
  adjustment
  phi_deg_mod2 <- phi_deg_mod
  phi_deg_mod2
  phi_deg_mod2[idx_even] <- phi_deg_mod2[idx_even] + adjustment
  phi_deg_mod2[idx_even]
  phi_deg_mod2
  ang1 <- phi_deg_mod2
  ang1
  len1
  theta_average <- w_av(ang1,len1) #call of function
  theta_average
  phi_deg_mod3 <- phi_deg_mod2
  phi_deg_mod3[1:n_pts] <- theta_average
  phi_deg_mod3
  idx_even <- seq(2, length(phi_deg_mod3), by = 2)
  idx_even
  adjustment2 <- (-adjustment)
  adjustment2
  phi_deg_mod3
  phi <- phi_deg_mod3
  phi[idx_even] <- phi_deg_mod3[idx_even] + adjustment2
  phi
  phi_arc <- (phi/180)*pi
  m <- length(phi) #number of lines in object
  #matrix elements for m lines
  A_adj <- matrix(nrow=2*m, ncol=m) #matrix
  A_adj[,] <- 0
  A_adj <- design_mat(m,phi_arc)
  A_adj
  
  ## input of approximate coordinates
  setwd(home_dir)
  fname12 <- paste("./data/",Img_name,"/b",bnr2,"_coord_appr.txt",sep = "")
  fname12
  b01 <- read.table(fname12)
  b01 #approximate corner coordinates
  b <- rep(0,m)
  b <- b01$xy
  n_b <- length(b01$xy)
  b_mat <- matrix(nrow=n_b,ncol=2)
  b_mat <- as.data.frame(b_mat)
  b_mat[1:n_b,1] <- b
  b_mat[1:n_b,2] <- 1 #orthogonal lines
  names(b_mat)[1:2] <- c("coo","ortho")
  b_mat
  b_xy_vertex <- b_xy[1:n_nonortholines2,]
  b_xy_vertex <- as.data.frame(b_xy_vertex)
  b_xy_vertex$ortho <- 1
  b_xy_vertex
  #b_xy_vertex$y <- -b_xy_vertex$y #new,change to math-system
  #loop i
  i <- 1
  j <- 1
  
  while (i <= n_pts) {
    b_mat[j,2] <- b_xy_vertex$ortho[i]
    b_mat[(j+1),2] <- b_xy_vertex$ortho[i] 
    i <- i + 1
    j <- 2*i - 1
  } #end of loop i
  
  #change y-coordinates to math-system
  b <- b_mat$coo
  b_math <- b
  idx_even <- seq(2, length(b), by = 2)
  vec8 <- as.vector(idx_even)
  b_math 
  A_adj
  
  ##adjustment of coordinates
  p <- adjust_coord(A_adj,b_math) #function call
  p #adjusted coordinates x,y (math_system)
  m1 <- length(p[,1])
  m2 <- m1/2
  
  ## checks by plotting the results
  
  #plot of adjusted corner coordinates
  Points_x <- rep(0,(m2+1))
  Points_x[m2+1] <- p[1,1] #repeat first point (x-coordinate)
  #loop i
  k <- 1
  i <- 1
  
  while(i <= (2*m2 - 1)) {
    Points_x[k] <- p[i,1]
    k <- k + 1
    i <- i + 2
  } #end loop i
  
  Points_x
  Points_y <- rep(0,m2+1)
  Points_y[m2+1] <- p[2,1] #repeat first point (y-coordinated)
  #loop i
  k <- 1
  i <- 2
  
  while(i <= 2*m2){
    Points_y[k] <- p[i,1]
    k <- k + 1
    i <- i + 2
  } #end loop i
  
  Points_y
  b_seri_xy2 <- matrix(nrow=m2+1, ncol=3)
  b_seri_xy2[,1] <- 1 : (m2+1)
  b_seri_xy2[,2] <- Points_x
  b_seri_xy2[,3] <- Points_y
  b_seri_xy2
  colnames(b_seri_xy2) <- c("nr","x","y")
  b_seri_xy2
  k1 <- m2
  cat("adjusted coordinates:","\n")
  print(b_seri_xy2)
  
  #change to math-coordinates
  # vec6 <- 1 : (n_nonortholines+1)
  # 
  # for (i in vec6) {   
  #   b_seri_xy2[i,2] <- b_seri_xy2[i,2] 
  #   b_seri_xy2[i,3] <- -b_seri_xy2[i,3]
  # }
  
  #b_seri_xy2 # coordinates in math_system
  
  ## output of final coordinates 
  #output of final coordinates (math-system, version plot)
  # setwd(home_dir)
  # fname14 <- paste("./results/",Img_name,"/b",bnr2,"_coord_adj_plot.txt",sep="")
  # fname14
  # write.table(b_seri_xy2, fname14)
  # b_seri_xy2 <- read.table(fname14,header = T)
  # b_seri_xy2
  #end of adjustment of corner coordinates
  
  ##plot graph (large) scale)
  dev.list()
  dev.set(2)
  par(mai = c(1.02,0.82,0.82,0.42)) #setup of margins/plot region [inches]
  par(xaxt = "s", yaxt = "s")
  x <- xc_LCM
  y <- yc_LCM
  r_max2=abs((orig_x_img - wind_x_img)/2)
  
  #plot of coordinate system(img_system)
  plot(x,-y, pch=3, cex=2, col="red", asp=1, xlim=c(xc_LCM - r_max2, xc_LCM + r_max2),
       ylim=c(-(yc_LCM + r_max2),-(yc_LCM - r_max2)), ann = TRUE, axes = TRUE,
       main=paste("b ",bnr2, sep=("")))
  #plot of polygon
  par(xaxt = "s", yaxt = "s")
  dev.list()
  dev.set(2)
  par(mai = c(1.02,0.82,0.82,0.42)) #setup of margins/plot region [inches]
  x <- xc_LCM
  y <- yc_LCM
  r_max2=abs((orig_x_img - wind_x_img)/2)
  b_seri_xy2
  plot(x,-y, pch=3, cex=2, col="red", asp=1, xlim=c(xc_LCM - r_max2, xc_LCM + r_max2),
       ylim=c(-(yc_LCM + r_max2),-(yc_LCM - r_max2)), ann = TRUE, axes = TRUE,
       main=paste("b ",bnr2, sep=("")))
  points(b_seri_xy2[,2] + orig_x_LCM, b_seri_xy2[,3] + orig_y_LCM,
         pch=20, cex=1.5, col="blue", asp=1)
  points(b_seri_xy2[,2]+ orig_x_LCM,b_seri_xy2[,3]+ orig_y_LCM,
          type="l", col="green", lty=1, lwd=2, asp=1) #signs are changed (preliminary solution)
  # 
  # #plot onto orthoimage (small) scale)
  # f5 <- paste("./results/",Img_name,"/man/b",bnr2,"_intsec_linepair_vertex_coord2.txt",sep="")
  # intsec_linepair_vertex_coord2 <- read.table(f5)
  # names(intsec_linepair_vertex_coord2) <- c("vertex_nr","x","y")
  # cat("table with line-pairs,vertex/corner-number,coordinates(x,y)","\n")
  # print(intsec_linepair_vertex_coord2)
  # setwd(OrgImgPathname)
  # img_ref <- readImage(OrgImgFilename2)
  # display(img_ref, method = "raster")
  # lines(intsec_linepair_vertex_coord2[,2], 
  #       (-intsec_linepair_vertex_coord2[,3]),col="white",asp=1,type="l",lwd=2,lty=1)
  # 
  # #plot onto orthoimage (large scale)
  # display(img_uds,method = "raster")
  # lines(intsec_linepair_vertex_coord2[,2]-orig_x, 
  #       (-intsec_linepair_vertex_coord2[,3]-orig_y),col="white",asp=1,
  #       type="l",lwd=2,lty=1)
  
  ## make direction of sequence counter-clockwise (ccw)
  #function
  ensure_ccw_df2 <- function(df, x_col = "x", y_col = "y") {
    # coordinates
    x <- df[[x_col]]
    y <- df[[y_col]]
    # close the polygon
    x_next <- c(x[-1], x[1])
    y_next <- c(y[-1], y[1])

    # signed area (shoelace formula)
    area <- 0.5 * sum(x * y_next - x_next * y)
    cat("area =", area, "\n")
    # reverse order if polygon is clockwise
    if (area < 0) {
      df <- df[nrow(df):1, ]
    }
    return(df)
  }
  #end of function
  
  b_seri_xy3 <- b_seri_xy2[-nrow(b_seri_xy2),]
  b_seri_xy3_df <- data.frame(b_seri_xy3)
  #b_seri_xy3_df
  names(b_seri_xy3_df) <- c("nr","x","y")
  b_seri_xy3_df
  b_seri_xy3_ccw <- ensure_ccw_df2(b_seri_xy3_df) #call of function
  b_seri_xy3_ccw 
  row.names(b_seri_xy3_ccw) <- 1 : nrow(b_seri_xy3_ccw)
  b_seri_xy3_ccw
  #end of direction of sequence
  
  ##plot vertex numbers onto enlarged graph
  n_x <- length(b_seri_xy3_ccw$x)
  vec_y <- 1 : n_x
  setwd(home_dir3)
  f6 = paste("./2025_1km_6316_560/b",bnr2,"_center_pts.txt",sep = "")
  f6
  center_pts <- read.table(f6)
  center_pts 
  
  # for (i in vec_y) {
  #   #browser()
  #   cat("i=",i,"\n")
  #   cat("vertex_nr= ", vec_y[i],"\n")
  #   text(b_seri_xy3_ccw$x[i]-orig_x_LCM, b_seri_xy3_ccw$y[i]+orig_y_LCM,
  #        labels = b_seri_xy3_ccw$nr[i], pos=2, offset = 0.7, cex = 1, col = "red")
  #   cat("line-nr= ", center_pts[i,1],"\n")
  #   #text(center_pts[i,2]-orig_x_LCM,-center_pts[i,3]+orig_y_LCM,
  #   #     labels = center_pts[i,1], pos=2, offset = 0.7, cex = 1, col = "blue")
  # } #end for-loop
  #end of plot of outline with vertex-numbers onto enlarged graph
  
  ## plot vertex numbers onto enlarged orthoimage
  # display(img_uds,method = "raster") #image "uds"
  # b_seri_xy2 #math-coordinates in img_system
  # colnames(b_seri_xy2) <- c("nr","x","y")
  # points((b_seri_xy2[,2]-orig_x_img),-b_seri_xy2[,3]-orig_y_img,
  #        type="l", col="red", lty=1, lwd=2, asp=1)
  # points((b_seri_xy2[,2]-orig_x_img),-b_seri_xy2[,3]-orig_y_img,
  #        type="p", col="green", pch=20, cex=1,asp=1)
  
  ##plot of lines and vertices in uds 
  # vec_y=1:(length(b_seri_xy2[,2])-1)
  # points((b_seri_xy2[,2]-orig_x_img),(b_seri_xy2[,3]-orig_y_img),
  #        type="l", col="blue", lty=1, lwd=2, asp=1)
  # points((b_seri_xy2[,2]-orig_x_img),(b_seri_xy2[,3]-orig_y_img),
  #        type="p", col="red", pch=20, cex=1,asp=1)
  
  #plot labels on enlarged orthoimage
  # for (i in vec_y) {
  # text((b_seri_xy2$x[i]-orig_x_img),(-b_seri_xy2$y[i]-orig_y_img),
  #      labels = b_seri_xy2$nr[i], pos=2, offset = 0.7, cex = 1, col = "green")
  # cat("label= ",b_seri_xy2$nr[i],"\n")
  # }
  #end of plot of polygon-lines and vertices in uds 
  
  #points((b_seri_xy2[,2]-orig_x_img),(-b_seri_xy2[,3]-orig_y_img),
  #       type="p", col="red", pch=20, cex=1,asp=1)
  # setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/GeoDK_vector/vertex_GeoDKV_img")
  # f5 <- "65_img.txt" #transformed coordinates
  # v_img <- read.table(f5, header = T)
  # v_img
  # v_img2 <- v_img
  # v_img2 <- rbind(v_img,v_img[1,])
  # #names(v_img2) <- c("V1","V2","V3","V4")
  # #n_file <- length(v_img2$V1)
  # #row.names(v_img2) <- 1:n_file
  # v_img2
  # points((v_img2$V3-orig_x_img),(-v_img2$V4-orig_y_img),
  #        type="l", col="yellow", lty=1, lwd=2, asp=1)
  # points(v_img$V3-orig_x_img, -v_img$V4-orig_y_img,type="p", col="white", pch=20, cex=1,asp=1)
  # vec_y2 <- 1:length(v_img2$V3)
  # for (i in vec_y2) {
  #   text((v_img2$V3[i]-orig_x_img),(-v_img2$V4[i]-orig_y_img),
  #      labels = i, pos=2, offset = 0.7, cex = 1, col = "yellow")
  #   cat("label= ",i,"\n")
  # }
  # 
  # #digitize (test)
  # co_b2 <- locator(6)
  # co_b2
  # orig_x_img
  # orig_y_img=3200
  # co_b2_img <- co_b2
  # co_b2_img$x <- round(co_b2$x+orig_x_img)
  # co_b2_img$y <- round(co_b2$y+orig_y_img)
  # co_b2_img
  # #store
  # setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/results")
  # f1="co_b2_img.txt"
  # write.table(co_b2_img,f1)
  # co_b2_img <- read.table(f1)
  # co_b2_img
  # #read original result
  # # setwd("C:/Users/Joachim/R_programs/topomap/topomap_v1.4.3/results/2025_1km_6316_560/man")
  # # f2="b2_adj_coord_nonortho_only.txt"
  # setwd("C:/Users/Joachim/R_programs/topomap/topomap_v1.4.3/results/2025_1km_6316_560")
  # f2="b2_coord_adj_plot.txt"
  # b2_adj_coord <- read.table(f2)
  # b2_adj_coord 
  # b2_adj_coord <- round(b2_adj_coord)
  # b2_adj_coord <- b2_adj_coord[1:6,]
  # b2_adj_coord
  # names(b2_adj_coord) <- c("nr","x","y")
  # dif
  # err_x <- co_b2_img$x - b2_adj_coord$x
  # err_x
  # err_y <- co_b2_img$y + b2_adj_coord$y
  # err_y 
  # #
  # #test v61
  # co_v61 <- locator(12)
  # co_v61
  # f2="co_v61.txt"
  # write.table(co_v61,f2)
  # 
  # #test
  # vec=1:(n_nonortholines+1)
  # b_seri_xy2
  # lines((b_seri_xy2[,2]-orig_x_img),(-b_seri_xy2[,3]-orig_y_img), 
  #       col="green", asp=1,lwd=2, lty=1)
  # for (i in vec) {
  # points((b_seri_xy2[,2][i]-orig_x_img),(-b_seri_xy2[,3][i]-orig_y_img),pch=20,
  #         type="p", col="red", lty=1, lwd=2, asp=1)
  # }
  
  #points((b_seri_xy2[,2]-orig_x_img),(b_seri_xy2[,3]-orig_y_img),
  #      type="l", col="green", lty=1, lwd=2, asp=1)
  #lines((intsec_linepair_vertex_coord2$x-orig_x_img),(intsec_linepair_vertex_coord2$y-orig_y_img), 
  #      col="red", asp=1,lwd=2, lty=1)
  
  
  # center_pts
  # 
  # #test xc/yc
  # #points(xc-orig_x, yc-orig_y,
  # #       type="p", pch=20, col="red", cex=2, asp=1)
  # # points(xc-orig_x_img, -yc - orig_y_img,
  # #        type="p", pch=20, col="red", cex=2, asp=1)
  # # points(xc_img - orig_x_img, yc_img - orig_y_img,
  # #        type="p", pch=20, col="red", cex=1, asp=1)
  # points(xc_LCM - orig_x_img, yc_LCM - orig_y_img + orig_y_LCM,
  #        type="p", pch=3, col="cyan", cex=1, asp=1) #center of uds
  # #points(plotPar[1]-orig_x, plotPar[2]-orig_y,
  # #       type="p", pch=20, col="blue", cex=2, asp=1)
  # 
  #vec5=1:n_nonortholines2
  
  # for (i in vec5) {
  #   points(center_pts[i,2]-orig_x_img, center_pts[i,3,]-orig_y_img,type="p", pch=20, col="blue", cex=1, asp=1)
  # }
  # 
  
  ## plot of final lines on enlarged orthoimage (ccw-coordinates)
  display(img_uds,method = "raster") #image "uds"
  b_seri_xy3_ccw2 <- b_seri_xy3_ccw
  b_seri_xy3_ccw2[5,] <- b_seri_xy3_ccw2[1,]
  b_seri_xy3_ccw2
  center_pts
  n_x <- nrow(b_seri_xy2)-1
  points((b_seri_xy3_ccw2[,2]-orig_x_img),(-b_seri_xy3_ccw2[,3]-orig_y_img),
         type="l", col="green", lty=1, lwd=2, asp=1)
  #points((-b_seri_xy3_ccw2[,2]-orig_x_img),(b_seri_xy3_ccw2[,3]-orig_y_img),
  #      type="l", col="green", lty=1, lwd=2, asp=1)

  vec_y <- 1 : n_x

  for (i in vec_y) {
    #browser()
    cat("i=",i,"\n")
    cat("vertex_nr= ", vec_y[i],"\n")
    text((b_seri_xy3_ccw2$x[i]-orig_x_img), -b_seri_xy3_ccw2$y[i]-orig_y_img,
         labels = vec_y[i], pos=2, offset = 0.7, cex = 1, col = "red") #vertex labels
    cat("line-nr= ", center_pts[i,1],"\n")
    text(center_pts[i,2]-orig_x_img, center_pts[i,3]-orig_y_img,
         labels = center_pts[i,1], pos=2, offset = 0.7, cex = 1, col = "green") #line labels
    points(center_pts[i,2]-orig_x_img, center_pts[i,3]-orig_y_img, type="p", col="blue", pch=20, asp=1)
    points(b_seri_xy3_ccw2[i,2]-orig_x_img,-b_seri_xy3_ccw2[i,3]-orig_y_img, type="p", col="red", pch=20, asp=1)
    points(-b_seri_xy3_ccw2[i,2]-orig_x_img,b_seri_xy3_ccw2[i,3]-orig_y_img, type="p", col="red", pch=20, asp=1)
  } #end for-loop
  # end of plot of outline with vertex-numbers onto enlarged orthoimage
  
  cat("does the result agree with the orthoimage (large scale)?","\n")
  
  if (proc_mode == "demo") {
    cat("if demo - type Y ","\n")
  }
  
  answ <- readline ("type Y or N: ")
  
  if (answ == "N") {
    cat ("start again with this object and select other values for 'cas' and/or 'epsilon' ","\n")
    setwd(home_dir2)
    source(paste("extract_single_building_v",v_nr,".R",sep = ""))  
  }
  
  # if (answ == "Y") {
  #   
  #   #plot onto Ground Truth (GT)
  #   setwd(OrgGtsPathname)
  #   img_GTS <- readImage(OrgGtsFilename)
  #   display(img_GTS, method="raster")
  #   lines(intsec_linepair_vertex_coord2[,3], intsec_linepair_vertex_coord2[,4],col="red",asp=1,type="l",lwd=2,lty=1)
  #   GTS_uds <- img_GTS[orig_x:wind_x, orig_y:wind_y, 1:3]
  #   display(GTS_uds, method="raster")
  #   lines(intsec_linepair_vertex_coord2[,3]-orig_x,-intsec_linepair_vertex_coord2[,4]-orig_y,col="red",asp=1,type="l",lwd=2,lty=1)
  # } #end if answ="Y")
  # 
  # cat("Test on agreement with the Ground Truth","\n")
  # 
  # if (proc_mode == "demo") {
  #   cat("if demo - type Y ","\n")
  # }
  # 
  # answ <- readline("does the result agree with the Ground Truth? type Y or N: ")
  # 
  # if (answ == "N") { 
  #   
  #   cat ("start again with this object and select other values for 'cas' and/or 'epsilon' ","\n")
  #   setwd(home_dir2)
  #   source(paste("extract_single_building_v",v_nr,".R",sep = ""))  
  # } #end if
  # #end of plotting the results for cas=nonortho_only
  # 
  #b_seri_xy3_ccw$x <- -b_seri_xy3_ccw$x #only for branch 'orthoimage'
  b_seri_xy3_ccw #math_system
  #b_seri_xy3_ccw$y <- -b_seri_xy3_ccw$y 
  
  ##storage of coordinates (ccw)
  setwd(home_dir)
  b_seri_xy3_ccw #math-system
  f5 <- paste("./results/",Img_name,"/man/b",bnr2,"_adj_coord_nonortho_only.txt",sep="")
  write.table(b_seri_xy3_ccw,f5)
  
  #store building label (bnr2) in a file containing all processed buildings
  setwd(home_dir)
  fname15 <- paste("./results/",Img_name,"/b_all.txt",sep="")
  #write.table(bnr2, file= fname15, row.names = F, col.names = F, append=TRUE)
  #
  
  ##processing of other objects (buildings)
  answ2 <- readline("other buildings to process? type Y or N: ")
  
  if (answ2 == "Y" && proc_mode == "auto") {
    
    k_y_auto <- k_y_auto + 1 #next object
    
    if (k_y_auto < n_y_auto) {
      setwd(home_dir2)
      source(paste("extract_single_building_v",v_nr,".R",sep = ""))
    } #end if (k_y_auto < n_y_auto)
    
    if (k_y_auto >= n_y_auto) {
      cat(paste("end of processing object ",bnr2, sep = ""),"\n")
      cat("end of processing mode 'auto' ","\n")
      proc_mode <- "NA"
    } #end if (k_y_auto > n_y_auto)
    
  } #end if answ2 = "Y" && proc_mode = "auto"  
  
  if (answ2 == "Y" && proc_mode != "auto") {
    dev.list()
    #dev.off(3)
    setwd(home_dir2)
    source(paste("extract_single_building_v",v_nr,".R",sep = ""))
  }  #end (answ2 = "Y" && proc_mode = "obj_wise")
  
  if (answ2 == "N") {
    
    #planning a new processing
    answ5 <- readline("do you want to start a complete new processing? type Y or N: ")
    
    if (answ5 == "Y") { 
      setwd(home_dir)
      fname15 <- paste("./results/",Img_name,"/",sep="")
      setwd(fname15)
      file.remove("b_all.txt") #removal of files with numbers of processed objects (buildings)
      cat("end of program 'plot_results_on_references.R'","\n")
    } else {
      dev.list()
      #dev.off(3)
      cat("end of program 'plot_results_on_references.R'","\n")
      cat("end of software package 'topomap'","\n")
    } #end if-else
    
  } #end if answ2 = "N"
  
} #end plot of results of cas=nonortho_only

################################################################################
  
if (cas == "nonortho_only_RDP") { 
  dev.list()
  dev.set(2)
  #input of table with line-pair, vertex-number and final coordinates (x,y)
  setwd(home_dir)
  f5 <- paste("./results/",Img_name,"/RDP/b",bnr2,"_intsec_linepair_vertex_coord3.txt",sep="")
  intsec_linepair_vertex_coord2 <- read.table(f5)
  names(intsec_linepair_vertex_coord2) <- c("line_pair","vertex_nr","x","y")
  cat("table with line-pairs,vertex/corner-number,coordinates(x,y)","\n")
  print(intsec_linepair_vertex_coord2) #math-system
  
  #plot graph (small scale)
  par(mai = c(1.02,0.82,0.82,0.42)) #setup of margins/plot region [inches]
  x=0
  y=0
  plot(x,y, pch=3, cex=1.5,  cex.axis = 1.2, cex.lab=1.5, col="red", asp=1, xlim=c(1,8000), ylim=c(-8000,-1),
       axes = TRUE, ann = T, frame.plot = TRUE, main = paste("building #", bnr2," of image '",Img_name,"'",sep = ""))
  points(intsec_linepair_vertex_coord2$x,intsec_linepair_vertex_coord2$y,type="p", col="red", pch=20, cex=1)
  points(intsec_linepair_vertex_coord2$x,intsec_linepair_vertex_coord2$y, type="l", col="green", lty=1, lwd=2)
  
  #plot graph (large) scale)
  dev.list()
  dev.set(2)
  par(mai = c(1.02,0.82,0.82,0.42)) #setup of margins/plot region [inches]
  x <- xc
  y <- yc
  r_max2 <- 1.1 * r_max
  #
  plot(x,-y, pch=3, cex=2, col="red", asp=1, xlim=c(xc - r_max2,xc + r_max2),
       ylim=c(-(yc + r_max2),-(yc - r_max2)), ann = TRUE, axes = TRUE,
       main=paste("b ",bnr2, sep=("")))
  points(intsec_linepair_vertex_coord2$x,intsec_linepair_vertex_coord2$y,type="l", col="blue", lty=1, lwd=2, asp=1)

  #plot onto orthoimage (small) scale)
  cat("table with line-pairs,vertex/corner-number,coordinates(x,y)","\n")
  print(intsec_linepair_vertex_coord2) #img-system
  setwd(OrgImgPathname)
  img_ref <- readImage(OrgImgFilename2)
  display(img_ref, method = "raster")
  #display(img_ref)
  lines(intsec_linepair_vertex_coord2[,3], 
        (-intsec_linepair_vertex_coord2[,4]),col="white",asp=1,type="l",lwd=2,lty=1)
  
  #plot onto orthoimage (large scale)
  display(img_uds,method = "raster")
  # lines(intsec_linepair_vertex_coord2[,3]-orig_x, 
  #       (-intsec_linepair_vertex_coord2[,4]-orig_y),col="white",asp=1,type="l",lwd=2,lty=1)
  lines(intsec_linepair_vertex_coord2[,3]-orig_x_img, 
        (-intsec_linepair_vertex_coord2[,4]-orig_y_img),col="white",asp=1,type="l",lwd=2,lty=1)
  
  ## make direction of sequence counter-clockwise (ccw)
  
  #function
  ensure_ccw_df <- function(df, x_col = "x", y_col = "y") {
    area <- sum((df[-1, x_col] + df[-nrow(df), x_col]) *
                  (df[-1, y_col] - df[-nrow(df), y_col])) / 2
    #print(area)
    
    if (area < 0) {
      df <- df[nrow(df):1, ]
    }
    
    return(df)
  } #end of function
  
  intsec_linepair_vertex_coord3 <- intsec_linepair_vertex_coord2[-nrow(intsec_linepair_vertex_coord2),]
  intsec_linepair_vertex_coord3_ccw <- ensure_ccw_df(intsec_linepair_vertex_coord3)
  intsec_linepair_vertex_coord3_ccw 
  row.names(intsec_linepair_vertex_coord3_ccw) <- 1 : nrow(intsec_linepair_vertex_coord3_ccw)
  intsec_linepair_vertex_coord3_ccw
  #end of direction of sequence
  
  ##plot vertex-numbers
  n_x <- length(intsec_linepair_vertex_coord3$x)
  vec_y <- 1 : n_x

  for (i in vec_y) {
    #cat("i=",i,"\n")
    # text(intsec_linepair_vertex_coord3[i,3]-orig_x,(-intsec_linepair_vertex_coord3[i,4]-orig_y),
    #      labels = intsec_linepair_vertex_coord3[i,2],
    #      pos=2, offset = 0.7, cex = 1, col = "white")
    text(intsec_linepair_vertex_coord3[i,3]-orig_x_img,(-intsec_linepair_vertex_coord3[i,4]-orig_y_img),
         labels = intsec_linepair_vertex_coord3[i,2],
         pos=2, offset = 0.7, cex = 1, col = "white")
  } #end for-loop
  
  #end of plot of outline with vertex-numbers onto enlarged orthoimage
  
  ##storage of coordinates (ccw)
  setwd(home_dir)
  f5 <- paste("./results/",Img_name,"/RDP/b",bnr2,"_intsec_linepair_vertex_coord3.txt",sep="")
  intsec_linepair_vertex_coord3
  write.table(intsec_linepair_vertex_coord3,f5)
  cat("does the result agree with the orthoimage (large scale)?","\n")
  
  if (proc_mode == "demo") {
    cat("if demo - type Y ","\n")
  }
  
  answ3 <- readline ("type Y or N: ")
  
  if (answ3 == "N") {
    cat ("start again with this object and select other values for 'cas' and/or 'epsilon' ","\n")
    setwd(home_dir2)
    source(paste("extract_single_building_v",v_nr,".R",sep = ""))  
  }
  
  #if (answ == "Y") {
  #   
  #   #plot onto Ground Truth (GT)
  #   setwd(OrgGtsPathname)
  #   img_GTS <- readImage(OrgGtsFilename)
  #   display(img_GTS, method="raster")
  #   lines(intsec_linepair_vertex_coord2[,3], -intsec_linepair_vertex_coord2[,4],col="red",asp=1,type="l",lwd=2,lty=1)
  #   #large scale
  #   GTS_uds <- img_GTS[orig_x:wind_x, orig_y:wind_y, 1:3]
  #   display(GTS_uds, method="raster")
  #   lines(intsec_linepair_vertex_coord2[,3]-orig_x,-intsec_linepair_vertex_coord2[,4]-orig_y,col="red",asp=1,type="l",lwd=2,lty=1)
  # } #end if answ="Y")
  # 
  # cat("Test on agreement with the Ground Truth","\n")
  # 
  # if (proc_mode == "demo") {
  #   cat("if demo - type Y ","\n")
  # }
  # 
  # answ4 <- readline("does the result agree with the Ground Truth? type Y or N: ")
  # 
  # if (answ4 == "N") { 
  #     
  #   cat ("start again with this object and select other values for 'cas' and/or 'epsilon' ","\n")
  #   setwd(home_dir2)
  #   source(paste("extract_single_building_v",v_nr,".R",sep = ""))  
  #} #end if
  # 
  
  #store building label (bnr2) in a file containing all processed buildings
  setwd(home_dir)
  fname15 <- paste("./results/",Img_name,"/RDP/b_all.txt",sep="")
  write.table(bnr2, file= fname15, row.names = F, col.names = F, append=TRUE)
  #
  
  
  ##processing of other objects (buildings)
  answ5 <- readline("other buildings to process? type Y or N: ")
  
  if (answ5 == "Y" && proc_mode == "auto") {
    
    k_y_auto <- k_y_auto + 1 #next building
    
    if (k_y_auto < n_y_auto) {
      setwd(home_dir2)
      source(paste("extract_single_building_v",v_nr,".R",sep = ""))
    } #end if (k_y_auto < n_y_auto)
    
    if (k_y_auto >= n_y_auto) {
      cat(paste("end of processing object ",bnr2, sep = ""),"\n")
      cat("end of processing mode 'auto' ","\n")
      proc_mode <- "NA"
    } #end if (k_y_auto > n_y_auto)
    
  } #end if answ2 = "Y" && proc_mode = "auto"  
  
  if (answ5 == "Y" && proc_mode != "auto") {
    dev.list()
    #dev.off(3)
    setwd(home_dir2)
    source(paste("extract_single_building_v",v_nr,".R",sep = ""))
  }  #end (answ2 = "Y" && proc_mode = "obj_wise")
  
  if (answ5 == "N") {
    
    #planning a new processing
    answ6 <- readline("do you want to start a complete new processing? type Y or N: ")
    
    if (answ6 == "Y") { 
      setwd(home_dir)
      fname15 <- paste("./results/",Img_name,"/",sep="")
      setwd(fname15)
      file.remove("b_all.txt") #removal of files with numbers of processed objects (buildings)
      cat("end of program 'plot_results_on_references.R'","\n")
    } else {
      dev.list()
      #dev.off(3)
      cat("end of program 'plot_results_on_references.R'","\n")
    } #end if-else
    
  } #end if answ6 = "N"
  cat("end of software package 'topomap'\n")
} #end of case="nonortho_only_RDP" 

cat("end of software package 'topomap'\n")
cat(paste0(rep("x", 90), collapse = ""), "\n") 

#invokeRestart("abort")
###############################################################################
