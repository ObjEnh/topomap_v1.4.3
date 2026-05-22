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
  names(xy_5pts) <- c("x","y")
  xy_5pts
  
  ##plot of outline with vertices & line-numbers onto enlarged orthoimage
  n_x1 <- length(b13_angle_df2$nr_center)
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
  points(as.integer(pc3$col-orig_x), as.integer(pc3$row-orig_y), 
           pch=20, asp=1, cex=0.3, col="green")
  points(xc-orig_x,yc-orig_y,pch=3, asp=1, cex=1.3, col="red")
  points(intsec_linepair_vertex_coord2[,3]-orig_x,
           (-intsec_linepair_vertex_coord2[,4] - orig_y),
           pch=20, asp=1, cex=1.5, col="red")
  lines(xy_5pts[,2]-orig_x, (-xy_5pts[,3]-orig_y),  col="blue", asp=1, type="l", lwd=2, lty=1)
    
  #loop
  i=1
  
  while(i <= n_x) {
    text(centers_PC[i,2]-orig_x,(-centers_PC[i,3]-orig_y), labels=centers_PC[(i),1],
         pos=2, offset = 0.5, cex = 1, col = "red") 
    i=i+1
  } #end while-loop

  for (i in vec_y) {
    cat("i=",i,"\n") 
    text(intsec_linepair_vertex_coord2[i,3]-orig_x,(-intsec_linepair_vertex_coord2[i,4]-orig_y), 
           labels = intsec_linepair_vertex_coord2[i,2], 
           pos=2, offset = 0.7, cex = 1, col = "white")
  } #end for-loop
  
  cat("table with line-pairs,vertex/corner-number,coordinates(x,y)","\n")
  print(intsec_linepair_vertex_coord2)
  
  #end of plot of outline with vertexes & line-numbers onto enlarged orthoimage
  
  ##plot of coordinates and connecting lines of object onto orthoimage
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
  #orig_y
  points((xc-orig_x),(yc-orig_y),pch=3, asp=1, cex=1.3, col="red")
  points(pc3$col-orig_x,pc3$row-orig_y,pch=20,asp=1,cex=0.3,col="green")
  lines((b$Points_x-orig_x),(b$Points_y-orig_y),col="red",asp=1,type="l",lwd=2,lty=1)
  
  #plot of lines one by one
  display(img_uds,method = "raster")
  points((xc-orig_x),(yc-orig_y),pch=3, asp=1, cex=1.3, col="red")
  points(pc3$col-orig_x,pc3$row-orig_y,pch=20,asp=1,cex=0.3,col="green")
  
  #loop
  for (i in vec_y) {
    cat("i=",i,"\n")
    b$Points_x_red[i] <- b$Points_x[i]-orig_x
    b$Points_x_red[i+1] <- b$Points_x[i+1]-orig_x
    b$Points_y_red[i] <- b$Points_y[i]-orig_y
    b$Points_y_red[i+1] <- b$Points_y[i+1]-orig_y
    lines(b$Points_x_red[i:(i+1)],b$Points_y_red[i:(i+1)],
          col="blue",asp=1,type="l",lwd=2,lty=1)
  } #end for-loop
  
  #end of plot at large scale 
  
  cat("does the result agree with the orthoimage (large scale) ?","\n")
  
  if (proc_mode == "demo") {
    cat("if demo - type Y ","\n")
  }
  
  answ <- readline ("type Y or N: ")
  
  if (answ == "N") {
    cat ("start again with this object and select other values for 'cas' and/or 'sek' ","\n")
    setwd(home_dir2)
    source(paste("extract_single_building_v",v_nr,".R",sep = ""))  
  }

  ##plot of coordinates and connecting lines of object onto orthoimage
  #small scale 
  setwd(home_dir)
  fname12 <- paste("./results/",Img_name,"/b",bnr2,"_coord_adj_plot.txt",sep="")
  b <- read.table(fname12,header=T)
  cat("plot of orthoimage", "\n")
  k1 <- nrow(b)
  names(b) <- c("Points_nr","Points_x","Points_y")
  b$Points_y <- (-b$Points_y) #change to img-system
  b2 <- b[,2:3]
  b2
  b2_mod <- b2
  b2_mod[,2] <- b2$Points_y + orig_y_extr
  b2_mod <- b2_mod[,1:2]
  #plot of final results onto orthoimage (small scale)
  setwd(OrgImgPathname)
  img_ref <- readImage(OrgImgFilename2)
  display(img_ref, method = "raster")
  
  i <- 0
  while(i < k1) {
    i <- i+1
    lines(b2_mod, col="white", asp=1, type="l", lwd=2, lty=1)
  } #end while

  cat("does the result agree with the orthoimage (small scale) ?","\n")
  
  if (proc_mode == "demo") { 
    answ = "Y" #automated
  } else {
    answ <- readline ("type Y or N: ") #interaction required
  }
  
  if (answ == "N") {
    cat ("start again with this object and select other values for 'cas' and/or 'sek' ","\n")
    setwd(home_dir2)
    source(paste("extract_single_building_v",v_nr,".R",sep = ""))  
  }
  
  if (answ == "Y") {
    
    #plot onto Ground Truth (small scale)
    setwd(OrgGtsPathname)
    img_GTS <- readImage(OrgGtsFilename)
    display(img_GTS, method="raster")
    display(img_GTS)
    i <- 0
    while(i < k1) {
      i <- i+1
      lines(b2, col="red", asp=1, type="l", lwd=2, lty=1)
    } #end while
    
    #plot onto Ground Truth (large scale)
    GTS_uds <- img_GTS[orig_x:wind_x, orig_y:wind_y, 1:3]
    display(GTS_uds, method="raster")
    
    for (i in vec_y) {
      cat("i=",i,"\n")
      b$Points_x_red[i] <- b$Points_x[i]-orig_x
      b$Points_x_red[i+1] <- b$Points_x[i+1]-orig_x
      b$Points_y_red[i] <- b$Points_y[i]-orig_y
      b$Points_y_red[i+1] <- b$Points_y[i+1]-orig_y
      lines(b$Points_x_red[i:(i+1)],b$Points_y_red[i:(i+1)],
            col="red",asp=1,type="l",lwd=2,lty=1)
    } #end for-loop i
  
  } #end if answ="Y")
  
  cat("Test on agreement with the Ground Truth","\n")
  
  if (proc_mode == "demo") {
    cat("if demo - type Y ","\n")
  }

  answ <- readline("does the result agree with the Ground Truth? type Y or N: ")
  

  if (answ == "Y") { 
  
    if (Img_name == "ISPRS7") { 
    
    #plot object onto map (Ground Truth, map_ISPRS7)
    par(mai = c(1.02,0.82,0.82,0.42)) #setup of margins/plot region [inches]
    x=0
    y=0
    plot(x,-y, pch=3, cex=1.5,  cex.axis = 1.2, cex.lab=1.5, col="red", asp=1, xlim=c(1,1887), ylim=c(-2557,-1), 
         axes = TRUE, ann = T, frame.plot = TRUE, main = paste("building #", bnr2," of image '",Img_name,"'",sep = ""))
    
    } #end image "ISPRS7"
  
    if (Img_name == "ISPRS1") { 
      #plot object onto map (Ground Truth, map_ISPRS7)
      par(mai = c(1.02,0.82,0.82,0.42)) #setup of margins/plot region [inches]
      x=0
      y=0
      plot(x,-y, pch=3, cex=1.5,  cex.axis = 1.2, cex.lab=1.5, col="red", asp=1, xlim=c(1,1919), ylim=c(-2569,-1), 
           axes = TRUE, ann = T, frame.plot = TRUE, main = paste("building #", bnr2," of image '",Img_name,"'",sep = ""))
    } #end plot on image ISPRS1
  
    fname12 <- paste("./results/",Img_name,"/b",bnr2,"_coord_adj_plot.txt",sep="")
    setwd(home_dir)
    b <- read.table(fname12,header=T)
    k1 <- nrow(b)
    names(b) <- c("Points_nr","Points_x","Points_y")
    b3 <- b[,2:3]
    print(b3)
    cat("plot of building-outline","\n")

    #loop
    i <- 0
    
    while(i < k1) {
      i <- i + 1
      lines(b3, col="black", asp=1, type="l", lwd=1, lty=1)
    } #end loop while
    
  } else { #poor agreement
    cat ("start again with this object and select other values for 'cas' and/or 'sek' ","\n")
    setwd(home_dir2)
    source(paste("extract_single_building_v",v_nr,".R",sep = ""))  
  } #end if-else
  
  #store bnr2 in a file containing all processed buildings
  setwd(home_dir)
  fname15 <- paste("./results/",Img_name,"/b_all.txt",sep="")
  write.table(bnr2, file= fname15, row.names = F, col.names = F, append=TRUE)
  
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
    
  } #end if answ2 = "N"
  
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
  #param_adj_b109.txt
  #input adjusted line parameters (theta,ro)
  # fname9 <- paste("./data/",Img_name,"/param_adj_b",bnr2,".txt", sep="")
  # B6 <- read.table(fname9)
  # B6
  #
  #"lnr" "theta_ang" "ro_pixel" "n_pixel" "theta_adj" "ro_adj" "np"
  #setwd("C:/Users/Joachim/R_programs/topomap/topomap_v1.4.3/data")
  phi_deg <- (-B5_6$theta_angle) #change to math-system
  phi_deg
  
  ##correction for b18
  # phi_deg[3]<-phi_deg[1]-2.5
  # phi_deg[7]<-(phi_deg[7]-2.5)
  #phi_deg[9]<-(phi_deg[9]-2.5)
  phi_deg
  #change of ro
  # ind=7
  # x <- center_pts[ind,2]
  # y <- center_pts[ind,3]
  # phi_deg[ind]
  # theta_math = -phi_deg[ind]
  # theta_math_arc=theta_math/omega
  # y <- -y #change to math_system
  # #y
  # ro_math_mod <- round(x*cos(theta_math_arc) + y*sin(theta_math_arc),digits=1)
  # ro_math_mod 
  # B5_6[ind,6] <- ro_math_mod 
  # B5_6 #end of correction b18
  ############
  #ro_ind <- round((-ro_math - ro_1)/ro_step + 1) #test
  #ro_ind <- round((ro_math - ro_1)/ro_step + 1)
  #cat("ro_index= ", ro_ind, "\n")
  #theta_img
  #
  ## intersection of lines
  #B8 <- B7_seq
  #B8 #matrix with proper sequence
  #phi_deg <- (-B8$theta_adj)
  phi_deg
  phi <- (phi_deg/180)*pi
  m <- length(phi_deg) #number of lines in object
  
  #matrix elements for m lines
  A <- matrix(nrow=2*m, ncol=m) #matrix
  A[,] <- 0
  A <- design_mat(m,phi)
  #x0 <- B8$ro_adj
  #x0 <- B5_6$ro_pixel 
  x0 <- B5_6$ro_pixel
  x0
  #x0[8] <- -x0[8] #change of sign
  b0 <- A %*% x0 #calculation of intersections
  b0 #approximate coordinates (math-system)
  
  ###
  #output of approximate coordinates of polygon corners (vertices)
  setwd(home_dir)
  fname12 <- paste("./data/",Img_name,"/b",bnr2,"_coord_appr.txt",sep="")
  b0
  write.table(b0,fname12,sep="  ")
  ##plot of intersected points
  
  #input
  b0_1 <- read.table(fname12,col.names=("xy"))
  b0_1
  
  # fname <- paste("./data/",Img_name,"/idxy_LCM_b",bnr2,".csv",sep="")
  # idxy <- read.table(fname)
  # n_r_1 <- length(idxy$x)
  # 
  # #loop
  # i=1
  # 
  # while(i <= n_r_1) {
  #   x <- idxy$x[i]
  #   y <- idxy$y[i]
  #   points(x, -y, pch=20, cex=0.7, col="red", asp=1) 
  #   i <- i+1 
  # }
  
  #end of plot of all points
  
  ##plot of approximate corner coordinates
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
    x <- Points_x[i]
    y <- Points_y[i]
    points(x,-y, pch=20, cex=1.5, col="blue", asp=1)
  }
  
  b_xy <- cbind(Points_x,Points_y)
  dimnames(b_xy)[[2]] <- list("x","y")
  cat("approximate coordinates of corners:","\n")
  print(b_xy)
  #
  PC_nr2 <- PC_nr 
  PC_nr2[n_pts+1] <- PC_nr[1]
  PC_nr2
  b_xy2 <- cbind(PC_nr2,b_xy)
  dimnames(b_xy)[[2]] <- list("x","y")
  cat("approximate coordinates of corners:","\n")
  b_xy2 
  setwd(home_dir)
  f5 <- paste("./results/",Img_name,"/man","/b",bnr2,"_intsec_linepair_vertex_coord2.txt",sep="")
  write.table(b_xy2,row.names = TRUE,f5)
  intsec_linepair_vertex_coord2 <- read.table(f5)
  names(intsec_linepair_vertex_coord2) <- c("vertex_nr","x","y")
  cat("table with line-pairs,vertex/corner-number,coordinates(x,y)","\n")
  print(intsec_linepair_vertex_coord2)
  #
  setwd(home_dir)
  fname12 <- paste("./data/",Img_name,"/b",bnr2,"_coord_appr.txt",sep="")
  #b0_1 <- read.table(fname12,col.names=("xy"))
  b0_1 <- read.table(fname12)
  names(b0_1)="xy"
  b0_2 <- b0_1
  print(intsec_linepair_vertex_coord2)
  #
  # cat("are corrections of coordinates necessary? type Y or N: ","\n")
  # answ <- readline(prompt= " ")
  # 
  # if (answ == "Y") {
  #   setwd(home_dir1)
  #   source(paste("spObj_plot_results_on_references_v",v_nr,".R",sep = "")) 
  # }
  #corrections: b18
  # intsec_linepair_vertex_coord2[1,2]=-264.7
  # intsec_linepair_vertex_coord2[3,2]=-239.6
  # intsec_linepair_vertex_coord2[5,2]=-342.8
  # #intsec_linepair_vertex_coord2[9,2]=-342.8
  # intsec_linepair_vertex_coord2[11,2]=-264.7
  intsec_linepair_vertex_coord2
  
  ##plot of approximate coordinates
  display(img_uds,method = "raster")
  intsec_linepair_vertex_coord2
  #points(-(intsec_linepair_vertex_coord2$x+orig_x_img),(intsec_linepair_vertex_coord2$y-orig_y_img), 
  #       pch=20, cex=1.5, col="blue", asp=1)
  points((intsec_linepair_vertex_coord2$x-orig_x_img),(intsec_linepair_vertex_coord2$y-orig_y_img), 
         pch=20, cex=1.5, col="blue", asp=1)
  
  # lines(-(intsec_linepair_vertex_coord2$x+orig_x_img),(intsec_linepair_vertex_coord2$y-orig_y_img), 
  #        col="red", asp=1,lwd=2, lty=1)
  lines((intsec_linepair_vertex_coord2$x-orig_x_img),(intsec_linepair_vertex_coord2$y-orig_y_img), 
          col="red", asp=1,lwd=2, lty=1)
  
  
  cat("are corrections of coordinates necessary? type Y or N: ")
  answ <- readline("answer: ")
  
  if (answ == "Y") {
    setwd(home_dir1)
    source("spObj_plot_results_on_references_v1.4.3.R")
  }
  
  #store corrected approximate coordinates
  #input
  # intsec_linepair_vertex_coord2
  # setwd(home_dir)
  # fname12 <- paste("./data/",Img_name,"/b",bnr2,"_coord_appr.txt",sep="")
  # #b0_1 <- read.table(fname12,col.names=("xy"))
  # b0_1 <- read.table(fname12)
  # names(b0_1)="xy"
  # b0_2 <- b0_1
  
  
  # b0_2$xy[1] <- intsec_linepair_vertex_coord2[1,2]
  # b0_2$xy[2] <- intsec_linepair_vertex_coord2[1,3]
  # b0_2$xy[3] <- intsec_linepair_vertex_coord2[2,2]
  # b0_2$xy[4] <- intsec_linepair_vertex_coord2[2,3]
  # b0_2$xy[5] <- intsec_linepair_vertex_coord2[3,2]
  # b0_2$xy[6] <- intsec_linepair_vertex_coord2[3,3]
  # b0_2$xy[7] <- intsec_linepair_vertex_coord2[4,2]
  # b0_2$xy[8] <- intsec_linepair_vertex_coord2[4,3]
  # b0_2$xy[9] <- intsec_linepair_vertex_coord2[5,2]
  # b0_2$xy[10] <- intsec_linepair_vertex_coord2[5,3]
  # b0_2$xy[11] <- intsec_linepair_vertex_coord2[6,2]
  # b0_2$xy[12] <- intsec_linepair_vertex_coord2[6,3]
  # b0_2$xy[13] <- intsec_linepair_vertex_coord2[7,2]
  # b0_2$xy[14] <- intsec_linepair_vertex_coord2[7,3]
  # b0_2$xy[15] <- intsec_linepair_vertex_coord2[8,2]
  # b0_2$xy[16] <- intsec_linepair_vertex_coord2[8,3]
  # b0_2$xy[17] <- intsec_linepair_vertex_coord2[9,2]
  # b0_2$xy[18] <- intsec_linepair_vertex_coord2[9,3]
  # b0_2$xy[19] <- intsec_linepair_vertex_coord2[10,2]
  # b0_2$xy[20] <- intsec_linepair_vertex_coord2[10,3]
  #
  
  #checkplot
  ##plot of approximate coordinates
  display(img_uds,method = "raster")
  
  intsec_linepair_vertex_coord2
  points((intsec_linepair_vertex_coord2$x-orig_x_img),(intsec_linepair_vertex_coord2$y-orig_y_img), 
         pch=20, cex=1.5, col="blue", asp=1)
  intsec_linepair_vertex_coord2
  lines((intsec_linepair_vertex_coord2$x-orig_x_img),(intsec_linepair_vertex_coord2$y-orig_y_img), 
        col="red", asp=1,lwd=2, lty=1)
  
  ##continue after correction of special Object
  print(b0_2)
  setwd(home_dir)
  fname12 <- paste("./data/",Img_name,"/b",bnr2,"_coord_appr.txt",sep = "")
  write.table(b0_2,fname12)
  #setwd(home_dir)
  #f5 <- paste("./results/",Img_name,"/man","/b",bnr2,"_intsec_linepair_vertex_coord2.txt",sep="")
  #getwd()
  #f5
  #intsec_linepair_vertex_coord2
  #write.table(intsec_linepair_vertex_coord2,fname12)
  #intsec_linepair_vertex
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
  
  ## weigthed average of angles
  
  phi_deg
  phi_deg_mod <- phi_deg
  phi_deg_mod
  
  #if special, use "support_plot_results_on_reference", #11
  
  ##manual correction for b18
  # phi_deg_mod[2] <- phi_deg_mod[2]-180+2.5
  # phi_deg_mod[4] <- phi_deg_mod[4]-180+2.5
  # phi_deg_mod[10] <- phi_deg_mod[10]-180+2.5
  #end correction for b18
  
  
  # if (phi_deg[1]-phi_deg[2] > 0) { #replace by general solution
  #   phi_deg_mod[2]<- phi_deg[2]+90
  #   phi_deg_mod[4]<- phi_deg[4]+90
  #   phi_deg_mod[6]<- phi_deg[6]+90
  #   # phi_deg_mod[8]<- phi_deg[8]+90
  # } else {
  #   phi_deg_mod[2]<- phi_deg[2]-90
  #   phi_deg_mod[4]<- phi_deg[4]-90
  #   phi_deg_mod[6]<- phi_deg[6]-90
  #   # phi_deg_mod[8]<- phi_deg[8]-90
  # }
  #error: manual correction b3
  # ang1[2] <- -21.48
  # ang1[6] <- -24.86
  # ang1[8] <- -22.78
  #ang1
  
  ##generation of theta_average (orthogonal lines)
  idx_even <- seq(2, length(phi_deg), by = 2)
  idx_odd  <- idx_even - 1
  diffs <- phi_deg[idx_odd] - phi_deg[idx_even]
  adjustment <- ifelse(diffs > 0, +90, -90)
  phi_deg_mod <- phi_deg
  phi_deg_mod[idx_even] <- phi_deg[idx_even] + adjustment
  phi_deg_mod
  ang1 <- phi_deg_mod
  len1
  theta_average <- w_av(ang1,len1)
  theta_average
  #
  phi_deg_mod2 <- phi_deg
  phi_deg_mod2[1:n_pts] <- theta_average
  phi_deg_mod2
  # if (phi_deg[1]-phi_deg[2] > 0) {
  #   phi[2]<- phi[2]-90
  #   phi[4]<- phi[4]-90
  #   phi[6]<- phi[6]-90
  #   # phi[8]<- phi[8]-90
  # } else {
  #   phi[2]<- phi[2]+90
  #   phi[4]<- phi[4]+90
  #   phi[6]<- phi[6]+90
  #   # phi[8]<- phi[8]+90
  # }
  idx_even <- seq(2, length(phi_deg), by = 2)
  idx_odd  <- idx_even - 1
  diffs <- phi_deg[idx_odd] - phi_deg[idx_even]
  adjustment <- ifelse(diffs > 0, -90, +90)
  phi <- phi_deg_mod2
  phi[idx_even] <- phi_deg_mod2[idx_even] + adjustment
  phi
  #end orthogonal lines
  # solution for b18
  # for (i in idx_odd) {
  #   phi[idx_even] <- -89.908263
  # }
  # 
  # for (i in idx_even) {
  #   phi[idx_even] <- -179.908263216
  # }
  
  #phi[4]= phi[4]-180
  # phi_deg_mod
  # phi_mod <- c(-156.883,-109.069,-19.069,-156.883,-66.883)
  # phi <- phi_mod
  ##test
  # phi_deg= c(-63.435, -150.255, -67.011, -152.592, -75.324, -143.130)
  # phi <- phi_deg
  # idx <- seq(2, length(phi_deg), by = 2)
  # adjustment <- if (phi_deg[1] - phi_deg[2] > 0) -90
  # phi[idx] <- phi[idx] + adjustment
  # phi
  # ##
  #other solution
  # idx_even <- seq(2, length(phi_deg), by = 2)
  # idx_odd  <- idx_even - 1
  # 
  # diffs <- phi_deg[idx_odd] - phi_deg[idx_even]
  # 
  # adjustment <- ifelse(diffs > 0, -90, 90)
  # 
  # phi <- phi_deg
  # phi[idx_even] <- phi[idx_even] + adjustment
  # phi
  
  # ##tilpasning
  # idx_even <- seq(2, length(phi_deg), by = 2)
  # idx_odd  <- idx_even - 1
  # diffs <- phi_deg[idx_odd] - phi_deg[idx_even]
  # adjustment <- ifelse(diffs > 0, +90, -90)
  # phi_deg_mod <- phi_deg
  # phi_deg_mod[idx_even] <- phi_deg[idx_even] + adjustment
  # phi_deg_mod
  # ##
  phi_arc <- (phi/180)*pi
  m <- length(phi) #number of lines in object
  
  #matrix elements for m lines
  A_adj <- matrix(nrow=2*m, ncol=m) #matrix
  A_adj[,] <- 0
  A_adj <- design_mat(m,phi_arc)
  A_adj
  
  ##input of approximate coordinates
  setwd(home_dir)
  fname12 <- paste("./data/",Img_name,"/b",bnr2,"_coord_appr.txt",sep = "")
  #b01 <- read.table(fname12,col.names="xy")
  b01 <- read.table(fname12)
  b01 #approximate corner coordinates
  #corrections
  #b01$V1[5]=-239.6
  #b01$V1[13]=-359.3
  b <- rep(0,m)
  b <- b01$xy
  n_b <-length(b01$xy)
  b_mat <- matrix(nrow=n_b,ncol=2)
  b_mat <- as.data.frame(b_mat)
  b_mat[1:n_b,1] <- b
  b_mat[1:n_b,2] <- 1 #orthogonal lines
  names(b_mat)[1:2] <- c("coo","ortho")
  b_mat
  ##
  #b_xy_vertex <- b_xy[1:n_PC,]
  b_xy_vertex <- b_xy[1:n_nonortholines2,]
  b_xy_vertex <- as.data.frame(b_xy_vertex)
  b_xy_vertex$ortho <- 1
  b_xy_vertex
  vec <- 1 : n_nonortholines2
  
  #loop
  # for (i in vec) { 
  #   
  #   if (abs(angle_dif[i]) <= thr_ang) { 
  #     b_xy_vertex$ortho[i] <- 1
  #   } else {
  #     b_xy_vertex$ortho[i] <- 0
  #   } #end if-else
  #   
  # } #end for-loop  
  
  b_xy_vertex
  
  ##
  i <- 1
  j <- 1
  #loop i
  
  while (i <= n_pts) {
    b_mat[j,2] <- b_xy_vertex$ortho[i]
    b_mat[(j+1),2] <- b_xy_vertex$ortho[i]
    i <- i + 1
    j <- 2*i - 1
  } #end of loop i
  
  b_mat
  b <- b_mat$coo
  b
  ##adjustment of coordinates
  p <- adjust_coord(A_adj,b) #function call
  p #adjusted coordinates x,y
  m1 <- length(p[,1])
  m2 <- m1/2
  
  ##checks by plotting the results
  
  #plot of adjusted corner coordinates
  Points_x <- rep(0,(m2+1))
  Points_x[m2+1] <- p[1,1] #repeat first point (x-coordinate)
  
  k <- 1
  i <- 1
  #loop i
  while(i <= (2*m2 - 1)) {
    Points_x[k] <- p[i,1]
    k <- k + 1
    i <- i + 2
  } #end loop i
  Points_x
  
  Points_y <- rep(0,m2+1)
  Points_y[m2+1] <- p[2,1] #repeat first point (y-coordinated)
  k <- 1
  i <- 2
  
  #loop i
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
  colnames(b_seri_xy2) <- c("nr","x","-y")
  b_seri_xy2
  k1 <- m2
  
  #plot
  i <- 0
  
  #loop i
  while(i < k1) {
    i <- i + 1
    x <- b_seri_xy2[i,2]
    y <- b_seri_xy2[i,3]
    xy <- b_seri_xy2[,2:3]
    points(x,y, pch=20, cex=1.5, col="red", asp=1)
    #points(x,-y, pch=20, cex=1.5, col="green", asp=1)
  }
  
  xy <- b_seri_xy2[,2:3]
  xy
  lines(xy,  col="green", asp=1, type="l", lwd=2, lty=1)
  
  cat("adjusted coordinates:","\n")
  print(b_seri_xy2)
  
  #change to math-coordinates
  vec6 <- 1 : (n_nonortholines+1)
  for (i in vec6) {   
    # b_seri_xy2[i,2] <- -b_seri_xy2[i,2] 
    # b_seri_xy2[i,3] <- b_seri_xy2[i,3]
    b_seri_xy2[i,2] <- b_seri_xy2[i,2] 
    b_seri_xy2[i,3] <- -b_seri_xy2[i,3]
  }
  b_seri_xy2 # coordinates in math_system
  
  ## output of final coordinates 
  
  #output of final coordinates (math-system)
  setwd(home_dir)
  fname14 <- paste("./results/",Img_name,"/b",bnr2,"_coord_adj_plot.txt",sep="")
  write.table(b_seri_xy2, fname14)
  
##end of adjustment of corner coordinates
  
  # #plot graph (small scale)
  # par(mai = c(1.02,0.82,0.82,0.42)) #setup of margins/plot region [inches]
  # x=0
  # y=0
  # plot(x,y, pch=3, cex=1.5,  cex.axis = 1.2, cex.lab=1.5, col="red", asp=1, xlim=c(1,8000), ylim=c(-8000,-1),
  #      axes = TRUE, ann = T, frame.plot = TRUE, main = paste("building #", bnr2," of image '",Img_name,"'",sep = ""))
  # points(intsec_linepair_vertex_coord2$x,intsec_linepair_vertex_coord2$y,type="p", col="red", pch=20, cex=1)
  # points(intsec_linepair_vertex_coord2$x,intsec_linepair_vertex_coord2$y, type="l", col="green", lty=1, lwd=2)
  # #
  # 
  
  ##plot graph (large) scale)
  # dev.list()
  # dev.set(2)
  par(mai = c(1.02,0.82,0.82,0.42)) #setup of margins/plot region [inches]
  # x <- xc
  # y <- yc
  # x <- xc_img
  # y <- yc_img
  x <- xc_LCM
  y <- yc_LCM
  #r_max2 <- 1.1 * r_max
  r_max2=abs((orig_x_img - wind_x_img)/2)
  #
  # plot(x,-y, pch=3, cex=2, col="red", asp=1, xlim=c(xc - r_max2,xc + r_max2),
  #      ylim=c(-(yc + r_max2),-(yc - r_max2)), ann = TRUE, axes = TRUE,
  #      main=paste("b ",bnr2, sep=("")))
  # points(intsec_linepair_vertex_coord2$x,intsec_linepair_vertex_coord2$y,
  #        type="l", col="blue", lty=1, lwd=2, asp=1)
  
  #plot graph (coordinate system: extract)
  # orig_x_extr=0
  # orig_y_extr=3200
  # xc_graf <- xc_img + orig_x_extr; yc_graf <- yc_img + orig_y_extr
  
  # plot(x,-y, pch=3, cex=2, col="red", asp=1, xlim=c(xc - r_max2,xc + r_max2),
  #      ylim=c(-(yc + r_max2),-(yc - r_max2)), ann = TRUE, axes = TRUE,
  #      main=paste("b ",bnr2, sep=("")))
  # plot(x,-y, pch=3, cex=2, col="red", asp=1, xlim=c(xc_img - r_max2,xc_img + r_max2),
  #      ylim=c(-(yc_img + r_max2),-(yc_img - r_max2)), ann = TRUE, axes = TRUE,
  #      main=paste("b ",bnr2, sep=("")))
  plot(x,-y, pch=3, cex=2, col="red", asp=1, xlim=c(xc_LCM - r_max2,xc_LCM + r_max2),
       ylim=c(-(yc_LCM + r_max2),-(yc_LCM - r_max2)), ann = TRUE, axes = TRUE,
       main=paste("b ",bnr2, sep=("")))
  # points(intsec_linepair_vertex_coord2$x,intsec_linepair_vertex_coord2$y,
  #        type="l", col="blue", lty=1, lwd=2, asp=1)
  # points(b_seri_xy2[,2]- orig_x_extr, b_seri_xy2[,3] + orig_y_extr,
  #        type="l", col="blue", lty=1, lwd=2, asp=1)
  #points(b_seri_xy2[,2], b_seri_xy2[,3],
  #      type="l", col="blue", lty=1, lwd=2, asp=1)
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
    area <- sum((df[-1, x_col] + df[-nrow(df), x_col]) *
                  (df[-1, y_col] - df[-nrow(df), y_col])) / 2
    print(area)
    
    if (area > 0) { #when y-coordinates are negative
      df <- df[nrow(df):1, ]
    }
    
    return(df)
  } #end of function 'ensure_ccw_df2'
  
  #df
  b_seri_xy3 <- b_seri_xy2[-nrow(b_seri_xy2),]
  b_seri_xy3_df <- data.frame(b_seri_xy3)
  b_seri_xy3_ccw <- ensure_ccw_df2(b_seri_xy3_df)
  b_seri_xy3_ccw 
  names(b_seri_xy3_ccw) <- c("nr","x","y")
  row.names(b_seri_xy3_ccw) <- 1 : nrow(b_seri_xy3_ccw)
  b_seri_xy3_ccw
  #end of direction of sequence
  
  #plot vertex numbers onto enlarged graph
  n_x <- length(b_seri_xy3_ccw$x)
  vec_y <- 1 : n_x
  setwd(home_dir3)
  #f6 = "./2025_1km_6316_560/b305_center_pts.txt" #subject of change
  f6 = paste("./2025_1km_6316_560/b",bnr2,"_center_pts.txt",sep = "")
  f6
  center_pts <- read.table(f6)
  center_pts 
  
  for (i in vec_y) {
    #browser()
    cat("i=",i,"\n")
    cat("vertex_nr= ", vec_y[i],"\n")
    # text(b_seri_xy3_ccw$x[i]- orig_x_extr,b_seri_xy3_ccw$y[i]+ orig_y_extr,
    #      labels = vec_y[i], pos=2, offset = 0.7, cex = 1, col = "green")
    text(b_seri_xy3_ccw$x[i]-orig_x_LCM,-b_seri_xy3_ccw$y[i]-orig_y_LCM,
         labels = vec_y[i], pos=2, offset = 0.7, cex = 1, col = "red")
    cat("line-nr= ", center_pts[i,1],"\n")
    text(center_pts[i,2]-orig_x_LCM,center_pts[i,3]-orig_y_LCM,
         labels = center_pts[i,1], pos=2, offset = 0.7, cex = 1, col = "blue")
  } #end for-loop
  
  #end of plot of outline with vertex-numbers onto enlarged graph
  
  ##plot vertex numbers onto enlarged orthoimage
  #plot onto orthoimage (large scale)
  display(img_uds,method = "raster") #image "uds"
  b_seri_xy2 #math-coordinates in img_system
  # plotRGB(img_uds_302)
  #display(img_rgb_302_EBI,method = "raster")
  points((-b_seri_xy2[,2]-orig_x_img),(-b_seri_xy2[,3]-orig_y_img),
         type="l", col="blue", lty=1, lwd=2, asp=1)
  points((-b_seri_xy2[,2]-orig_x_img),(-b_seri_xy2[,3]-orig_y_img),
         type="p", col="red", pch=20, cex=1,asp=1)
  #test
  # vec=1:(n_nonortholines+1)
  # b_seri_xy2
  # for (i in vec) { 
  # points((b_seri_xy2[,2][i]-orig_x_img),(-b_seri_xy2[,3][i]-orig_y_img),pch=3,
  #        type="l", col="blue", lty=1, lwd=2, asp=1)
  # }
  center_pts
  
  #test xc/yc
  #points(xc-orig_x, yc-orig_y,
  #       type="p", pch=20, col="red", cex=2, asp=1)
  # points(xc-orig_x_img, -yc - orig_y_img,
  #        type="p", pch=20, col="red", cex=2, asp=1)
  # points(xc_img - orig_x_img, yc_img - orig_y_img,
  #        type="p", pch=20, col="red", cex=1, asp=1)
  points(xc_LCM - orig_x_img, yc_LCM - orig_y_img + orig_y_LCM,
         type="p", pch=3, col="cyan", cex=1, asp=1) #center of uds
  #points(plotPar[1]-orig_x, plotPar[2]-orig_y,
  #       type="p", pch=20, col="blue", cex=2, asp=1)
  
  vec5=1:n_nonortholines2
  
  for (i in vec5) {
    points(center_pts[i,2]-orig_x_img, center_pts[i,3,]-orig_y_img,type="p", pch=20, col="green", cex=1, asp=1)
  }
  
  #
  b_seri_xy3_ccw
  center_pts
  n_x <- nrow(b_seri_xy2)-1
  
  vec_y <- 1 : n_x
  
  for (i in vec_y) {
    #browser()
    cat("i=",i,"\n")
    cat("vertex_nr= ", vec_y[i],"\n")
    text((b_seri_xy3_ccw$x[i]-orig_x_img), -b_seri_xy3_ccw$y[i]-orig_y_img,
         labels = vec_y[i], pos=2, offset = 0.7, cex = 1, col = "red") #vertex labels
    cat("line-nr= ", center_pts[i,1],"\n")
    text(center_pts[i,2]-orig_x_img, center_pts[i,3]-orig_y_img,
         labels = center_pts[i,1], pos=2, offset = 0.7, cex = 1, col = "blue") #line labels
  } #end for-loop
  
  #end of plot of outline with vertex-numbers onto enlarged orthoimage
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
  b_seri_xy3_ccw$x <- -b_seri_xy3_ccw$x 
  ##storage of coordinates (ccw)
  setwd(home_dir)
  b_seri_xy3_ccw #math-system
  f5 <- paste("./results/",Img_name,"/man/b",bnr2,"_adj_coord_nonortho_only.txt",sep="")
  f5
  write.table(b_seri_xy3_ccw,f5)
  
  #store building label (bnr2) in a file containing all processed buildings
  setwd(home_dir)
  fname15 <- paste("./results/",Img_name,"/b_all.txt",sep="")
  write.table(bnr2, file= fname15, row.names = F, col.names = F, append=TRUE)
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
  lines(intsec_linepair_vertex_coord2[,3]-orig_x, 
        (-intsec_linepair_vertex_coord2[,4]-orig_y),col="white",asp=1,type="l",lwd=2,lty=1)
  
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
    text(intsec_linepair_vertex_coord3[i,3]-orig_x,(-intsec_linepair_vertex_coord3[i,4]-orig_y),
         labels = intsec_linepair_vertex_coord3[i,2],
         pos=2, offset = 0.7, cex = 1, col = "white")
  } #end for-loop
  
  #end of plot of outline with vertex-numbers onto enlarged orthoimage
  
  ##storage of coordinates (ccw)
  setwd(home_dir)
  f5 <- paste("./results/",Img_name,"/RDP/b",bnr2,"_intsec_linepair_vertex_coord3.txt",sep="")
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

#cat("end of software package 'topomap'\n")
#invokeRestart("abort")
###############################################################################
