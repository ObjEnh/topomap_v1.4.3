## name of script: support_line_detection.R
##purpose: detection of lines for special cases
##ISPRS data (areas #1 and #7 with DT classification training by ISPRS orthoimage #26; #4)
##instruction: please activate external graphical window when using function 'locator()'
##author: Joachim Höhle
##GNU General Public License (GPL)
stop("select script ##")
## contents:

## 1.improving the ro-range in Hough space
## 2.manual detection of line orientation
## 3.search of lines (lnr) with theta_index and plot of line
## 4.determination of approximate line orientation (theta_appr) from angle (alpha_math) 
## 5.search of lines with 'theta_appr + 90?' and 'theta_appr - 90?' 
## 6.interactive detection of rectangular lines by measurement of one pixel in enlarged image
## 7.estimation of object type (cas)
## 8.determination of line number (lnr) by theta_index and ro_index & plot of min. size of line segment
## 9.calculation of ro_ind using theta_index and one measured point
## 10.plot of detected non-ortho-line onto enlarged orthoimage
## 11.calculation of angle (center of object to new center of segment)
## 12.search of index for coordinate
## 13.transformation from xy-system to theta/ro-system
## 14.generate vertex-labels from digitized coordinates
## 15.digitizing of polygon-vertices
## 16.calculation of vertex-labels
## 17.automated and manual generation of line numbers (lnr)
## 18.digitizing of lines in enlarged orthoimage
## 19.digitizing of lines in enlarged orthoimage
################################################################################

## 1. improving the ro-range in Hough-space

# solution after a first calculation with ro_rg = 1
theta_appr_img <- (B[1,1] - 1) * theta_step #for theta_step=5 [degrees]
theta1 <- (-theta_appr_img) + 180
theta1_arc <- theta1/omega
theta2 <- theta1 - 90
theta2_arc <- theta2 / omega
d_safety1=150 #ro_min must be negative (manual change)
d_safety2=150
X <- max(pc2$col); Y <- (-max(pc2$row)) 
ro1_max <- cos(theta1_arc) * X + sin(theta1_arc) * Y
ro1_max <- abs(ro1_max)
ro2_max <- cos(theta2_arc) * X + sin(theta2_arc) * Y
ro2_max <- abs(ro2_max)
X <- min(pc2$col); Y <- (-min(pc2$row))
ro1_min <- cos(theta1_arc) * X + sin(theta1_arc) * Y
ro1_min <- abs(ro1_min )
ro2_min <- cos(theta2_arc) * X + sin(theta2_arc) * Y
ro2_min <- abs(ro2_min)
ro_range <- c(ro1_max, ro2_max, ro1_min, ro2_min) #ro1_max, ro1_min are 
#negative when alpha>90 degrees -> check ro-range!

max_ro <- as.integer(max(ro_range))
min_ro <- as.integer(min(ro_range))
#
min_ro2 <- as.integer(min_ro-d_safety1)
max_ro2 <- as.integer(max_ro+d_safety2)
ro <- seq(min_ro2,max_ro2,by=ro_step)
n_ro <- length(ro)
ro_1 <- ro[1]
ro[n_ro]
ro_rg <- 3

#storage of Hough parameters
save(theta_step, ro_step, ro, ro_1, n_theta, n_ro, ro_rg, file=paste("./data/",Img_name,"/H_par",sep=""))
#continue at line 232 in 'line_detection.R'

#end of script ## 1.
######################################################################################################

## 2. manual determination of line-orientation 
#in orthoimage (large scale) 
#determination of theta_ind
#results must be > 0

dir_meas <- locator(2, type="p", pch=3) #measure 2 points on line
dir_meas
x_ang <- (dir_meas$y[1] - dir_meas$y[2]) / (dir_meas$x[1] - dir_meas$x[2])
alpha_meas <- atan(x_ang) * omega
alpha_math <- (-alpha_meas) #change to math-system
theta_math <- alpha_math + 90
theta_img <- (-theta_math) #change to img-system

if(theta_img < 0) {
  theta_img <- theta_img + 180
}

theta_ind <- round(theta_img/theta_step) + 1
theta_ind # theta_index

cat("theta_ind=", theta_ind, "\n")

if (theta_ind < 90/theta_step) {
  alph_ind <- theta_ind + as.integer(90/theta_step)
} else {
  alph_ind <- theta_ind - as.integer(90/theta_step)
}

cat("alph_ind=", alph_ind, "\n")

#end of script #2.
################################################################################################

## 3. search of lines (lnr) with theta_index and plot of line
#theta_ind <- readline("type theta_index= ")
theta_ind <- as.integer(theta_ind)
thr_line_seg = n_pix/3 #threshold for length of line-segment [pixel]
ct=0
vec <- 1 : length(B2[,1])
k=1.64 #k=approximate scale factor 

for (i in vec) {
  
  if (B2[i,1] == theta_ind && B2[i,3]/k >= thr_line_seg) { 
    cat("i= ", i,"\n")
    print(B2[i, ])
    ct <- ct + 1
  }
  
} #end search of lines with theta_index

cat("counts= ",ct,"\n")  

##search of lines (lnr) with alph_index
theta_ind
ortho_ind <- as.integer(90/theta_step)

if (theta_ind < ortho_ind) {
  alph_ind <- theta_ind + ortho_ind
} else {
  alph_ind <- theta_ind - ortho_ind
}

cat("alph_ind=", alph_ind, "\n")
vec <- 1 : length(B2[,1])
ct=0
k

for (i in vec) {

  if (B2[i,1] == alph_ind && (B2[i,3]/k) >= thr_line_seg) { # k=approximate scale factor
    cat("i= ", i,"\n")
    print(B2[i,])
    ct <- ct + 1
  }

} #end search of lines with alph_index

cat("counts= ",ct,"\n")
#end search of lines with alph_index

##plot of selected line
lnr <- readline("type line number: ") 
lnr <- as.integer(lnr)

#loop
  L_new  <- PC_segment_4(lnr)  
  P <- L_new[[1]]
  n_P <- L_new[[2]]
  P <- P[1:n_P,]
  P <- as.data.frame(P)
  names(P) <- c("idx","x","y")
  P_red <- reduce_pointset(P) 
  head(P_red)
  x_m <- mean(P_red[,2])
  y_m <- mean(P_red[,3]) 
  points(P[,2]-orig_x,(P[,3]-orig_y), pch=".", asp=1, cex=2.0, col="yellow") #see 'Plots' (plot))
  points(P_red[,2]-orig_x,(P_red[,3]-orig_y), pch=".", asp=1, cex=2.0, col="black") #see 'Plots' (plot)
  points(x_m-orig_x, y_m-orig_y, pch=16, asp=1, cex=2.0, col="red")

#plot of selected line onto image extract 
theta_math <- 180 - B4$theta_angle[lnr]

if (theta_math >= 180) {
  theta_math <- theta_math - 180  
}

cat("theta_math= ", theta_math,"\n")
a <- -1/tan(theta_math/omega)
cat("a=",a,"\n")
x <- x_m
y <- y_m 
y_math <- (-y_m) #change to math_system
p2 <- round(x*cos(theta_math/omega) + y_math*sin(theta_math/omega))
b <- round(p2/sin(theta_math/omega))
cat("b= ", b, "\n")
coef = c(b,a)

#calculation of intercept (b2) for image-extract
orig_y_math <- (-orig_y) #change to math-system
b_math <- b
y1 <- a * orig_x + b_math
b2_math <- y1 - orig_y_math
cat("b2_math=", b2_math, "\n")

#change to image-system
b2_img <- round(-b2_math)
a_img <- (-a)
coef2 <- c(b2_img,a_img)

if (is.finite(a_img) && is.finite(b2_img)) {
  abline(coef2, col="red", lty=1, lwd=2, asp=1)
} else {
  ro_l1 <- B4$ro_pixel[lnr]
  ro_l3 <- round(ro_l1 - orig_x)
  lines(c(ro_l3,ro_l3),c(0,wind_y-orig_y),col="red",lty=1,lwd=3,asp=1)
} #end if-else

#
theta_ind <- readline("type theta_index= ")
theta_ind <- as.integer(theta_ind)

ct=0
vec <- 1 : length(B0[,1])

for (i in vec) {
  
  if (B0[i,2] == theta_ind && B0[i,3] == 375) { #B0[i,3] (ro_ind) must  be adapted
    cat("i= ", i,"\n")
    print(B0[i, ])
    ct <- ct + 1
  }
  
} #end search of lines with theta_index

cat("counts= ",ct,"\n")

#end of script ## 3.
################################################################################################

## 4. determination of approximate line orientation (theta_appr) from angle (alpha_math)

alpha_img <- (-alpha_math)
theta_appr <- alpha_img + 90
theta_appr_index <- round(theta_appr/theta_step) + 1
theta_appr_index

#end of script ## 4.
###########################################################################################################

## 5.search of lines with 'theta_appr + 90' and 'theta_appr - 90'

k=1.64 #approximate scale factor for conversion to pixels
n_pix=15 # smallest size of line segment [pixel]
B_red <- subset(B,B[,3] >= n_pix*k) #
x1 <- nrow(B_red)
vec <- 1 : x1

for (i in vec) {
  
  if (B_red[i,1] == theta_appr_index + as.integer(90/theta_step) 
      || B_red[i,1] == theta_appr_index - as.integer(90/theta_step) 
      || B_red[i,1] == theta_appr_index) {
    cat("i=",i,"B=",B[i,],"\n")
  } #end if
  
} #end for-loop 

#note: there should exist at least two lines with theta_appr_index and theta_appr_index +- 90 degrees

#end of script ## 5.
###########################################################################################################

## 6. interactive detection of orthogonal lines 
# by measurement of one pixel in enlarged orthoimage 

#display enlarged ortho_image and PC of building outline

if (orig_x < 0) { #solves problems at edges of orthoimage
   orig_x = 0
}

if (orig_y < 0) {
   orig_y = 0
}

dev.set(2)
img_uds <- img_ref[orig_x : wind_x, abs(orig_y) : wind_y,1:3]
display(img_uds, method = "raster")
#display(img_uds,method = "browser") #display enables zooming
points(xc-orig_x,yc-orig_y,pch=3, asp=1, cex=1.3, col="yellow")
points(as.integer(pc3$col-orig_x), as.integer(pc3$row-orig_y), 
       pch=20, asp=1, cex=0.3, col="green")

#determination of transformation parameter by means of orthoimage (large scale)
#measure two control 2 points (left lower, right upper) and one checkpoint (middle)
L1 <- trans_ortho() 

# measurement of new points (results: x,y)
#orig_y <- (-orig_y) #change to img-system (when 2. and more lines have to be determined)
locator2() #measurement and marking of one pixel's position, includes transformations-matrix


#determination of ortholines 
#theta_ref <- theta_ref - 180 #use if line is plotted orthogonal
detect_meas1() #ro-value may be negativ (watch small scale + window + line segments)
#plot of detected line into enlarged orthoimage
#B5_4_ord #use of ref-line (lnr_ref)
i <- readline("type index of line segment: ") #index in B5_4_ord 
# (value for i has to be changed, observe theta_angle)
i <- as.integer(i)
plot_line_segment(i) #call of function

#plot of scale (min. length of line segment)
#abline(h=(511-orig_y):(522-orig_y))
locator2()
lines(c((x-orig_x),(x+11-orig_x)),c((y-orig_y),(y-orig_y)),type="l", col="red", lty=1, lwd=3)
text((x-orig_x),(y+11-orig_y),"minimum size of line segment", cex=1, col="white")
#end of script 6
################################################################################

## 7. estimation of object type (case)

n_longest_lines <- 8 #number of longest lines after Hough trans (default)
x1 <- B4$theta_index[1 : n_longest_lines]
ce <- matrix(nrow=8, ncol=2)
ce_df <- data.frame(ce)
names(ce_df) <- c("lnr","counts")
ce_df$counts <- 0
#

y1 <- B4$theta_index[1:n_longest_lines]
n1 <- length(y1)
y2 <- rep(0,n1)
y1 <- y1[order(y1,decreasing = F)]
y2[1] <- y1[1]
k <- 2
i <- 2

#loop
while (i <= n1)  {
  
  if (y1[i] != y2[k-1]) {
    y2[k] <- y1[i]
    k <- k + 1
  } #end if
  
  i <- i + 1
} #end while-loop

y2 <- subset(y2,y2>0)
y2
n_y2 <- length(y2)
ce_df <- ce_df[1 : n_y2,]
ce_df$counts
k=1

#loop
for (j in y2) {
  for (i in x1) {
    if (j == i) {
      ce_df$counts[k] <- ce_df$counts[k] + 1
      ce_df$lnr[k] <- j
    } #end if
  } #end loop i
  k <- k+1
} #end loop j
ce_df
ce_df$lnr

#derivation of parameter (ces) for number of orthogonal lines
ces <- 0 #number of orthogonal lines in the first 8 lines at B4 
i <- 1

#loop
while (i <= length(ce_df$lnr)) {
  if (ce_df$lnr[i] == theta_ref_ind || ce_df$lnr[i] == alph_ref_ind) {
    ces <- ces + ce_df$counts[i]
  } #end if
  i <- i+1
} #end while-loop

n_ortholines_1 <- ces
n_nonortholines <- n_longest_lines - n_ortholines_1 #number of non-ortholines at first 8 lines
max_pix <- B4$n_pixel[n_longest_lines] #size of 8th PC

#parameters for estimating of object-type:
cat("max_pix= ", max_pix,"\n") 
cat("n_ortholines_1= ",n_ortholines_1,"\n")
cat("n_nonortholines= ", n_nonortholines,"\n") #number of non-ortholines 
#

##determination of object-type

ty <- fe(max_pix,n_ortholines_1,n_nonortholines) #ty #value is an estimate -> subject of change
cat("suggestion for object type=",ty, "\n")
cat("object types (cas): 1 (extr_wd), 2 (4_long), 3 (100_all), 4 (100_all+nonortho)","\n")

if (ty == 0) {
  cat("suggestion is: 4", "\n") 
}

ty <- readline("type object type= ") #manual input
ty <- as.integer(ty)
cas <- switch(ty,"extr_wd", "4_long", "100_all", "100_all+nonortho")
cat("case= ", cas, "\n")
#end of script ## 7. 
#######################################################################

## 8.determination of line number (lnr) 
#by means of theta_index and ro_index
#using orthoimage (small and large scale)
display(img_ref,method = "raster")
points(xc,yc,pch=3, asp=1, cex=1.3, col="red")
points(as.integer(pc3$col), as.integer(pc3$row), 
       pch=20, asp=1, cex=0.3, col="green")
#
img_uds <- img_ref[orig_x : wind_x, orig_y : wind_y, 1:3]
display(img_uds, method = "raster")
#display(img_uds,method = "browser") #display enables zooming
points(xc-orig_x,yc-orig_y,pch=3, asp=1, cex=1.3, col="red")
points(as.integer(pc3$col-orig_x), as.integer(pc3$row-orig_y), 
       pch=20, asp=1, cex=0.3, col="green")
#k=1.64 #k=approximate scale factor (ISPRS1,ISPRS7)
#kf2=1.00 approximate scale factor (ISPRS4,ISPRS4_DLR10)

#determination of transformation parameter by means of orthoimage (large scale)
#measure two control 2 points (left lower, right upper) and one checkpoint (middle)
L1 <- trans_ortho() #three points are plotted and must be measured by clique on courser

#transformation parameter
D <- matrix(nrow=2, ncol=2)
D[1,1] <- L1[[1]][1,1]
D[1,2] <- L1[[1]][1,2]
D[2,1] <- L1[[1]][2,1]
D[2,2] <- L1[[1]][2,2]
a0 <- L1[[2]][1]
b0 <- L1[[2]][2]
tr_lat <- c(a0,b0)
kf2 <- L1[[3]] #scale factor for plotting into image)

#measurement of two points to determine theta, ro and line number
#required range for alpha_meas: -90 ... +85 degrees -> select proper positions of first and second point

c10 <- locator(2) #standard function of locator
c10

pts10 <- c(c10$x[1],c10$y[1],c10$x[2],c10$y[2])
pts10
loc1 <- c(c10$x[1],c10$y[1]) #first point
loc2 <- c(c10$x[2],c10$y[2]) #second point
#print(tr_lat)
#print(D)

#transformation to image-system (small scale)
pts11 <- tr_lat + D%*%loc1 #first point
pts12 <- tr_lat + D%*%loc2 #second point

#first point
x11 <- pts11[1,1] #x-coordinate
y11 <- pts11[2,1] #y-coordinate
x <<- x11
y <<- y11

#coordinates of first point, small scale
cat("x_coordinate= ",x,sep = "","\n") 
cat("y_coordinate= ",y,sep = "","\n")

#plot of first point in uds
points(x,y,pch=3, asp =1, cex=3,asp=1, col="red") #large scale
points(x-orig_x,y-orig_y,pch=3, asp =1, cex=1,asp=1, col="red") #large scale

#second point
x12 <- pts12[1,1]
y12 <- pts12[2,1]
x <<- x12
y <<- y12

#coordinates of second point, small scale
cat("x_coordinate= ",x,sep = "","\n") 
cat("y_coordinate= ",y,sep = "","\n")

#plot of second point in uds
points(x-orig_x,y-orig_y,pch=3, asp =1, cex=1,asp=1, col="red") #large scale

#mean of the two points
x <- round((x11+x12)/2)
y <- round((y11+y12)/2)

#plot of mean point in uds 
points(x-orig_x,y-orig_y,pch=3, asp =1, cex=2,asp=1, col="white") #large scale
leng <- round(sqrt((x11-x12)^2+(y11-y12)^2))

#plot of mean point in small scale image 
#points(x,y,pch=3, asp =1, cex=2,asp=1, col="blue") #small scale

#
alpha_meas <- atan2((y12 - y11),(x12 - x11)) * omega 
alpha_meas #required range: -90 ... +85 degrees?
alpha_math <- (-alpha_meas) #change to math-system
theta_math <- alpha_math + 90
theta_math_arc <- theta_math/omega

#theta_img_appr = (theta_ind - 1) * theta_step #check table 
#theta_math_appr = 180 - theta_img 

y <- (-y) #change to math_system
ro_math <- x*cos(theta_math_arc) + y*sin(theta_math_arc)
ro_math # [pixel]
b <- ro_math/sin(theta_math_arc) #watch sign

#plot in small scale
b_img <- (-b) #change to img_system
a = (-1/tan(theta_math_arc))
cat("a= ",a,"\n")
a_img <- (-a) #change to img_system
coef <- c(b_img,a_img)

 if (is.finite(a_img)) {
   abline(coef, col="yellow", lty=1, lwd=2, asp=1)
 }  else {
   ro_l1 <- B2$ro_pixel[lnr]
   ro_l2 <- ro_l1 + ro_1
   ro_l3 <- round(ro_l2 - orig_x)
   lines(c(ro_l3,ro_l3),c(0,(wind_y - orig_y)),col="red")
 } #end if-else

#calculation by intercept for image extract (math_system)
orig_y_math <- -orig_y
b2 <- a * orig_x + b - orig_y_math 

#change of parameters to image_system
b2_img <- (-b2)
a_img <- (-a)
coef2 <- c(b2_img,a_img)

# plot in large scale

if (is.finite(a_img)) {
  abline(coef2, col="red", lty=1, lwd=2, asp=1)
}  else {
  ro_l1 <- B2$ro_pixel[lnr]
  ro_l2 <- ro_l1 + ro_1
  ro_l3 <- round(ro_l2 - orig_x)
  lines(c(ro_l3,ro_l3),c(0,(wind_y - orig_y)),col="red")
} #end if-else


##search of line numbers (lnr) with theta_index and ro_ind (image-system)

theta_img <- 180 - theta_math #required range: 0 ..175 degrees 

if (theta_img < 0) {
  theta_img <- theta_img + 180
}

theta_ind <- round(theta_img/theta_step + 1)
cat("theta_ind= ", theta_ind, "\n")

if (theta_ind > 36) {
  cat("such angles are not used in the applied Hough transform -> measure the two points in other sequence")
  theta_ind <- theta_ind - 36
}

theta_ind 

ro_img <- (-ro_math) #change of sign for ro_math? (manual correction!)
#ro_img <- ro_math #no change of sign for ro_math? (manual correction!)
ro_ind <- round((ro_img - ro_1)/ro_step + 1)
cat("ro_index= ", ro_ind, "\n")

head(B0) #calculated with theta_img and image-system (col,row)
vec <- 1 : length(B0[,1])
length(B0[,1])


for (i in vec) {
  
  if (B0[i,2] == theta_ind && B0[i,4] >= round(n_pix*kf)) { 
    print(B0[i, ])
  }
  
} 

n_pix
ro_pixel <- ro_step * (ro_ind - 1) + ro_1
ro_pixel
theta_ind
ro_ind
#
B4[1,]
B4
vec <- 1 : length(B4[,1])
  
for (i in vec) {
  
  #if (B4[i,2] == theta_ind && B4[i,3] == ro_ind && B4[i,7] >= ro_step) { 
  #if (B4[i,2] == theta_ind && B4[i,3] == ro_ind && B4[i,7] >= 2) {
  if (B4[i,2] == theta_ind && B4[i,7] >= ro_step) {
      print(B4[i, ])
  }
  
}

B4

for (i in vec) {
  
  if (B4[i,2] == theta_ind && B4[i,3] == ro_ind) {
    print(B4[i, ])
  }
  
}

for (i in vec) {
  
  if (B4[i,2] == theta_ind && B4[i,6] == ro_pixel) {
    cat("i= ",i,"\n")
    cat("lnr= ", B4[i,1], "\n")
  }
  
  if (B4[i,2] == theta_ind && B4[i,6] == (-ro_pixel)) {
    cat("i= ",i,"\n")
    cat("lnr= ", B4[i,1], "\n")
  }
  
  if (B4[i,2] == theta_ind && B4[i,3] == ro_ind) {
    cat("i= ",i,"\n")
    cat("lnr= ", B4[i,1], "\n") #i=lnr
  }
  
} #end for-loop i

C4 <- B4[order(B4[,6],decreasing = TRUE),] #ordered after ro_pixel
row.names(C4) <- 1 : length(C4[,1])
C4
C5 <- C4
C5[,] <- 0
j=1

for (i in vec) {
  
  if (C4[i,2] == theta_ind && C4[i,7] >= ro_step) {
   C5[j,] <- C4[i,]
   j <- j+1
  }
  
}

C5 <- C5[C5[,1] > 0,]
C5
C6 <- C5[C5[,7] >= leng,]
C6
#find line segment in file C5.txt

lnr=C5[31,1] #change of C5-index
#lnr <- readline("type lnr: ")
#lnr <- as.integer(lnr)
B4[lnr,]

##check of point cluster (PC) in large scale image

PC_number <- lnr
B[PC_number,]
P <- PC_segment_4(PC_number) #generation of point clusters (PC) of one line segment
#head(P)

#plotting of line segment
points(as.integer(pc3$col-orig_x), as.integer(pc3$row-orig_y), 
       pch=20, asp=1, cex=0.3, col="green")
plot_PC(PC_number) #call of function, P_red with col="blue"
#head(P)

#output
setwd(home_dir)
f="./data/ISPRS4_DLR10/C5_33.txt"  #change line number 
write.table(C5,f)
################################################################################

##plot of 'minimum size of line segment'
c10 <- locator(1) #standard function of locator
c10
loc1 <- c(c10$x[1],c10$y[1]) #first point
loc1
pts11 <- tr_lat + D%*%loc1 #first point
pts11
x=pts11[1,1]
y=pts11[2,1]
lines(c((x-orig_x),c((x+11)-orig_x)),c((y-orig_y),(y-orig_y)),type="l", col="red", lty=1, lwd=3)
wd_m <- round(wd*pixel_size2, digits=1) #min. size of line segment
txt2 <- paste("min. size of line segment= ",wd_m,"m",sep="")
text((x-orig_x),((y+11)-orig_y),txt2, cex=1, col="white")

#end of ## 8.search of line numbers with theta_index & ro_index & plot of min. size of line segment
###############################################################################

## 9. calculation of ro_ind using theta_index and one measured point

#input
theta_ind=8 #change value
x=round((dir_meas$x[1]+dir_meas$x[2])/2)+orig_x #point (mean, img_system)
y=round((dir_meas$y[1]+dir_meas$y[2])/2)+orig_y #point (mean, img_system) check!
points(x-orig_x,y-orig_y,pch=16, asp =1, cex=1,asp=1, col="red") #large scale
#points(x,y,pch=16, asp =1, cex=1,asp=1, col="red") #large scale
theta_img = (theta_ind - 1) * theta_step 
theta_math = 180 - theta_img
theta_math_arc=theta_math/omega
y <- -y #change to math_system
y
ro_math <- round(x*cos(theta_math_arc) + y*sin(theta_math_arc))
ro_math 
ro_ind <- round((-ro_math - ro_1)/ro_step + 1) #test
#ro_ind <- round((ro_math - ro_1)/ro_step + 1)
cat("ro_index= ", ro_ind, "\n")

#end of ## 9.
###############################################################################

## 10. plot of detected non-ortho-line onto enlarged orthoimage
#example ISPRS1, b18, line-index (i) in B: 24

#display enlarged ortho_image and plot of PC of building outline
img_uds <- img_ref[orig_x:wind_x,orig_y:wind_y,1:3]
display(img_uds, method = "raster")
points(xc-orig_x,yc-orig_y,pch=3, asp=1, cex=1.3, col="red")
points(as.integer(pc3$col-orig_x), as.integer(pc3$row-orig_y), 
       pch=20, asp=1, cex=0.3, col="green")

B #all lines after Hought trans
i=22 #index in B (value for i must be adapted)
#i=as.integer(i)
B[i,]
cat("PC_nr=", i, "\n")
theta_img <- (B[i,1] - 1) * theta_step

#
lnr <- i #number of point cloud (PC)
PC_seg_P_nP <- PC_segment_4(lnr)
P <- PC_seg_P_nP[[1]] 
n_P <- PC_seg_P_nP[[2]]
setwd(home_dir)
f<-paste("./data/",Img_name,"/b",bnr2,"_",lnr,".txt",sep="")
P <- P[1:n_P,]
head(P)
write.table(P,file=f, sep="   ")
#
P <- read.table(f) #point cloud of first line
head(P)
names(P) <- c("idx","x","y")
nrow1 <- nrow(P)
points(P[,2]-orig_x,P[,3]-orig_y, pch=20, asp=1, cex=0.3, col="yellow") #point 
P_red <- reduce_pointset(P)
points(P_red[,2]-orig_x,P_red[,3]-orig_y, pch='.', asp=1, cex=0.3, col="blue")
x_m <- mean(P_red[,2])
y_m <- mean(P_red[,3]) 
y_m_math <- (-y_m) #adapt to math-system
x <- round(x_m)
y <- round(y_m)
points(x,y, pch=20, asp=1, cex=1.5, col="blue") #point in small scale 
points(x-orig_x,y-orig_y, pch=20, asp=1, cex=1.5, col="blue") #point 

#angles
theta_math <- 180 - theta_img #change to math-system
cat("theta_math= ", theta_math, "\n")
theta_math_arc <- theta_math/omega
a = (-1/tan(theta_math_arc))
cat("a= ",a,"\n")
ro_pixel <- (B[i,2] - 1) * ro_step + ro_1 

p2 <- round(x*cos(theta_math_arc) + y_m_math*sin(theta_math_arc)) #sign of p2 can be + or -
b <- p2/sin(theta_math_arc)
orig_y_math <- (-orig_y) #change to math-system

#calculation by intercept for image-extract (math_system)
b2 <- a * orig_x + b - orig_y_math 

#change of parameter to image_system
b2_img <- (-b2)
a_img <- (-a)
coef2 <- c(b2_img,a_img)
coef3 <- c(-b,-a) #small scale

#plot of line
if (is.finite(a)) {
  abline(coef3, col="red", lty=1, lwd=2, asp=1) #small scale
  #abline(coef2, col="red", lty=1, lwd=2, asp=1) #large scale
}  else {
  ro_l1 <- B5_4_ord$ro_pixel[i]
  ro_l2 <- ro_l1 + ro_1
  ro_l3 <- round(ro_l2 - orig_x)
  lines(c(ro_l2,ro_l2),c(0, (wind_y)),col="red")
  lines(c(ro_l3,ro_l3),c(0, (wind_y-orig_y)),col="red")
} #end if-else

#end of script ## 10.

## 11. calculation of angle (center of object to new center of segment)

#center of object/building
xc <- plotPar[1]
yc <- plotPar[2]
b13_angle_df3 
i2=14 #adapt point (row number in b13_angle_df3) 
x_centre <- b13_angle_df3[i2,3] #to be transferred to spObj_sequence_of_lines_v1.1.R
y_centre <- b13_angle_df3[i2,4] #to be transferred to spObj_sequence_of_lines_v1.1.R

#correction of angle for new midpoint
alpha <- det_of_angle(x_centre,y_centre) #call of function
b13_angle_df3$alpha[i2] <- alpha #correction
b13_angle_df3

#end of ## 11. calculation of angle (center of object to new center of segment)

## 12.search of index for coordinate

#search index for max(simplified_lines_cor$x)
length(simplified_lines_cor$x)
vec <- 1 : length(simplified_lines_cor$x)
round(xy1$x[1])
round(xy1$y[1])

min(simplified_lines_cor$x)
max(simplified_lines_cor$x)



for (i in vec) {
  
  if (simplified_lines_cor$x[i] == max(simplified_lines_cor$x)) {
    cat("i= ", i, "\n")
  }
  
}

for (i in vec) {
  
  if (simplified_lines_cor$x[i] == min(simplified_lines_cor$x)) {
    cat("i= ", i, "\n")
  }
  
}

# end of ## 12.search of index for coordinate

## 13.transformation from xy-system to theta,ro-system

#digitizing
dir_meas <- locator(2) #measure 2 points on line
x_ang <- (dir_meas$y[1] - dir_meas$y[2]) / (dir_meas$x[1] - dir_meas$x[2])
alpha_meas <- atan(x_ang) * omega
alpha_math <- (-alpha_meas) #change to math-system
theta_math <- alpha_math + 90
theta_img <- (-theta_math) #change to img-system

if (theta_img < 0) {
  theta_img <- theta_img + 180
}
#

#measure two control 2 points (left lower, right upper) and one checkpoint (middle)
L1 <- trans_ortho() #three points are plotted and must be measured by clique on courser

#transformation parameter
D <- matrix(nrow=2, ncol=2)
D[1,1] <- L1[[1]][1,1]
D[1,2] <- L1[[1]][1,2]
D[2,1] <- L1[[1]][2,1]
D[2,2] <- L1[[1]][2,2]
a0 <- L1[[2]][1]
b0 <- L1[[2]][2]
tr_lat <- c(a0,b0)
kf2 <- L1[[3]] #scale factor for plotting into image)

#measurement of two points to determine theta, ro and line number
#required range for alpha_meas: -90 ... +85 degrees -> select proper positions of first and second point

c10 <- locator(2) #standard function of locator
c10

pts10 <- c(c10$x[1],c10$y[1],c10$x[2],c10$y[2])
pts10
loc1 <- c(c10$x[1],c10$y[1]) #first point
loc2 <- c(c10$x[2],c10$y[2]) #second point

#transformation to image-system (small scale)
pts11 <- tr_lat + D%*%loc1 #first point
pts12 <- tr_lat + D%*%loc2 #second point

#first point
x11 <- pts11[1,1] #x-coordinate
y11 <- pts11[2,1] #y-coordinate
x <- x11
y <- y11

#coordinates of first point, small scale
cat("x_coordinate= ",x,sep = "","\n")
cat("y_coordinate= ",y,sep = "","\n")

#plot of first point in uds
points(x,y,pch=3, asp =1, cex=3,asp=1, col="red") #large scale
points(x-orig_x,y-orig_y,pch=3, asp =1, cex=1,asp=1, col="red") #large scale

#second point
x12 <- pts12[1,1]
y12 <- pts12[2,1]
x <- x12
y <- y12

#plot of second point in uds
points(x-orig_x,y-orig_y,pch=3, asp =1, cex=1,asp=1, col="red") #large scale

#
alpha_meas <- atan2((y12 - y11),(x12 - x11)) * omega
#alpha <- alpha_meas #required range: -90 ... +85 degrees?
alpha_math <- (-alpha_meas) #change to math-system
theta_math <- alpha_math + 90

#calculation of ro (examples)
theta_ind=10 #change value
x= 269.864934821093 #point (vertex 195,math-system)
y= -781.810244400153
#
x=378.741097918553 #vertex 1, math-system
y=-718.950562327501
#
x=347.016571737633  #vertex 274, math_system
y=-681.142744278041
#points(x-orig_x,y-orig_y,pch=3, asp =1, cex=2,asp=1, col="blue") #large scale
points(x,-y,pch=3, asp =1, cex=2,asp=1, col="green") #small scale

## end of ## 13.transformation from xy-system to theta/ro-system 

## 14.generate vertex-labels from digitized coordinates
#digitize coordinates of vertices
img_uds <- img_ref[orig_x:wind_x,orig_y:wind_y,1:3]
display(img_uds, method = "raster")
points(xc-orig_x,yc-orig_y,pch=3, asp=1, cex=1.3, col="red")
points(as.integer(pc3$col-orig_x), as.integer(pc3$row-orig_y), 
       pch=20, asp=1, cex=0.3, col="green")

dig_coord2 <- matrix(nrow=24,ncol=4)
colnames(dig_coord2) <- c("line_nrs", "vertex_nr", "x","y")

#measurement of vertices to determine theta, ro and line number
#required range for alpha_meas: -90 ... +85 degrees -> select proper positions of first and second point
i=1

while (i <= 24) {
  
  c10 <- locator(1) #standard function of locator
  points(c10$x,c10$y,pch=3, asp =1, cex=1,asp=1, col="red") #large scale
  
  x <- c10$x + orig_x
  y <- c10$y + orig_y
  
  points(x-orig_x,y-orig_y,pch=3, asp =1, cex=1,asp=1, col="white") #large scale
  
  #coordinates of first point, small scale
  cat("x_coordinate= ",x,sep = "","\n") 
  cat("y_coordinate= ",y,sep = "","\n")
  
  #plot of point on orthoimage
  #points(x,y,pch=3, asp =1, cex=3,asp=1, col="red") #large scale
  points(x-orig_x,y-orig_y,pch=3, asp =1, cex=1,asp=1, col="white") #large scale
  
  
  dig_coord2[i,3] <- x
  dig_coord2[i,4] <- -y
  i <- i + 1
}

dig_coord2

lnr_det7 <- rep(0, (n_nonortholines2-1))
n_B4 <- length(B4$lnr)
vec4 <- 1 : n_B4

#write digitized points/vertices to file
setwd(home_dir)
f6 <- "./results/ISPRS4_DLR10/man/b26_intsec_linepair_vertex_coord3.txt"
write.table(dig_coord2,f6)
#
dig_coord4 <- read.table(f6)
colnames(dig_coord4) <- c("line_nrs", "vertex_nr", "x","y")
head(dig_coord4)
n_dig_coord <- length(dig_coord4$vertex_nr)
n_nonortholines2 <- n_dig_coord + 1
dig_coord4[(n_nonortholines2),] <- dig_coord4[1,] #add first point to the list at the end
dig_coord4

#functions

round_to_5 <- function(x) {
  x_r5 <- 5 * sign(x) * floor(abs(x)/5 + 0.5)
  return(x_r5)
} #end function round_to_5

lnr_man <- function() { 
  #stop("step by step")
  #print(x12)
  cat("x11= ",x11,"\n")
  cat("y11= ",y11,"\n")
  cat("x12= ",x12,"\n")
  cat("y12= ",y12,"\n")
  alpha_meas <- atan2((y12 - y11),(x12 - x11)) * omega 
  cat("alpha_meas= ", alpha_meas,"\n")
  alpha_math <- alpha_meas #required range: -90 ... +85 degrees?
  #alpha_math <- alpha_math + 180
  theta_math <- alpha_math - 90
  theta_math
  
  if (theta_math < 0) {
    theta_math <- theta_math + 180
  }
  
  if (theta_math > 180) {
    theta_math <- theta_math - 180
  }
  
  theta_math_arc=theta_math/omega
  #y <- -y #change to math_system
  x <- x11 #changed from x12 to x11
  y <- y11
  ro_math <- x*cos(theta_math_arc) + y*sin(theta_math_arc)
  ro_math
  
  #change to img-system
  theta_img <- 180 - theta_math
  cat("theta_img= ", theta_img, "\n")
  #round to steps of 5
  
  theta_img_r5 <- round_to_5(theta_img)
  cat("theta_img_r5 = ",theta_img_r5,"\n") #required range: 0...175 degree
  #
  ro_img <- (-ro_math)  
  ro_img_r <- round(ro_img)
  cat("ro_img_r = ",ro_img_r,"\n")
  
  for (i in vec4) {
    
    #cat("i= ", i,"\n")
    
    if (B4$theta_angle[i] == theta_img_r5 && B4$ro_pixel[i] == ro_img_r) {
      cat("i= ",i,"\n")
      print(B4$lnr[i]) 
      lnr_det7[k] <- B4$lnr[i]
    }
    
  } #end loop i
  
  lnr_det7
  return(lnr_det7)
  
} #end function lnr_man


#start of calculation of vertex label
n_dig_coord4 <- length(dig_coord4$x)

k=1 #

while (k <= (n_dig_coord4-1)) {
  
  x11 <- dig_coord4$x[k]
  y11 <- dig_coord4$y[k]
  x12 <- dig_coord4$x[k+1]
  y12 <- dig_coord4$y[k+1]
  
  ##calculation of vertex_number (k)
  cat("vertex number= ",k,"\n")
  lnr_det7 <- lnr_man()
  lnr_det7
  k = k + 1
  
} #end of loop k

lnr_det7

#store vertex-numbers
setwd(home_dir)
f6 <- "./results/ISPRS4_DLR10/man/b26_vertex_numbers4.txt"
write.table(lnr_det7,f6)
## end of script ##14.generate vertex-labels from digitized vertices

## 15.digitizing of polygon-vertices

#display of enlarged orthoimage
img_uds <- img_ref[orig_x:wind_x,orig_y:wind_y,1:3]
display(img_uds, method = "raster")
points(xc-orig_x,yc-orig_y,pch=3, asp=1, cex=1.3, col="green")
points(as.integer(pc3$col-orig_x), as.integer(pc3$row-orig_y), 
       pch=20, asp=1, cex=0.3, col="green")
#generation of matrix
n_vert=24 #number of vertices of object (to be changed)
dig_coord2 <- matrix(nrow=n_vert,ncol=4)
colnames(dig_coord2) <- c("line_nrs", "vertex_nr", "x","y")

#measurement of vertices
i=1

while (i <= n_vert) {
  
  c10 <- locator(1) #standard function of locator
  points(c10$x,c10$y,pch=3, asp =1, cex=1,asp=1, col="blue") #large scale
  
  x <- c10$x + orig_x 
  y <- c10$y + orig_y
  
  #check plot
  points(x-orig_x,y-orig_y,pch=3, asp =1, cex=1,asp=1, col="white") #large scale
  
  #coordinates of vertex (small scale)
  cat("x_coordinate= ",x,sep = "","\n") 
  cat("y_coordinate= ",y,sep = "","\n")
  
  cat("i= ",i,"\n")
  dig_coord2[i,3] <- x
  dig_coord2[i,4] <- -y
  i <- i + 1
}

dig_coord2

#write digitized points/vertices to file
setwd(home_dir)
f6 <- "./results/ISPRS4_DLR10/man/b26_intsec_linepair_vertex_coord4.txt"
write.table(dig_coord2,f6)
## end of script 15. digitizing of polygon-vertices


## 16. calculation of vertex-labels
lnr_det7 <- rep(0, (n_nonortholines2-1))
n_B4 <- length(B4$lnr)
vec4 <- 1 : n_B4
ro_rg2=5 #search range:  ro-ro_rg2 ... ro+rg2

dig_coord4 <- read.table(f6)
colnames(dig_coord4) <- c("line_nrs", "vertex_nr", "x","y")
head(dig_coord4)
n_dig_coord <- length(dig_coord4$vertex_nr)
n_nonortholines2 <- n_dig_coord + 1
dig_coord4[(n_nonortholines2),] <- dig_coord4[1,] #add first point to the list at the end
dig_coord4
#functions

round_to_5 <- function(x) {
  x_r5 <- 5 * sign(x) * floor(abs(x)/5 + 0.5)
  return(x_r5)
} #end function round_to_5

lnr_man <- function() { 
  cat("x11= ",x11,"\n")
  cat("y11= ",y11,"\n")
  cat("x12= ",x12,"\n")
  cat("y12= ",y12,"\n")
  alpha_meas <- atan2((y12 - y11),(x12 - x11)) * omega 
  cat("alpha_meas= ", alpha_meas,"\n")
  alpha_math <- alpha_meas #required range: -90 ... +85 degrees?
  alpha_math <- alpha_math + 180
  theta_math <- alpha_math + 90
  theta_math
  theta_math_arc=theta_math/omega
  x <- x11 
  y <- y11
  ro_math <- x*cos(theta_math_arc) + y*sin(theta_math_arc)
  ro_math
  cat("ro_math= ",ro_math,"\n")
  ro_img <- (ro_math) 
  ro_img_r <- round(ro_img)
  
  #change to img-system
  theta_img <- 360 - theta_math
  cat("theta_img= ", theta_img, "\n")
  
  
  if (theta_img > 180) {
    theta_img <- theta_img - 180
  }
  
  if (theta_img < 0) {
    theta_img <- theta_img + 180
  }
  
  theta_img
  
  theta_img_r5 <- round_to_5(theta_img) #call of function
  idx <- which(B4$theta_angle == theta_img_r5 & B4$ro_pixel %in% (ro_img_r-ro_rg2):(ro_img_r+ro_rg2))
  
  if (length(idx) == 0) {
    idx <- NA_integer_   # force NA if no match
  }
  print(idx)
  i <- idx
  cat("i= ",i,"\n")
  lnr_nonortho <- i
  cat("lnr_nonortho= ",lnr_nonortho,"\n")
  lnr_nonortho 
  return(lnr_nonortho)
  
} #end function lnr_man

#calculation of vertex label
n_B4 <- length(B4$lnr)
vec4 <- 1 : n_B4
n_dig_coord4 <- length(dig_coord4$x)

k=1 #

while (k <= (n_dig_coord4-1)) {
  
  x11 <- dig_coord4$x[k]
  y11 <- dig_coord4$y[k]
  x12 <- dig_coord4$x[k+1]
  y12 <- dig_coord4$y[k+1]

  ##calculation of vertex_number (k)
  cat("k= ",k,"\n")
  lnr_nonortho <- lnr_man() #call of function 
  cat("lnr_nonortho= ",lnr_nonortho,"\n")
  lnr_det7[k] <- lnr_nonortho[1] #change
  lnr_nonortho <- 0
  k = k + 1
  
} #end of loop k

#end of calculation of vertex-labels
lnr_det7
length(lnr_det7)
lnr_det77 <- lnr_det7
lnr_det77

#storage of all vertex-labels
setwd(home_dir)
f6 <- "./results/ISPRS4_DLR10/man/b26_vertex_numbers77.txt"
write.table(lnr_det7,f6)

## calculation of vertices labels with 'ro_img <- (-ro_math)'
lnr_det7 <- rep(0, (n_nonortholines2-1))
n_B4 <- length(B4$lnr)
vec4 <- 1 : n_B4

#write digitized points/vertices to file
setwd(home_dir)
f6 <- "./results/ISPRS4_DLR10/man/b26_intsec_linepair_vertex_coord4.txt"
write.table(dig_coord2,f6)
#
dig_coord4 <- read.table(f6)
colnames(dig_coord4) <- c("line_nrs", "vertex_nr", "x","y")
head(dig_coord4)
n_dig_coord <- length(dig_coord4$vertex_nr)
n_nonortholines2 <- n_dig_coord + 1
dig_coord4[(n_nonortholines2),] <- dig_coord4[1,] #add first point to the list at the end
dig_coord4
#functions

round_to_5 <- function(x) {
  x_r5 <- 5 * sign(x) * floor(abs(x)/5 + 0.5)
  return(x_r5)
} #end function round_to_5

lnr_man <- function() { 
  
  cat("x11= ",x11,"\n")
  cat("y11= ",y11,"\n")
  cat("x12= ",x12,"\n")
  cat("y12= ",y12,"\n")
  alpha_meas <- atan2((y12 - y11),(x12 - x11)) * omega 
  cat("alpha_meas= ", alpha_meas,"\n")
  alpha_math <- alpha_meas #required range: -90 ... +85 degrees?
  alpha_math <- alpha_math + 180
  theta_math <- alpha_math + 90
  theta_math
  
  theta_math_arc=theta_math/omega
  x <- x11 
  y <- y11
  ro_math <- x*cos(theta_math_arc) + y*sin(theta_math_arc)
  ro_math
  cat("ro_math= ",ro_math,"\n")
  ro_img <- (-ro_math) ##sign may be wrong
  ro_img_r <- round(ro_img)
  
  #change to img-system
  theta_img <- 360 - theta_math
  cat("theta_img= ", theta_img, "\n")
  
  
  if (theta_img > 180) {
    theta_img <- theta_img - 180
  }
  
  if (theta_img < 0) {
    theta_img <- theta_img + 180
  }
  
  theta_img
  theta_img_r5 <- round_to_5(theta_img) #function call
  idx <- which(B4$theta_angle == theta_img_r5 & B4$ro_pixel %in% (ro_img_r-ro_rg2):(ro_img_r+ro_rg2))
  if (length(idx) == 0) {
    idx <- NA_integer_   # force NA if no match
  }
  print(idx)
  i <- idx
  cat("i= ",i,"\n")
  lnr_nonortho <- i
  cat("lnr_nonortho= ",lnr_nonortho,"\n")
  lnr_nonortho 
  return(lnr_nonortho)
  
} #end function lnr_man

#calculation of vertex number
n_B4 <- length(B4$lnr)
vec4 <- 1 : n_B4
n_dig_coord4 <- length(dig_coord4$x)
k=1 

while (k <= (n_dig_coord4-1)) {
  
  x11 <- dig_coord4$x[k]
  y11 <- dig_coord4$y[k]
  x12 <- dig_coord4$x[k+1]
  y12 <- dig_coord4$y[k+1]
  
  ##calculation of vertex_number (k)
  cat("k= ",k,"\n")
  lnr_nonortho <- lnr_man() #call of function 
  cat("lnr_nonortho= ",lnr_nonortho,"\n")
  lnr_det7[k] <- lnr_nonortho[1] #change
  lnr_nonortho <- 0
  k = k + 1
  
} #end of loop k

lnr_det7
length(lnr_det7)
lnr_det78 <- lnr_det7
lnr_det78
#storage of all vertex-labels
setwd(home_dir)
f6 <- "./results/ISPRS4_DLR10/man/b26_vertex_numbers78.txt"
write.table(lnr_det78,f6)

#corrections (manually determined)  
lnr_det77
lnr_det77[10] <- 6 #
lnr_det77[16] <- 365
lnr_det77[20] <- 8
lnr_det77[6] <- 33
lnr_det77[14] <- 52
lnr_det77[24] <- 195
lnr_det78[4] <- 104  
lnr_det78[7] <- 5
lnr_det78[12] <- 4 
lnr_det78[15] <- 834
lnr_det78[19] <- 17 
lnr_det78[22] <- 465

#combination of both vectors
lnr_det7_combined <- rowSums(cbind(lnr_det77, lnr_det78), na.rm = TRUE)
lnr_det7_combined[is.na(lnr_det77) & is.na(lnr_det78)] <- NA
which(is.na(lnr_det7_combined))
lnr_det7_combined

#storage of all vertex-labels
setwd(home_dir)
f6 <- "./results/ISPRS4_DLR10/man/b26_vertex_labels_all.txt"
write.table(lnr_det7_combined,f6)


## plot of lines with known vertex-label
img_uds <- img_ref[orig_x : wind_x, abs(orig_y) : wind_y,1:3]
display(img_uds, method = "raster")
#display(img_uds,method = "browser") #display enables zooming
points(xc-orig_x,yc-orig_y,pch=3, asp=1, cex=1.3, col="yellow")
points(as.integer(pc3$col-orig_x), as.integer(pc3$row-orig_y), 
       pch=20, asp=1, cex=0.3, col="green")
lnr_det77
lnr_det78
lnr_det7_combined #found by ro_rg2=5

for (i in vec3) {
  #i=22
  browser()
  display(img_uds, method = "raster")
  #display(img_uds,method = "browser") #display enables zooming
  points(xc-orig_x,yc-orig_y,pch=3, asp=1, cex=1.3, col="yellow")
  points(as.integer(pc3$col-orig_x), as.integer(pc3$row-orig_y), 
         pch=20, asp=1, cex=0.3, col="green")
  lnr <-lnr_det7_combined[i]
  cat("lnr= ",lnr,"\n")
  B4[lnr,]
  theta_angle <- B4[lnr,5] #input of line-label
  theta_angle 
  theta_math <- (-theta_angle)
  theta_math_arc <- theta_math/omega
  ro_pixel <- B4[lnr,6]
  ro_math <- (ro_pixel) 
  
  b <- ro_math/sin(theta_math_arc) #watch sign
  
  #plot in small scale
  b_img <- (-b) #change to img_system
  a = (-1/tan(theta_math_arc))
  cat("a= ",a,"\n")
  a_img <- (-a) #change to img_system
  coef <- c(b_img,a_img)
  
  if (is.finite(a_img)) {
    abline(coef, col="red", lty=1, lwd=2, asp=1)
  }  else {
    ro_l1 <- B4$ro_pixel[lnr]
    ro_l2 <- ro_l1 + ro_1
    ro_l3 <- round(ro_l2 - orig_x)
    lines(c(ro_l3,ro_l3),c(0,(wind_y - orig_y)),col="red")
  } #end if-else
  
  #calculation by intercept for image extract (math_system)
  orig_y_math <- -orig_y
  b2 <- a * orig_x + b - orig_y_math 
  
  #change of parameters to image_system
  b2_img <- (-b2)
  a_img <- (-a)
  coef2 <- c(b2_img,a_img)
  
  # plot in large scale
  
  if (is.finite(a_img)) {
    abline(coef2, col="red", lty=1, lwd=2, asp=1)
  }  else {
    ro_l1 <- B4$ro_pixel[lnr]
    ro_l2 <- ro_l1 + ro_1
    ro_l3 <- round(ro_l2 - orig_x)
    lines(c(ro_l3,ro_l3),c(0,(wind_y - orig_y)),col="green")
  } #end if-else

} #end of loop i

# end of plot line using label
# end of script ## 16.calculation of vertex labels
####################################################################

## 17. automated generation of line numbers (lnr)

#first part
#determination of line-orientation 
#in orthoimage (large scale) 
#determination of theta_ind, ro_ind, lnr
#stop("manual operation")
#display of orthoimage (large scale)
#display enlarged ortho_image and PC of building outline

if (orig_x < 0) { #solves problems at edges of orthoimage
  orig_x = 0
}

if (orig_y < 0) {
  orig_y = 0
}

dev.set(2)
img_uds <- img_ref[orig_x : wind_x, abs(orig_y) : wind_y,1:3]
display(img_uds, method = "raster")
points(xc-orig_x,yc-orig_y,pch=3, asp=1, cex=1.3, col="yellow")
points(as.integer(pc3$col-orig_x), as.integer(pc3$row-orig_y), 
       pch=20, asp=1, cex=0.3, col="green")
#generate file for center points
n_nonortholines_max=30
center_pts <- matrix(ncol=3, nrow=n_nonortholines_max) #for first line only
center_pts <- data.frame(center_pts)
colnames(center_pts) <- c("lnr","x","y")

#measurements
dir_meas <- locator(2, type="p", pch=3) #measure 2 points on line
dir_meas
x_ang <- (dir_meas$y[1] - dir_meas$y[2]) / (dir_meas$x[1] - dir_meas$x[2])
alpha_meas <- atan(x_ang) * omega
alpha_math <- (-alpha_meas) #change to math-system
theta_math <- alpha_math + 90
theta_img <- (-theta_math) #change to img-system

if(theta_img < 0) {
  theta_img <- theta_img + 180
}

theta_ind <- round(theta_img/theta_step) + 1
theta_ind # theta_index

cat("theta_ind=", theta_ind, "\n")

## calculation of ro_ind using theta_index and one measured point
theta_ind
x=round(((dir_meas$x[1]+dir_meas$x[2])/2)+orig_x) #point (mean, img_system, small)
cat("x= ",x,"\n")
y=round(((dir_meas$y[1]+dir_meas$y[2])/2)+orig_y) #point (mean, img_system, small) check!
cat("y= ",y,"\n")

#plot in image (large scale)
points(x-orig_x,y-orig_y,pch=16, asp =1, cex=1,asp=1, col="green") #large scale

#plot in image (small scale)
#points(x,y,pch=16, asp =1, cex=1,asp=1, col="red") #small scale

#store center of line in file
n_nonortholines_max=30
center_pts <- matrix(ncol=3, nrow=n_nonortholines_max) #for first line only
center_pts <- data.frame(center_pts)
colnames(center_pts) <- c("lnr","x","y")
center_pts
ind <- readline("type index: ") #input of index for matrix 'center_pts'
ind <- as.integer(ind)
#center_pts[ind,2] <- 2913
#center_pts[ind,3] <- 3763
center_pts
theta_img = (theta_ind - 1) * theta_step 
theta_math = 180 - theta_img
theta_math_arc=theta_math/omega
y <- -y #change to math_system
y
ro_math <- round(x*cos(theta_math_arc) + y*sin(theta_math_arc))
ro_math 
ro_ind <- round((-ro_math - ro_1)/ro_step + 1) #test
#ro_ind <- round((ro_math - ro_1)/ro_step + 1)
cat("ro_index= ", ro_ind, "\n")

## search of lines (lnr) with theta_index and plot of line

##search with theta_ind and ro_ind in B4
#automated solution
ro_rg2=3 #range of search
theta_img_r5 <- (theta_ind - 1)*theta_step
ro_img_r <- (ro_ind - 1)*ro_step + ro_1
idx <- which(B4$theta_angle == theta_img_r5 & B4$ro_pixel %in% (ro_img_r-ro_rg2):(ro_img_r+ro_rg2))
if (length(idx) == 0) {
  idx <- NA_integer_   # force NA if no match
}
print(idx)
i <- idx
cat("i= ",i,"\n")
lnr_nonortho <- i
cat("lnr_nonortho= ",lnr_nonortho,"\n")
lnr_nonortho
ind
center_pts[ind,1] <- lnr_nonortho
center_pts #coninue with measurements (line #1464)
#store
setwd(home_dir3)
f6=paste("./",Img_name,"/center_pts.txt",sep="")
f6
#write.table(center_pts,f6)
center_pts <- readline(f6)
center_pts
#continue with 'line_detection.R'
##########################################################################

#second part 
#manual solution (if lnr has not been found using first part of script ## 17.)

theta_ind
thr_line_seg = n_pix/3 #threshold for length of line-segment [pixel]
ct=0
vec <- 1 : length(B2[,1])
#k=1.64 #k=approximate scale factor (ISPRS1,ISPRS7)
k=kf #kf=2.43 (ISPRS4)
for (i in vec) {
  
  if (B2[i,1] == theta_ind && B2[i,3]/k >= thr_line_seg) { 
    cat("i= ", i,"\n")
    print(B2[i, ])
    ct <- ct + 1
  }
  
} #end search of lines with theta_index

cat("counts= ",ct,"\n")  

##search of lines (lnr) with alph_index
theta_ind
ortho_ind <- as.integer(90/theta_step)

if (theta_ind < ortho_ind) {
  alph_ind <- theta_ind + ortho_ind
} else {
  alph_ind <- theta_ind - ortho_ind
}

cat("alph_ind=", alph_ind, "\n")
vec <- 1 : length(B2[,1])
ct=0
k

for (i in vec) {
  
  if (B2[i,1] == alph_ind && (B2[i,3]/k) >= thr_line_seg) { # k=approximate scale factor
    cat("i= ", i,"\n")
    print(B2[i,])
    ct <- ct + 1
  }
  
} #end search of lines with alph_index

cat("counts= ",ct,"\n")
#end search of lines with alph_index



##plot of selected line
lnr <- readline("type line number: ") 
lnr <- as.integer(lnr)

#loop
L_new  <- PC_segment_4(lnr)  
P <- L_new[[1]]
n_P <- L_new[[2]]
P <- P[1:n_P,]
P <- as.data.frame(P)
names(P) <- c("idx","x","y")
P_red <- reduce_pointset(P) 
head(P_red)
x_m <- mean(P_red[,2])
y_m <- mean(P_red[,3]) 
points(P[,2]-orig_x,(P[,3]-orig_y), pch=".", asp=1, cex=2.0, col="yellow") #see 'Plots' (plot))
points(P_red[,2]-orig_x,(P_red[,3]-orig_y), pch=".", asp=1, cex=2.0, col="black") #see 'Plots' (plot)
points(x_m-orig_x, y_m-orig_y, pch=16, asp=1, cex=1.0, col="white")

#plot of selected line onto image extract 
theta_math <- 180 - B4$theta_angle[lnr]

if (theta_math >= 180) {
  theta_math <- theta_math - 180  
}

cat("theta_math= ", theta_math,"\n")
a <- -1/tan(theta_math/omega)
cat("a=",a,"\n")
x <- x_m
y <- y_m 
y_math <- (-y_m) #change to math_system
p2 <- round(x*cos(theta_math/omega) + y_math*sin(theta_math/omega))
b <- round(p2/sin(theta_math/omega))
cat("b= ", b, "\n")
coef = c(b,a)

#calculation of intercept (b2) for image-extract
orig_y_math <- (-orig_y) #change to math-system
b_math <- b
y1 <- a * orig_x + b_math
b2_math <- y1 - orig_y_math
cat("b2_math=", b2_math, "\n")

#change to image-system
b2_img <- round(-b2_math)
a_img <- (-a)
coef2 <- c(b2_img,a_img)

if (is.finite(a_img) && is.finite(b2_img)) {
  abline(coef2, col="blue", lty=1, lwd=2, asp=1)
} else {
  ro_l1 <- B4$ro_pixel[lnr]
  ro_l3 <- round(ro_l1 - orig_x)
  lines(c(ro_l3,ro_l3),c(0,wind_y-orig_y),col="red",lty=1,lwd=1.5,asp=1)
} #end if-else
#

theta_ind
ro_ind

ct=0
vec <- 1 : length(B0[,1])

for (i in vec) {
  
  if (B0[i,2] == theta_ind && B0[i,3] == ro_ind) { #B0[i,3] = ro_ind (must eventually be adapted)
    cat("i= ", i,"\n")
    print(B0[i, ])
    ct <- ct + 1
  }
  
} #end search of lines with theta_index

cat("counts= ",ct,"\n")
#

## calculation of alph_ind
if (theta_ind < 90/theta_step) {
  alph_ind <- theta_ind + as.integer(90/theta_step)
} else {
  alph_ind <- theta_ind - as.integer(90/theta_step)
}

cat("alph_ind=", alph_ind, "\n")
# end of script ## 17.
################################################################################

## 18. digitizing of lines in enlarged orthoimage (center digitized on LCM)
#example project title: Lundby_Bakker, Img_name: 2025_1km_6316_560
#center of object by derived automatically from PC by sap2
cas="nonortho_only"
# theta_step <- 5 #step at angle [degrees]
# cat("step at angle (theta)=",theta_step,"degrees","\n")
# ro_step <- 5 #step in distance [pixel]
# cat("step at distance (ro)= ",ro_step,"pixel","\n")
# ro_rg = 3
#extreme coordinates
# (X_min=min(pc2$col))
# (Y_min=min(pc2$row))
# (X_max=max(pc2$col))
# (Y_max=max(pc2$row))
# 
# ##range of ro (Dis_min, Dis_max)
# Dis_min <- sqrt(X_min^2+Y_min^2)
# Dis_min <- as.integer(Dis_min)
# Dis_max <- sqrt(X_max^2+Y_max^2)
# Dis_max <- as.integer(Dis_max)

# bnr2=200 #building without PC
# xc=2256
# yc=3744
# dx=dy=289
# orig_x <- xc - dx
# orig_y <- yc- dy
# wind_x <- xc + dx
# wind_y <- yc + dy
#display enlarged ortho_image and plot of PC of building outline
# img_uds <- img_ref[orig_x:wind_x,orig_y:wind_y,1:3]
# display(img_uds, method = "raster")
#points(xc_img-orig_x_img,yc_img-orig_y_img,pch=3, asp=1, cex=1.3, col="green")
#points(xc_LCM-orig_x_img+orig_x_LCM,yc_LCM+orig_y_LCM-orig_y_img,pch=3, asp=1, 
#       cex=1.3, col="red")
# #generate file for center points
n_nonortholines_max=12
center_pts <- matrix(ncol=3, nrow=n_nonortholines_max) #for first line only
center_pts <- data.frame(center_pts)
colnames(center_pts) <- c("lnr","x","y")
center_pts

# #generate file for line parameters (theta_math, ro_math)
#n_nonortholines_max=12
B40 <- matrix(ncol=3, nrow=n_nonortholines_max)
B40 <- data.frame(B40)
colnames(B40) <- c("lnr","theta_angle","ro_pixel")
B40
#display of original classification 
#setwd("C:/Users/Joachim/R_programs/topomap/topomap_v1.4.3/data")
#writeImage(img2_rot,"LCM_b3_nn.jpeg", quality=95)
#img2_rot <- readImage("LCM_b2.jpeg")
#img2_rot <- readImage("LCM_b3_nn.jpeg") #result of classification (extract)
#display(img2_rot,"raster")
# mask <- img2_rot
# print(mask)
# colorMode(mask)=Grayscale
# storage.mode(mask)="integer"
# mask[mask != 1] <- NA
# display(mask,"raster")
# print(mask)
# mask_302 <- mask[orig_x_img:wind_x_img, orig_y_img:wind_y_img]
# #
#library("terra")
# setwd(paste(home_dir3,"/",Img_name,"/images",sep=""))
# img_extr<- rast("img_extr.jpg") #extr (RGB-image)
# img_extr
# # crs(img_extr)
# ext(img_extr)
# # res(img_extr)
# plot(img_extr) #flipped around x-axis
# 
# display(img_extr2,"raster")
# img_extr2_uds_302 <- img_extr2[xc_LCM-dx:xc_LCM+dx,yc_LCM-dy:yc_LCM+dy]

##use of img_extr.tif
# setwd("C:/Users/Joachim/R_programs/tests/Lundby_Bakker/data/orthofoto/udpakket_GEODKO")
# img_extr2<- rast("img_extr.tif") #extr (RGBNIR-image)
# img_extr2
# crs(img_extr)
#ext(img_extr2)
# res(img_extr)
#plotRGB(img_extr2) 
# e_302 <- ext(orig_EN[1,1],wind_EN[1,1],wind_EN[2,1],orig_EN[2,1]) #input UTM-coordinater
# e_302
# img_uds_302_terra <- crop(img_extr2,e_302)
# plotRGB(img_uds_302_terra)
# mask <- img_uds_302_terra[[4]]
# mask[mask != 1] <- NA
# plot(mask, col = "red")
#plot(mask, col = adjustcolor("red", alpha.f = 0.75), add = TRUE)
# class(img_uds_302_terra)
# class(mask)
# compareGeom(mask, img_uds_302_terra)
# img_uds_302_terra_rgb<- c(img_uds_302_terra[[1]],img_uds_302_terra[[2]],img_uds_302_terra[[3]])
# plotRGB(img_uds_302_terra_rgb)
# img_uds_302_terra_rgb
##store
#setwd(home_dir4)
#f1="img_rgb_302.tif"
#f2="mask_302.tif"
#writeRaster(img_uds_302_terra_rgb,f1,overwrite = TRUE)
#writeRaster(mask,f2, overwrite=TRUE)
#img_uds_302 <- rast(f1)
# mask_302_EBI <- readImage(f2)
# mask_302_EBI
#f1="img_rgb_302.tif"
#img_rgb_302 <- readImage(f1)
#imageData(img_302_cover)[,,1]
#imageData(img_302_cover)[,,1] < round(imageData(img_302_cover)[,,1]/256)
## Normalize to 0–1
# m1 <- imageData(mask_302_EBI)
# m1 <- (m1 - min(m1, na.rm=TRUE)) / (max(m1, na.rm=TRUE) - min(m1, na.rm=TRUE))
# m2 <- imageData(img_rgb_302)[,,2]
# m2 <- (m2 - min(m2, na.rm=TRUE)) / (max(m2, na.rm=TRUE) - min(m2, na.rm=TRUE))
# m3 <- imageData(img_rgb_302)[,,3]
# m3 <- (m3 - min(m3, na.rm=TRUE)) / (max(m3, na.rm=TRUE) - min(m3, na.rm=TRUE))
# imageData(mask_302_EBI) <- m1
# imageData(img_rgb_302)[,,2] <- m2
# imageData(img_rgb_302)[,,3] <- m3
#img_rgb_302
#display(img_rgb_302,"raster")
#display(img_rgb_302)
# mask_302_EBI
# display(mask_302_EBI,"raster")
#plotRGB(img_uds_302_terra_rgb2)
#
# terra_to_EBImage <- function(r) {
#   vals <- values(r)
#   img <- array(vals, dim = c(nrow(r), ncol(r), nlyr(r)))
#   img <- img[nrow(r):1, , ]  # flip
#   img <- img / max(img, na.rm = TRUE)
#   Image(img, colormode = "Color")
# }
# 
# b302_EBImage <- terra_to_EBImage(img_uds_302_terra_rgb2)
# print(b302_EBImage)
# display(b302_EBImage,"raster")
#
# setwd(home_dir4)
# f1="img_rgb_302.tif"
# img_rgb_302 <- readImage(f1)
#imageData(img_302_cover)[,,1]
#imageData(img_302_cover)[,,1] < round(imageData(img_302_cover)[,,1]/256)
## Normalize to 0–1
# m1 <- imageData(img_rgb_302)[,,1]
# m1 <- (m1 - min(m1, na.rm=TRUE)) / (max(m1, na.rm=TRUE) - min(m1, na.rm=TRUE))
# m2 <- imageData(img_rgb_302)[,,2]
# m2 <- (m2 - min(m2, na.rm=TRUE)) / (max(m2, na.rm=TRUE) - min(m2, na.rm=TRUE))
# m3 <- imageData(img_rgb_302)[,,3]
# m3 <- (m3 - min(m3, na.rm=TRUE)) / (max(m3, na.rm=TRUE) - min(m3, na.rm=TRUE))
# imageData(img_rgb_302)[,,1] <- m1
# imageData(img_rgb_302)[,,2] <- m2
# imageData(img_rgb_302)[,,3] <- m3
# img_rgb_302_EBI <- img_rgb_302
# display(img_rgb_302_EBI,"raster")
#display(img_rgb_302)
#combination mask/classification for b302
#display(mask,"raster")
# result <- ifel(mask>0, mask,img_uds_302_terra_rgb)
# result
# plotRGB(result)
#
# result2 <- cover(mask,img_uds_302_terra)
# plotRGB(result2)
# setwd(home_dir4)
# #writeRaster(result2,"b302_result_cover.tif",overwrite = TRUE)
# result_b302 <- rast("b302_result_cover.tif")
# plotRGB(result_b302)
#result_b302
#conversion to EBImage -format
#result_mat <- as.matrix(result_b302, wide = TRUE)
## Normalize to 0–1
#m1 <- (m1 - min(m1, na.rm=TRUE)) / (max(m1, na.rm=TRUE) - min(m1, na.rm=TRUE))
# result_mat <- (result_mat - min(result_mat, na.rm=TRUE)) / (max(result_mat, na.rm=TRUE) - min(result_mat, na.rm=TRUE))

# EBImg_b302 <- Image(result_mat)
# print(EBImg_b302)
# display(EBImg_b302)
# display(EBImg_b302,"raster")
#########################################
# terra_to_EBImage <- function(r) {
#   vals <- values(r)
#   img <- array(vals, dim = c(nrow(r), ncol(r), nlyr(r)))
#   img <- img[nrow(r):1, , ]  # flip
#   img <- img / max(img, na.rm = TRUE)
#   Image(img, colormode = "Color")
# }

# b302_EBImage <- terra_to_EBImage(result_b302)
# print(b302_EBImage)
# display(b302_EBImage,"raster")
############################################
# library(terra)
# library(EBImage)
# setwd(home_dir4)
# r <- rast("b302_result_cover.tif")  # must have 3 layers (R, G, B)
# r<- img_uds_302_terra
# plotRGB(r)
# nlyr(r)  # should be 3
# # Extract values as matrix
# vals <- values(r)
# vals
# # Get dimensions
# nrow <- nrow(r)
# ncol <- ncol(r)
# 
# # Convert to array (rows, cols, channels)
# img_array <- array(vals, dim = c(nrow, ncol, 3))
# img_array <- img_array[nrow:1, , ]
# img_array <- img_array / max(img_array, na.rm = TRUE)
# img <- Image(img_array, colormode = "Color")
# display(img)
# 



#############################################
# LCM_b3_nn <- readImage("LCM_b3_nn.jpeg")
# LCM_b3_nn
# #LCM_b3_nn <- as.integer(LCM_b3_nn)
# #display(LCM_b3_nn,"raster", col=pal3)
# display(LCM_b3_nn,"raster")
# # library("terra")
# # LCM_b_terra <- rast("LCM_b3_nn.jpeg")
# # LCM_b_terra
# # mask <- LCM_b_terra
# # plot(mask, col = pal3)
# #mask <- LCM_30_attr_extr_b
# mask <- LCM_b3_nn
# mask[mask != 1] <- NA
# plotRGB(img_extr)
# plot(mask, col = adjustcolor("red", alpha.f = 0.75), add = TRUE)
# plot(mask)
# mask_object <- mask
# #uds <- img_ref[orig_x : wind_x,orig_y:wind_y,1:3]
# #display(img_uds, method = "raster")
# orig_E #560000; 
# orig_N #6316600
# wind_E #560500
# wind_N #6316200
# 
# e <- ext(orig_E,wind_E,wind_N,orig_N)
# e
# #img_extr <- crop(img,e)
# mask_object <- crop(mask,e)
# #
# setwd(paste(home_dir,"/data/",Img_name,"/images",sep=""))
# f5 <- "img_uds_302.tif"
# img_uds_class_302 <- rast(f5)
# plot(img_uds_class_302,col="red")
# 
# plot(img_uds_class_302, col = adjustcolor("red", alpha.f = 0.75), add = TRUE)
# #input colour image of test area(img_extr)
# img_extr <- rast("img_extr.jpg")
# str(img_extr)
# plotRGB(img_extr)
# 
# e_302 <- ext(orig_EN[1,1],wind_EN[1,1],wind_EN[2,1],orig_EN[2,1])
# e_302
# img_uds_302_terra <- crop(img_extr,e_302)
# plotRGB(img_uds_302_terra)
# plot(img_uds_class_302, col = adjustcolor("red", alpha.f = 0.75), add = TRUE)
# #
# #repeat { #stop by 'esc'
# plotRGB(img_uds_302_terra)
#   #Sys.sleep(0.5)
#   
#   #plotRGB(img_uds_302_terra)
# plot(img_uds_class_302, col = "red", add = TRUE)
# plot(img_uds_class_302, col = adjustcolor("red", alpha.f = 0.75), add = TRUE)
#   #Sys.sleep(0.3)
# #}
# 
# plotRGB(img_uds_302_terra)
# #options(digits=8)

##plot img_uds_object
#blinking mode
# repeat { #stop by 'esc'
#   plotRGB(img_uds_302)
#   Sys.sleep(0.6)
#   
#   plotRGB(img_uds_302)
#   plot(mask, col = "red", add = TRUE)
#   Sys.sleep(0.6)
# }
# #plotted mode
# plotRGB(img_uds_302)
# plot(mask, col = "red", add = TRUE)
##img_extr 
##use of img_extr.tif
# setwd(home_dir4)
#getwd()
# img_302_cover <- readImage("b302_result_cover.tif")
# img_302_cover_EBI <- img_302_cover[,,-4]
# img_302_cover_EBI
#
#blinking mode
# repeat { #stop by 'esc'
#   plotRGB(img_uds_302)
#   Sys.sleep(0.6)
#   
#   plotRGB(img_uds_302)
#   plot(mask, col = "red", add = TRUE)
#   Sys.sleep(0.6)
# }
#imageData(img_302_cover)[,,1]
#imageData(img_302_cover)[,,1] < round(imageData(img_302_cover)[,,1]/256)
## Normalize to 0–1
# m1 <- imageData(img_302_cover_EBI)[,,1]
# m1 <- (m1 - min(m1, na.rm=TRUE)) / (max(m1, na.rm=TRUE) - min(m1, na.rm=TRUE))
# m2 <- imageData(img_302_cover_EBI)[,,2]
# m2 <- (m2 - min(m2, na.rm=TRUE)) / (max(m2, na.rm=TRUE) - min(m2, na.rm=TRUE))
# m3 <- imageData(img_302_cover_EBI)[,,3]
# m3 <- (m3 - min(m3, na.rm=TRUE)) / (max(m3, na.rm=TRUE) - min(m3, na.rm=TRUE))
# imageData(img_302_cover_EBI)[,,1] <- m1
# imageData(img_302_cover_EBI)[,,2] <- m2
# imageData(img_302_cover_EBI)[,,3] <- m3
# img_302_cover_EBI
# display(img_302_cover_EBI,"raster")
#display(img_302_cover)
#
#setwd(home_dir4)
# img_302_class<- readImage("img_uds_302.tif") #b302_classification
# display(img_302_class,"raster")

##blinking mode with EBImage images
# repeat { #stop by 'esc'
#   display(img_rgb_302_EBI,"raster")
#   Sys.sleep(0.6)
#   
#   display(img_rgb_302_EBI,"raster")
#   display(mask_302_EBI,"raster")
#   Sys.sleep(0.6)
# }

# display(img_rgb_302_EBI,"raster")
# display(mask_302_EBI,"raster")
# display(img_302_cover_EBI,"raster")
##################################################

# repeat { #stop by 'esc'
#   plotRGB(img_uds_302)
#   Sys.sleep(0.6)
#   
#   plotRGB(img_uds_302)
#   plot(mask, col = "red", add = TRUE)
#   Sys.sleep(0.6)
# }
################################################################################
#setwd(home_dir4)
#f=paste(home_dir4,"/uds_b",bnr2,"_class_color.tif",sep="")
# display(uds_b6_combi_class_color,"raster")
# #store/read
# writeImage(uds_b6_combi_class_color,f)
#readImage(uds_b17_combi_class_color,f)
setwd(home_dir4)
f2 <- paste("uds_b",bnr2,"_combi_class_color.rds",sep = "") 
f2
#combi_data <- readRDS("uds_b16_combi_class_color.rds")
combi_data <- readRDS(f2)
combi_data
display(combi_data,"raster")
display(res_combi,"raster")
display(img_uds,method = "raster")
#uds_b13_combi_class_color <- readImage(f)
#display(uds_b13_combi_class_color,"raster")
#display(img_uds,method = "raster")
#display(combi_data,"raster")
#display(class_orig_b7_color3,"raster")

#blinking mode
# repeat { #stop by 'esc'
#   display(img_uds,method = "raster")
#   Sys.sleep(0.6)
# 
#   display(uds_b6_combi_class_color,"raster")
#   Sys.sleep(0.6)
# }

# Combine into a multi-frame image
#blink <- combine(img_uds, uds_b6_combi_class_color)
#display(blink, method = "browser", delay = 0.5)
# Combine frames
#blink <- combine(rgb, mask_red)

# Set delay (in seconds per frame)
# attr(blink, "delay") <- 0.5
# 
# # Display
# display(blink, method = "browser")
# display(blink, all = TRUE)
# for (i in 1:20) {
#   display(img_uds)
#   Sys.sleep(0.8)
#   
#   display( uds_b6_combi_class_color)
#   Sys.sleep(0.8)
# }
#dev.list()
#dev.new()
#dev.set(2)

for (i in 1:5) {
  display(img_uds, method = "raster")
  Sys.sleep(2.8)
  
  #display(uds_b13_combi_class_color, method = "raster")
  #display(combi_data,"raster")
  display(res_combi,"raster")
  Sys.sleep(2.8)
}

#display(uds_b12_combi_class_color,"raster")
display(res_combi,"raster")
display(img_uds,method = "raster")
options(digits=8)
n_lines <- readline("type number of lines: ")
n_lines <- as.integer(n_lines)
vec = 1 : n_lines
vec
##measurements
#function calc_param_coor
calc_param_coor <- function(i,B40,center_pts) { 
  #ind <- readline("type index: ") #input of index for matrix 'B40'
  cat("i= ", i,"\n")
  #browser()
  ind <- i
  lnr <- ind
  B40[ind,1] <- lnr
  cat("digitize two points per line","\n")
  dir_meas <- locator(2, type="p", pch=3,col="blue") #measure 2 points on line
  dir_meas
  x_ang <- (dir_meas$y[1] - dir_meas$y[2]) / (dir_meas$x[1] - dir_meas$x[2])
  alpha_meas <- atan(x_ang) * omega
  alpha_math <- (-alpha_meas) #change to math-system
  theta_math <- alpha_math + 90
  theta_img <- (-theta_math) #change to img-system
  
  if(theta_img < 0) {
    theta_img <- theta_img + 180
  }
  
  #lnr
  #B40[lnr,2] <- theta_img
  # theta_ind <- round(theta_img/theta_step) + 1
  # theta_ind # theta_index
  # cat("theta_ind=", theta_ind, "\n")
  
  ## calculation of ro_ind using theta_index and one measured point
  #theta_ind
  x=round(((dir_meas$x[1]+dir_meas$x[2])/2)+orig_x_img,digits=2) #point (mean, img_system, small)
  #cat("x= ",x,"\n")
  y=round(((dir_meas$y[1]+dir_meas$y[2])/2)+orig_y_img, digits=2) #point (mean, img_system, small) check!
  #cat("y= ",y,"\n")
  
  #plot in image (large scale)
  points(x-orig_x_img,y-orig_y_img,pch=16, asp =1, cex=1,asp=1, col="green") #large scale
  
  #plot in image (small scale)
  #points(x,y,pch=16, asp =1, cex=1,asp=1, col="red") #small scale
  
  #store center of line in file
  # n_nonortholines_max=30
  # center_pts <- matrix(ncol=3, nrow=n_nonortholines2) #for first line only
  # center_pts <- data.frame(center_pts)
  # colnames(center_pts) <- c("lnr","x","y")
  #center_pts
  # ind <- readline("type index: ") #input of index for matrix 'center_pts'
  # ind <- as.integer(ind)
  # lnr<-ind
  center_pts[ind,1] <- lnr
  #center_pts[ind,1] <- i
  center_pts[ind,2] <- x
  center_pts[ind,3] <- y
  center_pts #center_pts of lines
  # theta_img = (theta_ind - 1) * theta_step 
  theta_math = 180 - theta_img
  theta_math_arc=theta_math/omega
  y <- -y #change to math_system
  #y
  ro_math <- round(x*cos(theta_math_arc) + y*sin(theta_math_arc),digits=1)
  #ro_math 
  #ro_ind <- round((-ro_math - ro_1)/ro_step + 1) #test
  #ro_ind <- round((ro_math - ro_1)/ro_step + 1)
  #cat("ro_index= ", ro_ind, "\n")
  theta_img
  # B40[lnr,2] <- round(theta_img,digits=3)
  # B40[lnr,3] <- ro_math #sign can be different
  #B40[ind,2] <- round(theta_img,digits=3)
  B40[ind,2] <- round(theta_math,digits=3) #new
  B40[ind,3] <- ro_math #sign can be different
  B40
  #param_coo <- list(B40,center_pts)
  return(list(B40 = B40, center_pts = center_pts))
} #end function "calc_param_coor"


B40 
center_pts
vec

for (i in vec) {  
  #param_coo <- calc_param_coor(i)
  param_coo <- calc_param_coor(i, B40, center_pts)
  B40 <- param_coo$B40
  center_pts <- param_coo$center_pts
} #end loop i

#param_coo <- calc_param_coor()
#param_coo <- res
# B40 <- param_coo[[1]]
# B40
# center_pts <- param_coo[[2]]
# center_pts
## measure next line at #2091
################################################################################

##search with theta_ind and ro_ind in B4
#automated solution
# ro_rg2=3 #range of search
# theta_img_r5 <- (theta_ind - 1)*theta_step
# ro_img_r <- (ro_ind - 1)*ro_step + ro_1
# idx <- which(B4$theta_angle == theta_img_r5 & B4$ro_pixel %in% (ro_img_r-ro_rg2):(ro_img_r+ro_rg2))
# if (length(idx) == 0) {
#   idx <- NA_integer_   # force NA if no match
# }
# print(idx)
# i <- idx
# cat("i= ",i,"\n")
# lnr_nonortho <- i
# cat("lnr_nonortho= ",lnr_nonortho,"\n")
# lnr_nonortho
# ind
# center_pts[ind,1] <- lnr_nonortho
#test
center_pts2 <- center_pts
center_pts2_clean <- na.omit(center_pts2)
center_pts2_clean
n_nonortholines <- nrow(center_pts2_clean)
center_pts <- center_pts[1:n_nonortholines,]
center_pts
#center_pts <- center_pts[-5,]
#store
setwd(home_dir3)
f6=paste("./",Img_name,"/b",bnr2,"_center_pts.txt",sep="")
f6
write.table(center_pts,f6)

#read 
center_pts <- read.table(f6)
center_pts

#plot of measured lines onto image extract
B40 <- B40[1:n_nonortholines,]
B40
#names(B40) <- c("lnr","theta_math","ro_math")
#colnames(B40) <- c("lnr","theta_math","ro_math","theta_angle","ro_pixel")
#########################################
##plot of lines in uds
vec <- 1:n_nonortholines
for (i in vec) { 
  lnr=i #subject of change (manual operation)
  theta_math=B40[lnr,2]
  #theta_math=-B40[lnr,2] #preliminary changed, to be removed
  ro_math=B40[lnr,3]
  # B40[lnr,1] <- lnr
  # B40[lnr,2] <- theta_math 
  # B40[lnr,3] <- ro_math
  # if (theta_math >= 180) {
  #   theta_math <- theta_math - 180  
  # }
  # 
  # cat("theta_math= ", theta_math,"\n")
  a <- -1/tan(theta_math/omega)
  cat("a=",a,"\n")
  x_m <- center_pts[lnr,2]
  y_m <- center_pts[lnr,3]
  y_math <- (-y_m) #change to math_system
  p2 <- round(x_m*cos(theta_math/omega) + y_math*sin(theta_math/omega), digits=2)
  cat("p2= ", p2, "\n")
  b <- round(p2/sin(theta_math/omega),digits=2)
  cat("b= ", b, "\n")
  coef = c(b,a)
  
  #calculation of intercept (b2) for image-extract
  orig_y_math <- (-orig_y_img) #change to math-system
  b_math <- b
  y1 <- a * orig_x_img + b_math
  b2_math <- y1 - orig_y_math
  cat("b2_math=", b2_math, "\n")
  
  #change to image-system
  b2_img <- round(-b2_math, digits = 2)
  a_img <- (-a)
  coef2 <- c(b2_img,a_img)
  
  if (is.finite(a_img) && is.finite(b2_img)) {
    abline(coef2, col="red", lty=1, lwd=2, asp=1)
  } else {
    ro_l1 <- abs(B40$ro_pixel[lnr])
    #ro_l3 <- round(ro_l1 - orig_x, digits=1)
    ro_l3 <- round(ro_l1 - orig_x_img, digits=2)
    #lines(c(ro_l3,ro_l3),c(0,wind_y-orig_y),col="red",lty=1,lwd=1.5,asp=1)
    lines(c(ro_l3,ro_l3),c(0,wind_y_img-orig_y_img),col="red",lty=1,lwd=1.5,asp=1)
  } #end if-else
} #end for i-loop
#end plot of lines

##check with reference 'img_uds'
#plotRGB(img_uds_302)
#plot(mask, col = "red", add = TRUE)
#display(img_rgb_302_EBI,"raster")
# display(img_uds,"raster")
# vec <- 1:n_nonortholines
# for (j in vec) { 
#   lnr=j #subject of change (manual operation)
#   theta_math=(-B40[lnr,2])
#   ro_math=B40[lnr,3]
#   # B40[lnr,1] <- lnr
#   # B40[lnr,2] <- theta_math 
#   # B40[lnr,3] <- ro_math
#   # if (theta_math >= 180) {
#   #   theta_math <- theta_math - 180  
#   # }
#   # 
#   # cat("theta_math= ", theta_math,"\n")
#   a <- -1/tan(theta_math/omega)
#   cat("a=",a,"\n")
#   x_m <- center_pts[lnr,2] #coordinates in img_system
#   y_m <- center_pts[lnr,3] #coordinates in img_system
#   y_math <- (-y_m) #change to math_system
#   p2 <- round(x_m*cos(theta_math/omega) + y_math*sin(theta_math/omega), digits=2)
#   cat("p2= ", p2, "\n")
#   b <- round(p2/sin(theta_math/omega),digits=2)
#   cat("b= ", b, "\n")
#   coef = c(b,a)
  
##calculation of intercept (b2) for image-extract
#   setwd("C:/Users/Joachim/R_programs/topomap/topomap_v1.4.3/data/2025_1km_6316_560/images")
#   f1 <- "img_extr.jpg"
#   img_extr <- readImage(f1)
#   display(img_extr,method="raster")
#   orig_y_extr_math <- (-orig_y_extr) #change to math-system
#   b_math <- b
#   y1 <- a * orig_x_extr + b_math
#   b3_math <- y1 - orig_y_extr_math
#   cat("b3_math=", b3_math, "\n")
#   
#   #change to image-system
#   b3_img <- round(-b3_math, digits = 2)
#   a_img <- (-a)
#   coef3 <- c(b3_img,a_img)
#   
#   if (is.finite(a_img) && is.finite(b3_img)) {
#     abline(coef3, col="blue", lty=1, lwd=2, asp=1)
#   } else {
#     ro_l1 <- abs(B40$ro_pixel[lnr]) #change of sign 
#     ro_l3 <- round(ro_l1 - orig_x_img, digits=2)
#     lines(c(ro_l3,ro_l3),c(0,wind_y_img-orig_y_img),col="red",lty=1,lwd=1.5,asp=1)
#   } #end if-else
# } #end for j-loop
#end plot of lines
#################################################
#B4 <- B40
B4 <- matrix(nrow=n_nonortholines,ncol=7)
B4[,1:7] <- 0
#head(B4)
B4 <- data.frame(B4)
names(B4) <- c("lnr", "theta_index", "ro_index", "n", "theta_angle","ro_pixel","n_pixel")
#head(B4)
B4[1:n_nonortholines,1] <- B40[1:n_nonortholines,1]
B4[1:n_nonortholines,5:6] <- B40[1:n_nonortholines,2:3]
B4
#store
setwd(home_dir3)
f6=paste("./",Img_name,"/b",bnr2,"_line_param.txt",sep="")
write.table(B4,f6)
#read
B4 <- read.table(f6)
B4
#
#checking
n_nonortholines <- nrow(B4)
B40 <- matrix(ncol=3, nrow=n_nonortholines)
B40 <- data.frame(B40)
colnames(B40) <- c("lnr","theta_angle","ro_pixel")
B40
B40[1:n_nonortholines,1] <- B4[1:n_nonortholines,1]
B40[1:n_nonortholines,2:3] <- -B4[1:n_nonortholines,5:6] #changed to - due to convert to orthoimg-coordinate-system
B40
center_pts
cas="nonortho_only"
cat("continue with 'line_detection.R', line 1818","\n")

#end of script ## 18.
################################################################################

## 19. digitizing of lines in enlarged orthoimage (center digitized on orthoimage)
#example project title: Lundby_Bakker, Img_name: 2025_1km_6316_560
#center of object by manual digitizing
cas="nonortho_only"
# theta_step <- 5 #step at angle [degrees]
# cat("step at angle (theta)=",theta_step,"degrees","\n")
# ro_step <- 5 #step in distance [pixel]
# cat("step at distance (ro)= ",ro_step,"pixel","\n")
# ro_rg = 3
#extreme coordinates
# (X_min=min(pc2$col))
# (Y_min=min(pc2$row))
# (X_max=max(pc2$col))
# (Y_max=max(pc2$row))
# 
# ##range of ro (Dis_min, Dis_max)
# Dis_min <- sqrt(X_min^2+Y_min^2)
# Dis_min <- as.integer(Dis_min)
# Dis_max <- sqrt(X_max^2+Y_max^2)
# Dis_max <- as.integer(Dis_max)

# bnr2=200 #building without PC
# xc=2256
# yc=3744
# dx=dy=289
# orig_x <- xc - dx
# orig_y <- yc- dy
# wind_x <- xc + dx
# wind_y <- yc + dy
#display enlarged ortho_image and plot of PC of building outline
# img_uds <- img_ref[orig_x:wind_x,orig_y:wind_y,1:3]
display(img_uds, method = "raster")
#display(img_extr,method="raster")
points(xc_img-orig_x_img,yc_img-orig_y_img,pch=3, asp=1, cex=1.3, col="green")
#points(xc_img-orig_x_extr,yc_img-orig_y_extr,pch=3, asp=1, cex=1.3, col="green")
# #generate file for center points
n_nonortholines_max=30
center_pts <- matrix(ncol=3, nrow=n_nonortholines_max) #for first line only
center_pts <- data.frame(center_pts)
colnames(center_pts) <- c("lnr","x","y")
center_pts

# #generate file for line parameters (theta_math, ro_math)
n_nonortholines_max=30
B40 <- matrix(ncol=3, nrow=n_nonortholines_max)
B40 <- data.frame(B40)
colnames(B40) <- c("lnr","theta_angle","ro_pixel")
B40
################################################################################
#measurements
ind <- readline("type number of line: ") #input of lnr for matrix 'B40'
ind <- as.integer(ind)
lnr<-ind
B40[ind,1] <- lnr
dir_meas <- locator(2, type="p", pch=3) #measure 2 points on line
dir_meas
x_ang <- (dir_meas$y[1] - dir_meas$y[2]) / (dir_meas$x[1] - dir_meas$x[2])
alpha_meas <- atan(x_ang) * omega
alpha_math <- (-alpha_meas) #change to math-system
theta_math <- alpha_math + 90
theta_img <- (-theta_math) #change to img-system

if(theta_img < 0) {
  theta_img <- theta_img + 180
}

lnr
B40[lnr,2] <- theta_img
# theta_ind <- round(theta_img/theta_step) + 1
# theta_ind # theta_index
# cat("theta_ind=", theta_ind, "\n")

## calculation of ro_ind using theta_index and one measured point
#theta_ind
x=round(((dir_meas$x[1]+dir_meas$x[2])/2)+orig_x_img) #point (mean, img_system, small)
cat("x= ",x,"\n")
y=round(((dir_meas$y[1]+dir_meas$y[2])/2)+orig_y_img) #point (mean, img_system, small) check!
cat("y= ",y,"\n")

#plot in image (large scale)
points(x-orig_x_img, y-orig_y_img,pch=16, asp =1, cex=1,asp=1, col="green") #large scale

#plot in image (small scale)
#points(x,y,pch=16, asp =1, cex=1,asp=1, col="red") #small scale

#store center of line in file
# n_nonortholines_max=30
# center_pts <- matrix(ncol=3, nrow=n_nonortholines2) #for first line only
# center_pts <- data.frame(center_pts)
# colnames(center_pts) <- c("lnr","x","y")
center_pts
# ind <- readline("type index: ") #input of index for matrix 'center_pts'
# ind <- as.integer(ind)
# lnr<-ind
center_pts[ind,1] <- lnr
center_pts[ind,2] <- x
center_pts[ind,3] <- y
center_pts #center_pts of lines
# theta_img = (theta_ind - 1) * theta_step 
theta_math = 180 - theta_img
theta_math_arc=theta_math/omega
y <- -y #change to math_system
y
ro_math <- round(x*cos(theta_math_arc) + y*sin(theta_math_arc))
ro_math 
#ro_ind <- round((-ro_math - ro_1)/ro_step + 1) #test
#ro_ind <- round((ro_math - ro_1)/ro_step + 1)
#cat("ro_index= ", ro_ind, "\n")
theta_img
B40[lnr,2] <- round(theta_img,digits=2)
B40[lnr,3] <- ro_math #sign can be different
B40
# measure next line at #1965
################################################################################

##search with theta_ind and ro_ind in B4
#automated solution
# ro_rg2=3 #range of search
# theta_img_r5 <- (theta_ind - 1)*theta_step
# ro_img_r <- (ro_ind - 1)*ro_step + ro_1
# idx <- which(B4$theta_angle == theta_img_r5 & B4$ro_pixel %in% (ro_img_r-ro_rg2):(ro_img_r+ro_rg2))
# if (length(idx) == 0) {
#   idx <- NA_integer_   # force NA if no match
# }
# print(idx)
# i <- idx
# cat("i= ",i,"\n")
# lnr_nonortho <- i
# cat("lnr_nonortho= ",lnr_nonortho,"\n")
# lnr_nonortho
# ind
# center_pts[ind,1] <- lnr_nonortho
#test
center_pts2 <- center_pts
center_pts2_clean <- na.omit(center_pts2)
center_pts2_clean
n_nonortholines <- nrow(center_pts2_clean)
center_pts <- center_pts[1:n_nonortholines,]
center_pts
#store
setwd(home_dir3)
f6=paste("./",Img_name,"/b",bnr2,"_center_pts.txt",sep="")
f6
write.table(center_pts,f6)

#read 
center_pts <- read.table(f6)
center_pts

#plot of measured lines onto image extract
B40 <- B40[1:n_nonortholines,]
#names(B40) <- c("lnr","theta_math","ro_math")
#colnames(B40) <- c("lnr","theta_math","ro_math","theta_angle","ro_pixel")

lnr=4 #subject of change (manual operation)
theta_math=-B40[lnr,2]
ro_math=B40[lnr,3]
# B40[lnr,1] <- lnr
# B40[lnr,2] <- theta_math 
# B40[lnr,3] <- ro_math
# if (theta_math >= 180) {
#theta_math <- theta_math -180  
# }
# 
# cat("theta_math= ", theta_math,"\n")
a <- -1/tan(theta_math/omega)
cat("a=",a,"\n")
x_m <- center_pts[lnr,2]
y_m <- center_pts[lnr,3]
points(x_m, y_m,pch=16, asp =1, cex=1,asp=1, col="red")
y_math <- (-y_m) #change to math_system
p2 <- round(x_m*cos(theta_math/omega) + y_math*sin(theta_math/omega))
cat("p2= ", p2, "\n")
b <- round(p2/sin(theta_math/omega))
cat("b= ", b, "\n")
coef = c(b,a)
#abline(coef, col="green", lty=1, lwd=2, asp=1)

#calculation of intercept (b2) for image-extract
orig_y_img_math <- (-orig_y_img) #change to math-system
b_math <- b
y1 <- a * orig_x_img + b_math
b2_math <- y1 - orig_y_img_math
cat("b2_math=", b2_math, "\n")
#abline(coef2, col="blue", lty=1, lwd=2, asp=1)

#change to image-system
b2_img <- round(-b2_math)
a_img <- (-a)
coef2 <- c(b2_img,a_img)

if (is.finite(a_img) && is.finite(b2_img)) {
  abline(coef2, col="blue", lty=1, lwd=2, asp=1)
} else {
  ro_l1 <- -B4$ro_pixel[lnr]
  ro_l3 <- round(ro_l1 - orig_x_img)
  #lines(c(ro_l3,ro_l3),c(0,wind_y_img-orig_y_img),col="red",lty=1,lwd=1.5,asp=1)
  lines(c(ro_l3,ro_l3),c(0,wind_y_img-orig_y_img),col="red",lty=1,lwd=1.5,asp=1)
} #end if-else
#end plot of line
###############################################################################
#B4 <- B40
B4 <- matrix(nrow=n_nonortholines,ncol=7)
B4[,1:7] <- 0
head(B4)
B4 <- data.frame(B4)
names(B4) <- c("lnr", "theta_index", "ro_index", "n", "theta_angle","ro_pixel","n_pixel")
head(B4)
B4[1:n_nonortholines,1] <- B40[1:n_nonortholines,1]
B4[1:n_nonortholines,5:6] <- B40[1:n_nonortholines,2:3]
B4
#store
setwd(home_dir3)
f6=paste("./",Img_name,"/b",bnr2,"_line_param.txt",sep="")
write.table(B4,f6)
#read
B4 <- read.table(f6)
B4
#
#checking
n_nonortholines <- nrow(B4)
B40 <- matrix(ncol=3, nrow=n_nonortholines)
B40 <- data.frame(B40)
colnames(B40) <- c("lnr","theta_angle","ro_pixel")
B40
B40[1:n_nonortholines,1] <- B4[1:n_nonortholines,1]
B40[1:n_nonortholines,2:3] <- B4[1:n_nonortholines,5:6]
B40
center_pts
cas="nonortho_only"
cat("continue with 'line_detection.R', line #1818","\n")

#end of script ## 19.

##end of support_line_detection.R
################################################################################