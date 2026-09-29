##name of script: spObj_plot_results_on_references.R
##purpose: dealing with special objects in script 'plot_results_on_references.R' 
##instructions: 
#default values: 
##author: Joachim Höhle
##GNU General Public License (GPL)

cat(paste("name of script: spObj_plot_results_on_references_v",v_nr,".R",sep = ""),"\n")

if (Img_name == "2025_1km_6316_560") { 
  
  ##b18
  #cas='nonortho_only'
  
  if (bnr2 == 18 && cas == "nonortho_only") { 
    #corrections: b18
    intsec_linepair_vertex_coord2[1,2]=-264.7
    intsec_linepair_vertex_coord2[3,2]=-239.6
    intsec_linepair_vertex_coord2[5,2]=-342.8
    intsec_linepair_vertex_coord2[11,2]=-264.7
    intsec_linepair_vertex_coord2
    #
    ##update of b02
    b0_2
    b0_2$xy[1] <- intsec_linepair_vertex_coord2[1,2]
    b0_2$xy[2] <- intsec_linepair_vertex_coord2[1,3]
    b0_2$xy[3] <- intsec_linepair_vertex_coord2[2,2]
    b0_2$xy[4] <- intsec_linepair_vertex_coord2[2,3]
    b0_2$xy[5] <- intsec_linepair_vertex_coord2[3,2]
    b0_2$xy[6] <- intsec_linepair_vertex_coord2[3,3]
    b0_2$xy[7] <- intsec_linepair_vertex_coord2[4,2]
    b0_2$xy[8] <- intsec_linepair_vertex_coord2[4,3]
    b0_2$xy[9] <- intsec_linepair_vertex_coord2[5,2]
    b0_2$xy[10] <- intsec_linepair_vertex_coord2[5,3]
    b0_2$xy[11] <- intsec_linepair_vertex_coord2[6,2]
    b0_2$xy[12] <- intsec_linepair_vertex_coord2[6,3]
    b0_2$xy[13] <- intsec_linepair_vertex_coord2[7,2]
    b0_2$xy[14] <- intsec_linepair_vertex_coord2[7,3]
    b0_2$xy[15] <- intsec_linepair_vertex_coord2[8,2]
    b0_2$xy[16] <- intsec_linepair_vertex_coord2[8,3]
    b0_2$xy[17] <- intsec_linepair_vertex_coord2[9,2]
    b0_2$xy[18] <- intsec_linepair_vertex_coord2[9,3]
    b0_2$xy[19] <- intsec_linepair_vertex_coord2[10,2]
    b0_2$xy[20] <- intsec_linepair_vertex_coord2[10,3]
    b0_2
    #continue with 'plot_results_on_references', line 525 (##after correction of special object)
  } #end b18
  
  #b20
  #corrections: b20
  if (bnr2 == 20 && cas == "nonortho_only") { 
    #corrections: b20
    intsec_linepair_vertex_coord2
    intsec_linepair_vertex_coord2[1,2]=-886.7
    intsec_linepair_vertex_coord2[2,2]=-886.7
    intsec_linepair_vertex_coord2[3,2]=-790.4
    intsec_linepair_vertex_coord2[4,2]=-790.4
    intsec_linepair_vertex_coord2[5,2]=-886.7
    intsec_linepair_vertex_coord2 <- intsec_linepair_vertex_coord2[1:(n_nonortholines+1),]
    intsec_linepair_vertex_coord2
    
    
    b0_2
    b0_2$xy[1] <- intsec_linepair_vertex_coord2[1,2]
    b0_2$xy[2] <- intsec_linepair_vertex_coord2[1,3]
    b0_2$xy[3] <- intsec_linepair_vertex_coord2[2,2]
    b0_2$xy[4] <- intsec_linepair_vertex_coord2[2,3]
    b0_2$xy[5] <- intsec_linepair_vertex_coord2[3,2]
    b0_2$xy[6] <- intsec_linepair_vertex_coord2[3,3]
    b0_2$xy[7] <- intsec_linepair_vertex_coord2[4,2]
    b0_2$xy[8] <- intsec_linepair_vertex_coord2[4,3]
    b0_2
  } # end of correction b20
  
  #b21
  #corrections: b20
  if (bnr2 == 20 && cas == "nonortho_only") { 
    #corrections: b21
    #change 
    intsec_linepair_vertex_coord2
    # intsec_linepair_vertex_coord2[1,2]=-886.7
    # intsec_linepair_vertex_coord2[2,2]=-886.7
    # intsec_linepair_vertex_coord2[3,2]=-790.4
    # intsec_linepair_vertex_coord2[4,2]=-790.4
    # intsec_linepair_vertex_coord2[5,2]=-886.7
    intsec_linepair_vertex_coord2 <- intsec_linepair_vertex_coord2[1:(n_nonortholines+1),]
    intsec_linepair_vertex_coord2
    
    
    b0_2
    b0_2$xy[1] <- intsec_linepair_vertex_coord2[1,2]
    b0_2$xy[2] <- intsec_linepair_vertex_coord2[1,3]
    b0_2$xy[3] <- intsec_linepair_vertex_coord2[2,2]
    b0_2$xy[4] <- intsec_linepair_vertex_coord2[2,3]
    b0_2$xy[5] <- intsec_linepair_vertex_coord2[3,2]
    b0_2$xy[6] <- intsec_linepair_vertex_coord2[3,3]
    b0_2$xy[7] <- intsec_linepair_vertex_coord2[4,2]
    b0_2$xy[8] <- intsec_linepair_vertex_coord2[4,3]
    b0_2
  } # end of correction b21
  
} #end of orthoimage "2025_1km_6316_560"

##end of script 'spObj_plot_results_on_references.R'


