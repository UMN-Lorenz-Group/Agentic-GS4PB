##### SoygenGS App Functions
# renv::init()
# renv::use_python()


 # if(!require("dplyr", quietly = TRUE)){
    # install.packages("dplyr")
 # }
  # library(dplyr) 

 # if(!require("rrBLUP", quietly = TRUE)){
     # install.packages("rrBLUP")
 # }
  # library(rrBLUP)

# if(!require("vcfR", quietly = TRUE)){
    # install.packages("vcfR")
 # }
  # library(vcfR)

 
# if(!require("NAM", quietly = TRUE)){
     # install.packages("NAM")
 # }
  # library(NAM)

# if(!require("bWGR", quietly = TRUE)){
     # install.packages("bWGR")
 # }
 # library(bWGR)

 # if(!require("STPGA", quietly = TRUE)){
     # install.packages("STPGA")
 # }
  # library(STPGA)
# if(!require("BGLR", quietly = TRUE)){
     # install.packages("BGLR")
 # }
  # library(BGLR)

 
# if(!require("reshape2", quietly = TRUE)){
     # install.packages("reshape2")
 # }
  # library(reshape2)
  
 
 
# if(!require("gplots", quietly = TRUE)){
     # install.packages("gplots")
 # } 
  
  # library(gplots)

  
# #if (!require("BiocManager", quietly = TRUE))
 # # install.packages("BiocManager")
 # # BiocManager::install(version = "3.14")
 
 # # options(repos = BiocManager::repositories())
  # #suppressPackageStartupMessages(library(BiocManager))
   
 
  # options(rsconnect.http.trace = TRUE)
  
   # if(!require("devtools", quietly = TRUE)){
     # install.packages("devtools")
   # }
   # library(devtools)
   
   
   # if(!require("sommer", quietly = TRUE)){
     # library(devtools); install_github('covaruber/sommer')
   # }
   # suppressPackageStartupMessages(library(sommer))
   
   # if(!require("ggplot2", quietly = TRUE)){
     # install.packages("ggplot2")
   # }
   # library(ggplot2)
   
   
   # if(!require("reticulate", quietly = TRUE)){
     # install.packages("reticulate")
   # }
   # library(reticulate)

 
   
 # #   if(!require("rTASSEL", quietly = TRUE)){
# #	 devtools::install_bitbucket(
# #		repo = "bucklerlab/rTASSEL",
# #		host = "bitbucket.org",
# #		ref = "master",
# #		build_vignettes = FALSE,
# #		INSTALL_opts = "--no-multiarch"
# #	 ) 
# # } 
  
# #dyn.load('/usr/lib/jvm/java-17-openjdk-amd64/lib/server/libjvm.so')

 # if(!require("rJava", quietly = TRUE)){  
 
   # install.packages("rJava")
  # }


 # options(java.parameters = "-Xmx30g")


# if(file.exists("/usr/lib/jvm/java-17-openjdk-amd64/lib/server/libjvm.so")){
   
   # dyn.load('/usr/lib/jvm/java-17-openjdk-amd64/lib/server/libjvm.so')
# }




 # library(rJava)
# # if(!require("rTASSEL", quietly = TRUE)){
      # # devtools::install_bitbucket(
		# # repo = "bucklerlab/rTASSEL",
	 	# # ref = "master",
	 	# # build_vignettes = FALSE
      # # ) 
   # # } 
   
 # if(!require("rTASSEL", quietly = TRUE)){  
   # devtools::install_github("maize-genetics/rTASSEL")
  # }
 # library(rTASSEL)
   
  
# if(!require("qtl", quietly = TRUE)){
    # install.packages("qtl")
    
 # }
 # library(qtl)
 # if(!require("PopVar", quietly = TRUE)){
  # install.packages("PopVar")
  
 # }
 # library(PopVar)
 # if(!require("tibble", quietly = TRUE)){
  # install.packages("tibble")
  
 # }
  
 # library(tibble)
 
 # if(!require("EnvRtype", quietly = TRUE)){
  # devtools::install_github("allogamous/EnvRtype")
 # }
 # library(EnvRtype) 
 
# library(renv)
# # Automatically load all installed packages
# installed_packages <- renv::dependencies()$Package
# lapply(installed_packages, library, character.only = TRUE)
 
  
###########################################################################################  
  
VCFtoDF <- function(infile){
  
  vcf <- read.vcfR(infile, verbose = FALSE)
  gt <- extract.gt(vcf, element = "GT", as.numeric = F)
  fix_T <- as_tibble(getFIX(vcf))
  
  gt2 <- matrix(0, ncol = ncol(gt), nrow = nrow(gt))
  colnames(gt2) <- colnames(gt)
  
  gt2a <- apply(gt,2, function(x) gsub("1/1","BB",x))
  gt2b <- gsub("0[/|]0","AA",gt2a)
  gt2c <- gsub("[10][/|][10]","AB",gt2b)
  gt2d <- gsub("\\.[/|]\\.","NA",gt2c)
  
  # gt2[(gt == "1/1")|(gt == "1|1")] <- 'BB'
  # gt2[(gt == "0/0")|(gt == "0|0")] <- 'AA'
  # gt2[(gt == "0/1")|(gt == "1/0")|(gt == "0|1")|(gt == "1|0")] <- 'AB'
  # gt2[(gt == "\\./\\.")|(gt == "\\.|\\.")] <- NA
  
  gt2 <- as_tibble(gt2d) %>%
    mutate(SNPID = fix_T$ID)
  
  gt.simple <- fix_T %>% dplyr::select("ID", "CHROM", POS, REF, ALT) %>%
    dplyr::rename(SNPID=ID, Chrom=CHROM, Position=POS) %>%
    dplyr::left_join(gt2, by = 'SNPID')
  
  return(gt.simple)
}
 

VCFtoDF_V2<- function(infile){
  
 
  vcf <- read.vcfR(infile, verbose = FALSE)
  gt <- extract.gt(vcf, element = "GT", as.numeric = F,IDtoRowNames = FALSE)
  fix_T <- as_tibble(getFIX(vcf))
  
  gt2 <- matrix(0, ncol = ncol(gt), nrow = nrow(gt))
  colnames(gt2) <- colnames(gt)
  
  gt2a <- apply(gt,2, function(x) gsub("1/1","BB",x))
  gt2b <- gsub("0[/|]0","AA",gt2a)
  gt2c <- gsub("[10][/|][10]","AB",gt2b)
  gt2d <- gsub("\\.[/|]\\.","NA",gt2c)
  
  # gt2[(gt == "1/1")|(gt == "1|1")] <- 'BB'
  # gt2[(gt == "0/0")|(gt == "0|0")] <- 'AA'
  # gt2[(gt == "0/1")|(gt == "1/0")|(gt == "0|1")|(gt == "1|0")] <- 'AB'
  # gt2[(gt == "\\./\\.")|(gt == "\\.|\\.")] <- NA
  
  gt2 <- as_tibble(gt2d) %>% mutate(SNPID = fix_T$ID)
   
  gt.simple <- fix_T %>% dplyr::select("ID", "CHROM", POS, REF, ALT) %>%
    dplyr::rename(SNPID=ID, Chrom=CHROM, Position=POS) %>%
    dplyr::left_join(gt2, by = 'SNPID')
  
  return(gt.simple)
}

## 

VCFtoDF_NAM <- function(infile){
  
  vcf <- read.vcfR(infile, verbose = FALSE)
  gt <- extract.gt(vcf, element = "GT", as.numeric = F)
  fix_T <- as_tibble(getFIX(vcf))
  
  gt2 <- matrix(0, ncol = ncol(gt), nrow = nrow(gt))
  colnames(gt2) <- colnames(gt)
  
  
  gt2a <- apply(gt,2, function(x) gsub("1/1","BB",x))
  gt2b <- gsub("0[/|]0","AA",gt2a)
  gt2c <- gsub("[10][/|][10]","AB",gt2b)
  gt2d <- gsub("\\.[/|]\\.","NA",gt2c)
  
  
  
  
  gt2a <- apply(gt,2, function(x) gsub("1/1","BB",x))
  gt2b <- gsub("0[/|]0","AA",gt2a)
  gt2c <- gsub("[10][/|][10]","AB",gt2b)
  gt2d <- gsub("\\.[/|]\\.","NA",gt2c)
  
  # gt2[(gt == "1/1")|(gt == "1|1")] <- 'BB'
  # gt2[(gt == "0/0")|(gt == "0|0")] <- 'AA'
  # gt2[(gt == "0/1")|(gt == "1/0")|(gt == "0|1")|(gt == "1|0")] <- 'AB'
  # gt2[(gt == "\\./\\.")|(gt == "\\.|\\.")] <- NA
  
  gt2 <- as_tibble(gt2d) %>%
    mutate(SNPID = fix_T$ID)
  
  gt.simple <- fix_T %>% dplyr::select("ID", "CHROM", POS, REF, ALT) %>%
    dplyr::rename(SNPID=ID, Chrom=CHROM, Position=POS) %>%
    dplyr::left_join(gt2, by = 'SNPID')
  
  return(gt.simple)
}
 
####


######

getProcessedData_NUST_withFilters <- function(gt2d,NUST_BLUEs,NUST_Meta_Table){

	NAIndices <- apply(gt2d[,6:ncol(gt2d)],2,function(x) which(is.na(x)))
	b <- unlist(lapply(NAIndices,length))
	Non_ZeroIndices <- which(b!=0)
	markerID <- as.vector(unlist(gt2d[,1]))



	NUST_Genotypes_VCF_gt2d <- gt2d[,-c(1:5)]
	NUST_Genotypes_VCF <- NUST_Genotypes_VCF_gt2d[,-Non_ZeroIndices]
	NUST_Meta_Table_StrainID <- NUST_Meta_Table[,1]
	NUST_Genotypes_VCF_ID <- colnames(NUST_Genotypes_VCF)


### Remove special characters from strain ID in meta table and genotype table

	NUST_Meta_Table_StrainID_Mod <- gsub("-","",NUST_Meta_Table_StrainID) 
	NUST_Meta_Table_StrainID_Mod1 <- gsub("\\.","",NUST_Meta_Table_StrainID_Mod) 
	NUST_Meta_Table_StrainID_Mod2 <- gsub("\\(","",NUST_Meta_Table_StrainID_Mod1) 
	NUST_Meta_Table_StrainID_Mod3 <- gsub("\\)","",NUST_Meta_Table_StrainID_Mod2) 
	NUST_Meta_Table_StrainID_Mod4 <- gsub("\\_","",NUST_Meta_Table_StrainID_Mod3) 


	NUST_Genotypes_VCF_ID <- gsub("-","",NUST_Genotypes_VCF_ID) 
	NUST_Genotypes_VCF_ID1 <- gsub("\\.","",NUST_Genotypes_VCF_ID) 
	NUST_Genotypes_VCF_ID2 <- gsub("\\(","",NUST_Genotypes_VCF_ID1) 
	NUST_Genotypes_VCF_ID3 <- gsub("\\)","",NUST_Genotypes_VCF_ID2) 
	NUST_Genotypes_VCF_ID4 <- gsub("\\_","",NUST_Genotypes_VCF_ID3)

### Checks 1

	length(which(NUST_Meta_Table_StrainID_Mod4 %in%  NUST_Genotypes_VCF_ID4))
	length(NUST_Genotypes_VCF_ID4)
	length(unique(NUST_Meta_Table_StrainID_Mod4))
	length(unique(NUST_Genotypes_VCF_ID4))

### Remove duplicated IDs from NUST genotype table

	NUST_Meta_Table_Mod <- NUST_Meta_Table
	NUST_Meta_Table_Mod[,1] <- NUST_Meta_Table_StrainID_Mod4
	NUST_Genotypes_Table_Mod <- cbind(NUST_Genotypes_VCF_ID4,t(NUST_Genotypes_VCF)) 

	colnames(NUST_Genotypes_Table_Mod)[1] <- "Strain" 
	colnames(NUST_Meta_Table_Mod)[1] <- "Strain"

	NUST_Meta_Table_Mod2 <- NUST_Meta_Table_Mod[which(!duplicated(NUST_Meta_Table_StrainID_Mod4)),]

### Checks 2 (Equal length)

	length(NUST_Meta_Table_Mod2[,1]) 
	length(unique(NUST_Meta_Table_Mod2[,1]))

## NUST merged table comprising meta data and genotypes table  


	NUST_Merged_Table <- merge(NUST_Meta_Table_Mod2,NUST_Genotypes_Table_Mod,by="Strain")
	init <- ncol(NUST_Meta_Table_Mod2)+1
	final <- ncol(NUST_Merged_Table)
	colnames(NUST_Merged_Table)[init:final] <- markerID

	########## IDs that are persent in genotypes table and not in the merged table 
	diffIDs <- setdiff(NUST_Genotypes_Table_Mod[,1],NUST_Merged_Table[,1])
	diffIndices <- which(NUST_Genotypes_Table_Mod[,1] %in% diffIDs)

	### Numeric coded genotype table from merged data table 


	NUST_Genotypes_Table_Mod_Merged <- NUST_Merged_Table[,c(1,init:final)]
	NUST_Genotypes_Table_Mod_Num1 <- apply(NUST_Genotypes_Table_Mod_Merged[,-1],2,function(x) gsub("BB","-1",x)) 
	NUST_Genotypes_Table_Mod_Num2 <- apply(NUST_Genotypes_Table_Mod_Num1,2,function(x) gsub("AB","0",x)) 
	NUST_Genotypes_Table_Mod_Num3 <- apply(NUST_Genotypes_Table_Mod_Num2,2,function(x) gsub("AA","1",x)) 
	NUST_Genotypes_Table_Mod_Num <- apply(NUST_Genotypes_Table_Mod_Num3,2,function(x) as.numeric(x)+1)

	### Merged Numeric Table

	NUST_Genotypes_Table_Mod_Num_Comb <- cbind(NUST_Genotypes_Table_Mod_Merged[,1],NUST_Genotypes_Table_Mod_Num)
	colnames(NUST_Genotypes_Table_Mod_Num_Comb)[1] <- "Strain" 

	NUST_Merged_Table_Num <- merge(NUST_Meta_Table_Mod2,NUST_Genotypes_Table_Mod_Num_Comb,by="Strain")
	dim(NUST_Merged_Table_Num)
	colnames(NUST_Merged_Table_Num)
	
	
# Filter Genotype Table based on year and Prog_Breeder_Factor

	dupIndices <- which(duplicated(as.character(NUST_Merged_Table[,1])))
	dupStrain <- as.character(NUST_Merged_Table[dupIndices,1])

	dupIndices_in_Table <- which(as.character(NUST_Merged_Table[,1]) %in% dupStrain)

	NUST_Merged_Table_noDup <- NUST_Merged_Table[-dupIndices,]

	rownames(NUST_Merged_Table_noDup) <- NUST_Merged_Table_noDup[,1]
	year_filt_indices <- (which(as.numeric(as.character(NUST_Merged_Table_noDup[,7])) >= 2010))
	NUST_Merged_Table_Filt1 <- NUST_Merged_Table_noDup[year_filt_indices,] 

	dim(NUST_Merged_Table_noDup)
	dim(NUST_Merged_Table_Filt1)


	dupIndices_Num <- which(duplicated(as.character(NUST_Merged_Table_Num[,1])))
	dupStrain_Num <- as.character(NUST_Merged_Table_Num[dupIndices,1])
	dupIndices_in_Table_Num <- which(as.character(NUST_Merged_Table_Num[,1]) %in% dupStrain_Num)

	NUST_Merged_Table_Num_noDup <- NUST_Merged_Table_Num[-dupIndices_Num,]
	rownames(NUST_Merged_Table_Num_noDup) <- NUST_Merged_Table_Num_noDup[,1]
	year_filt_indices <- (which(as.numeric(as.character(NUST_Merged_Table_Num_noDup[,7])) >= 2010))
	NUST_Merged_Table_Num_Filt1 <- NUST_Merged_Table_Num_noDup[year_filt_indices,] 


### Apply Filter(min program size 50 to reduce the number of programs to 12) 
####

	minProgramSize <- 50
	BrProg_col <- 9
	NUST_Merged_Table_noDup[,BrProg_col] <- gsub("_","-",NUST_Merged_Table_noDup[,BrProg_col])
	BrProg_factor <- factor(NUST_Merged_Table[,BrProg_col]) #,labels=c(1:length(levels(factor(NUST_Merged_Table_Filt1[,9])))))
	BrProg_factor_rm <- which(table(BrProg_factor)< minProgramSize)
	BrProg_filt_name <- names(table(BrProg_factor))[-BrProg_factor_rm]
	BrProg_factor_filt_indices <- which(as.character(BrProg_factor) %in% BrProg_filt_name)

	BrProg_factor_filt <- as.character(BrProg_factor)[BrProg_factor_filt_indices]
	BrProg_factor_filt_table <- table(as.character(BrProg_factor)[BrProg_factor_filt_indices])
	length(BrProg_factor_filt_table)
	BrProg_filt <- BrProg_factor[BrProg_factor_filt_indices]



	MG_col <- 10 
	MG_factor <- factor(NUST_Merged_Table_noDup[,MG_col])
	MG_filt <- MG_factor[BrProg_factor_filt_indices]

### Filtered Genotype Table 

	init <- ncol(NUST_Meta_Table_Mod2)+1
	final <- ncol(NUST_Merged_Table_noDup)
	NUST_Genotypes_Table_Mod_Filt1 <- NUST_Merged_Table_noDup[BrProg_factor_filt_indices,init:final]


    NUST_Genotypes_Table_Mod_Num_Filt1 <- NUST_Merged_Table_Num[BrProg_factor_filt_indices,init:final]

    rownames(NUST_Genotypes_Table_Mod_Filt1) <- rownames(NUST_Merged_Table_noDup[BrProg_factor_filt_indices,init:final])
    rownames(NUST_Genotypes_Table_Mod_Num_Filt1) <- rownames(NUST_Merged_Table_Num_noDup[BrProg_factor_filt_indices,init:final])

### Filter for markers with genetic map information

	# markers_in_GenoTable <- colnames(NUST_Merged_Table_noDup[BrProg_factor_filt_indices,init:final]) 
	# markerFilter <- which(markers_in_GenoTable %in% markers_with_map)

	# length(markers_in_GenoTable[markerFilter])
	# length(which(markers_with_map %in% markers_in_GenoTable))
	# length(which(is.na(markers_with_map[which(markers_with_map %in% markers_in_GenoTable)])))

	NUST_Genotypes_Table_Mod_Filt <- as.matrix(NUST_Genotypes_Table_Mod_Filt1)
	NUST_Genotypes_Table_Mod_Num_Filt <- apply(as.matrix(NUST_Genotypes_Table_Mod_Num_Filt1),2,as.numeric)

	rownames(NUST_Genotypes_Table_Mod_Num_Filt) <- rownames(NUST_Genotypes_Table_Mod_Num_Filt1)
	
	dim(NUST_Genotypes_Table_Mod_Filt)
	dim(NUST_Genotypes_Table_Mod_Num_Filt)

######### Data Prep for GP model training

 StrainID_List <- strsplit(as.character(NUST_BLUEs[,1]),"_")

 StrainID <- unlist(lapply(StrainID_List,function(x) paste(x[[1]],x[[2]],sep="")))
 StrainID1 <- gsub("MGIII","",StrainID) 
 StrainID2 <- gsub("MGII","",StrainID1) 
 StrainID3 <- gsub("MGI","",StrainID2) 
 StrainID4 <- gsub("MG0","",StrainID3) 
 StrainID5 <- gsub("MG0","",StrainID4)
 StrainID6 <- gsub(" ","",StrainID5)
 StrainIDMod <- StrainID6
 #rownames(NUST_BLUEs) <-  StrainIDMod 
 length(which(StrainIDMod %in% rownames(NUST_Genotypes_Table_Mod_Filt)))
 
 commonStrainID <- StrainIDMod[(which(StrainIDMod %in% rownames(NUST_Genotypes_Table_Mod_Filt)))]
 
 Diff_StrainID <- setdiff(rownames(NUST_Genotypes_Table_Mod_Filt),commonStrainID)

 NUST_GenoTable_Filtered <- cbind(rownames(NUST_Genotypes_Table_Mod_Filt),NUST_Genotypes_Table_Mod_Filt)
 colnames(NUST_GenoTable_Filtered)[1] <- "StrainID" 
 
 
 NUST_BLUEs_Filt <- NUST_BLUEs[(which(StrainIDMod %in% rownames(NUST_Genotypes_Table_Mod_Filt))),]
 NUST_BLUEs_Filt[,1] <-  commonStrainID  
 colnames(NUST_BLUEs_Filt)[1] <- "StrainID" 
 
 NUST_Data_Table1 <- merge(NUST_GenoTable_Filtered,NUST_BLUEs_Filt,by="StrainID")
 
 dupIndices_Data <- which(duplicated(NUST_Data_Table1[,"StrainID"]))
 NUST_Data_Table <- NUST_Data_Table1[-dupIndices_Data,]
 
 NUST_GenoTable_Num_Filtered <- cbind(rownames(NUST_Genotypes_Table_Mod_Num_Filt),NUST_Genotypes_Table_Mod_Num_Filt)
 colnames(NUST_GenoTable_Num_Filtered)[1] <- "StrainID" 
 
   
####### Filtered Table in Numeric Format 
 
 NUST_Data_Table1_Num <- merge(NUST_GenoTable_Num_Filtered,NUST_BLUEs_Filt,by="StrainID")
 dupIndices_Data <- which(duplicated(NUST_Data_Table1_Num[,"StrainID"]))
 NUST_Data_Table_Num <- NUST_Data_Table1_Num[-dupIndices_Data,]

 NAIndices <- which(is.na(NUST_Data_Table_Num[,"YieldBuA"]))
 NUST_Data_Table_Num_Filt <- NUST_Data_Table_Num[-NAIndices,]
    
	
return(NUST_Data_Table_Num_Filt)

}




# getMergedData <- function(gt2d,Pheno,testIDs){

   	
	# Non_ZeroIndices <- NULL
	# Genotypes_VCF <-   gt2d[,-c(1:5,Non_ZeroIndices)]
		
	# Genotypes_VCF_ID <- colnames(Genotypes_VCF)
    # markerID <- as.vector(unlist(gt2d[,1]))
  
# ### Remove special characters from strain ID in meta table and genotype table

	# Genotypes_VCF_ID <- gsub("-","",Genotypes_VCF_ID) 
	# Genotypes_VCF_ID1 <- gsub("\\.","",Genotypes_VCF_ID) 
	# Genotypes_VCF_ID2 <- gsub("\\(","",Genotypes_VCF_ID1) 
	# Genotypes_VCF_ID3 <- gsub("\\)","",Genotypes_VCF_ID2) 
	# Genotypes_VCF_ID4 <- gsub("\\_","",Genotypes_VCF_ID3)


    # if(!is.null(testIDs)){ TestIDs <- gsub("[_-]","",testIDs)
	# }else if(is.null(testIDs)){TestIDs <- testIDs}
	
# ### Checks 1


	# length(Genotypes_VCF_ID4)
	# length(unique(Genotypes_VCF_ID4))

# ### Remove duplicated IDs from genotype table
	# Genotypes_Table_Mod <- cbind(Genotypes_VCF_ID4,t(Genotypes_VCF)) 
	# colnames(Genotypes_Table_Mod) <- c("Strain",markerID)

# ### Numeric coded genotype table from merged data table 

	# Genotypes_Table_Mod_Merged <- Genotypes_Table_Mod
	# Genotypes_Table_Mod_Num1 <- apply(Genotypes_Table_Mod_Merged[,-1],2,function(x) gsub("BB","-1",x)) 
	# Genotypes_Table_Mod_Num2 <- apply(Genotypes_Table_Mod_Num1,2,function(x) gsub("AB","0",x)) 
	# Genotypes_Table_Mod_Num3 <- apply(Genotypes_Table_Mod_Num2,2,function(x) gsub("AA","1",x)) 
	
	
	# if(length(which(rownames(Genotypes_Table_Mod_Num3) %in% "SNPID")) >=1){
	# Genotypes_Table_Mod_Num3A <- Genotypes_Table_Mod_Num3[-which(rownames(Genotypes_Table_Mod_Num3) %in% "SNPID"),]
    # }
	# if(length(which(rownames(Genotypes_Table_Mod_Num3) %in% "SNPID")) <1){
	# Genotypes_Table_Mod_Num3A <- Genotypes_Table_Mod_Num3
    # }
	
	# Genotypes_Table_Mod_Num <- apply(Genotypes_Table_Mod_Num3A,2,function(x) as.numeric(x)+1)


	# Genotypes_Table_Mod_Num_Comb <- cbind(Genotypes_Table_Mod_Merged[,1],Genotypes_Table_Mod_Num)
	# colnames(Genotypes_Table_Mod_Num_Comb)[1] <- "Strain" 

	
	
	# Genotype_Table_Num <- Genotypes_Table_Mod_Num_Comb
	# dim(Genotype_Table_Num)
	# colnames(Genotype_Table_Num)
	
# # Filter Genotype Table and remove duplicate IDs
	
	# dupIndices_Num <- which(duplicated(as.character(Genotype_Table_Num[,1])))
	# dupStrain_Num <- as.character(Genotype_Table_Num[dupIndices_Num,1])
	# dupIndices_in_Table_Num <- which(as.character(Genotype_Table_Num[,1]) %in% dupStrain_Num)

   # if(length(dupIndices_Num) >=1) {
	# Genotype_Table_Num_noDup <- Genotype_Table_Num[-dupIndices_Num,]
	# rownames(Genotype_Table_Num_noDup) <- Genotype_Table_Num_noDup[,1]
	# Genotype_Table_Num_Filt1 <- Genotype_Table_Num_noDup
	
	
	# Genotypes_Table_Mod_Num_Filt0 <- apply(as.matrix(Genotype_Table_Num_Filt1[,-1]),2,as.numeric)
	# rownames(Genotypes_Table_Mod_Num_Filt0) <- rownames(Genotype_Table_Num_Filt1)
	# dim(Genotypes_Table_Mod_Num_Filt0)
	# Genotypes_Table_Mod_Num_Filt <- cbind(rownames(Genotypes_Table_Mod_Num_Filt0),Genotypes_Table_Mod_Num_Filt0)
	
   # }
   # if(length(dupIndices_Num) <1) {
	# Genotype_Table_Num_noDup <- Genotype_Table_Num
	# rownames(Genotype_Table_Num_noDup) <- Genotype_Table_Num_noDup[,1]
	# Genotype_Table_Num_Filt1 <- Genotype_Table_Num_noDup
		
	# Genotypes_Table_Mod_Num_Filt0 <- apply(as.matrix(Genotype_Table_Num_Filt1[,-1]),2,as.numeric)
	# rownames(Genotypes_Table_Mod_Num_Filt0) <- rownames(Genotype_Table_Num_Filt1)
	# dim(Genotypes_Table_Mod_Num_Filt0)
	# Genotypes_Table_Mod_Num_Filt<- cbind(rownames(Genotypes_Table_Mod_Num_Filt0),Genotypes_Table_Mod_Num_Filt0)
   # }

# ### Filtered Genotype Table  
# ### Separate train and test sets
	
	# Test_Genotypes_Table_Mod_Num_Filt <- NULL
# #### 
    # if(!is.null(TestIDs)){
	 
	  # testIndices <- which(as.character(Genotypes_Table_Mod_Num_Filt[,1]) %in% TestIDs)
	  # StrainIDs <- as.character(Genotypes_Table_Mod_Num_Filt[,1])
	  # TrainIDs <- setdiff(StrainIDs,TestIDs)
	  # trainIndices <- which(as.character(Genotypes_Table_Mod_Num_Filt[,1]) %in% TrainIDs)
	  # Test_Genotypes_Table_Mod_Num_Filt <- Genotypes_Table_Mod_Num_Filt[testIndices,]
          # Train_Genotypes_Table_Mod_Num_Filt <- Genotypes_Table_Mod_Num_Filt[trainIndices,]
    # }else if(is.null(TestIDs)){ 
     
	  # StrainIDs <- as.character(Genotypes_Table_Mod_Num_Filt[,1])
	  # TrainIDs <- StrainIDs
	  # trainIndices <- which(as.character(Genotypes_Table_Mod_Num_Filt[,1]) %in% TrainIDs)
	  # Train_Genotypes_Table_Mod_Num_Filt <- Genotypes_Table_Mod_Num_Filt[trainIndices,]
    # }
  
# ######### Data Prep for GP model training

# ############# Process IDs
# ### PhenoIDs  

	# StrainID_List <- strsplit(as.character(Pheno[,1]),"[-_.()]")
	# StrainID <- unlist(lapply(StrainID_List,function(x) paste(x,collapse="")))

# ## Remove MG from PhenoIDs
	# if(length(grep("MG",as.character(StrainID))) >1){
		  
		  # StrainIDMod <- gsub("MG.*","",as.character(StrainID))

	# }else if(length(grep("MG",as.character(StrainID))) <1){
		# StrainIDMod <- as.character(StrainID)
  	# }	

   
        # Pheno1 <- cbind(Pheno,StrainIDMod)
	# Pheno1[,1] <- StrainID
	# colnames(Pheno1)[ncol(Pheno1)] <- "StrainID"
				
# ### GenoIDs  
	
	# # length(which(StrainIDMod %in% trainStrainID))
  
    # # if(length(grep("MG",as.character(StrainID))) >1 & Train_Genotypes_Table_Mod_Num_Filt)[,"MG"] )  {
		  
		  # # trainStrainIDMG <- paste(trainStrainID,"MG",
		  # # length(which(StrainIDMod %in% rownames(Train_Genotypes_Table_Mod_Num_Filt)))
	# # }

    # # if(length(grep("MG",as.character(StrainID))) <1){
			# # StrainIDMod <- as.character(StrainID)
    # # }	
  
  
  # trainStrainID <- gsub("[-_.()]","",(Train_Genotypes_Table_Mod_Num_Filt)[,1])
  # commonStrainID <- Pheno1[(which(as.character(Pheno1[,"StrainID"]) %in% trainStrainID)),"StrainID"]
  # Diff_StrainID <- setdiff(trainStrainID,commonStrainID)

  # GenoTable_Filtered <- cbind(trainStrainID,Train_Genotypes_Table_Mod_Num_Filt)
  # colnames(GenoTable_Filtered)[1] <- "StrainID" 
            
  # PhenoTable_Filtered <- Pheno1[which(as.character(Pheno1[,"StrainID"]) %in% trainStrainID),]
	
  
# ### merge geno and pheno tables  
 # # Data_Table1_Num <- merge(GenoTable_Filtered,PhenoTable_Filtered,by="StrainID")
  
  # Data_Table1_Num <- merge(GenoTable_Filtered,PhenoTable_Filtered,by="StrainID",all=TRUE)
 
    
 
   # if( length(grep("MG",colnames(Data_Table1_Num)))>0 ){ 
      
	   # positiveIndices <- which(as.numeric(as.character(Data_Table1_Num[,"MG"])) >0) 
	   # zeroIndices <-  which(as.numeric(as.character(Data_Table1_Num[,"MG"])) == 0) 
	   # negativeIndices <- which(as.numeric(as.character(Data_Table1_Num[,"MG"])) < 0)
	   # StrainIDModPhenoMG <- rep(0,nrow(Data_Table1_Num))
	   
       # StrainIDModPhenoMG[positiveIndices] <- paste(as.character(Data_Table1_Num[positiveIndices,"StrainID"]),"MG",as.roman(as.numeric(as.character(Data_Table1_Num[positiveIndices,"MG"]))),sep="")
	   # StrainIDModPhenoMG[zeroIndices] <- paste(as.character(Data_Table1_Num[zeroIndices,"StrainID"]),"MG",as.numeric(as.character(Data_Table1_Num[zeroIndices,"MG"])),sep="")
	   # StrainIDModPhenoMG[negativeIndices] <- paste(as.character(Data_Table1_Num[negativeIndices,"StrainID"]),"MG00",sep="")
  
       # Data_Table1_Num_Mod <- cbind(Data_Table1_Num,StrainIDModPhenoMG)
	   # colnames(Data_Table1_Num_Mod)[ncol(Data_Table1_Num_Mod)] <- "StrainIDModPheno"
   
	# }
    # if(length(grep("MG",colnames(Data_Table1_Num)))==0 ){ 
 
        # Data_Table1_Num_Mod <- cbind(Data_Table1_Num,Data_Table1_Num[,"StrainID"])
		# colnames(Data_Table1_Num_Mod)[ncol(Data_Table1_Num_Mod)] <- "StrainIDModPheno"
	# }
		 
 
# ### Dealing with duplicated data 
 
  # # dupId_Data <- Data_Table1_Num[which(duplicated(Data_Table1_Num[,"StrainID"])),"StrainID"]
  # # dupId_Indices <- lapply(dupId_Data,function(x) which(as.character(Data_Table1_Num[,"StrainID"]) %in% as.character(x)))
  # # dupId_Indices_Len <- lapply(dupId_Indices,length)
  
  # # table(unlist(dupId_Indices_Len)) 
  # # dupData_List <- lapply(dupId_Indices,function(x) Data_Table1_Num[as.vector(x),])
  # # dupData_NA_List <- lapply(dupData_List,function(x) apply(x,1,function(y) length(which(is.na(y)))))
  
  # # StrainID_Table <- cbind(StrainIDMod,StrainID)  
  # # colnames(StrainID_Table) <- c("StrainID","StrainIDPheno")
  # # Data_Table1_Num_Mod <- merge(StrainID_Table,Data_Table1_Num,by="StrainID",all.y=TRUE)


  # dupIDIndices <- which(duplicated(Data_Table1_Num_Mod[,"StrainIDModPheno"]))

    
 # if(length(dupIDIndices) >0){
 
    # Data_Table_Num <- Data_Table1_Num_Mod[-dupIDIndices,]
	# rownames(Data_Table_Num) <- Data_Table_Num[,"StrainIDModPheno"]
  # }
  
  # if(length(dupIDIndices) ==0){
     # Data_Table_Num <- Data_Table1_Num_Mod
	 # rownames(Data_Table_Num) <- Data_Table_Num[,"StrainIDModPheno"]
  # }
     
# ## Check difference of genotypic scores 
   
  
# ####### Filtered Table in Numeric Format 
# ####################################################################################
   # #Data_Table_Num <- Data_Table1_Num
   # #rownames(Data_Table_Num) <- Data_Table1_Num[,"StrainID"]
  
   # Train_Data_Table_Num_Filt <- Data_Table_Num 
  	
   # return(list(Train_Data_Table_Num_Filt,Test_Genotypes_Table_Mod_Num_Filt))

# }

 # gt2d <- t_Geno()
 # Pheno <- Pheno()
 # testIDs <- NULL

getMergedData <- function(gt2d, Pheno, testIDs){

    # Extract genotype columns and remove metadata columns (first 5)
    Genotypes_VCF <- gt2d[,-c(1:5)]
    markerID <- as.vector(unlist(gt2d[, 1]))
   
  # colnames(genoImpDF) <- paste("ss",as.vector(as.data.frame(genoImp)[,"SNPID"]),sep="-")
    markerIDMod <-  paste("ss",markerID,sep="-")
  
    # Clean Genotypes IDs
    Genotypes_VCF_ID <- gsub("[-._()]", "", colnames(Genotypes_VCF))
  
    # Clean test IDs
    if (!is.null(testIDs)) { 
        TestIDs <- gsub("[_-]", "", testIDs)
    } else {
        TestIDs <- testIDs
    }
    
    # Check for duplicates
    if (length(unique(Genotypes_VCF_ID)) != length(Genotypes_VCF_ID)) {
        warning("Duplicate Genotype IDs found!")
    }

    # Add cleaned IDs to genotype table
    Genotypes_Table_Mod <- cbind(Genotypes_VCF_ID, t(Genotypes_VCF))
    colnames(Genotypes_Table_Mod) <- c("Strain", markerIDMod)

     # !
    # Recoding genotypes from BB/AB/AA to 012 and convert to numeric
    Genotypes_Table_Mod_Num <- apply(Genotypes_Table_Mod[,-1], 2, function(x) {
        as.numeric(gsub("AA", "2", gsub("AB", "1", gsub("BB", "0", x)))) 
    })
    
    Genotypes_Table_Mod_Num <- cbind.data.frame(Genotypes_Table_Mod[,1], Genotypes_Table_Mod_Num)
    colnames(Genotypes_Table_Mod_Num)[1] <- "Strain"
  
    # Remove duplicated IDs
    if (anyDuplicated(Genotypes_Table_Mod_Num[,1])) {
        dupIndices_Num <- which(duplicated(Genotypes_Table_Mod_Num[,1]))
		Genotype_Table_Num_noDup <- Genotypes_Table_Mod_Num[-dupIndices_Num,]
    } else{
        Genotype_Table_Num_noDup <- Genotypes_Table_Mod_Num
    }
    rownames(Genotype_Table_Num_noDup) <- Genotype_Table_Num_noDup[,1]

    # Filtered genotype table (numeric format)
    Genotypes_Table_Mod_Num_Filt <- apply(Genotype_Table_Num_noDup[,-1], 2, as.numeric)
    rownames(Genotypes_Table_Mod_Num_Filt) <- rownames(Genotype_Table_Num_noDup)

    # print(paste(dim(Genotypes_Table_Mod_Num_Filt)))
    # print(paste(rownames(Genotypes_Table_Mod_Num_Filt)[1:5])) 
	# print(paste(TestIDs))

    # Split train and test sets
    if (!is.null(TestIDs)) {
	    print("TestIn")
        #testIndices <- which(Genotypes_Table_Mod_Num_Filt[,1] %in% TestIDs)
        testIndices <- which(as.character(rownames(Genotypes_Table_Mod_Num_Filt)) %in% as.character(TestIDs))
		trainIndices <- setdiff(c(1:nrow(Genotypes_Table_Mod_Num_Filt)),testIndices)
        
        Test_Genotypes_Table_Mod_Num_Filt <- Genotypes_Table_Mod_Num_Filt[testIndices,]
        Train_Genotypes_Table_Mod_Num_Filt <- Genotypes_Table_Mod_Num_Filt[trainIndices,]
    }else{
        Train_Genotypes_Table_Mod_Num_Filt <- Genotypes_Table_Mod_Num_Filt
		Test_Genotypes_Table_Mod_Num_Filt <- NULL
    }

    # Process phenotype IDs
    Pheno[,1] <- gsub("[-_.()]", "", Pheno[,1])
    if (any(grepl("MG", Pheno[,1]))) {
        Pheno[,1] <- gsub("MG.*", "", Pheno[,1])
    }
	colnames(Pheno)[1] <- "StrainID"

    # Merge geno and pheno data
    trainStrainID <- gsub("[-_.()]", "", rownames(Train_Genotypes_Table_Mod_Num_Filt))
    commonStrainID <- Pheno[which(Pheno[, "StrainID"] %in% trainStrainID), "StrainID"]
    Diff_StrainID <- setdiff(trainStrainID, commonStrainID) # IDs not matching

    GenoTable_Filtered <- cbind.data.frame(rownames(Train_Genotypes_Table_Mod_Num_Filt),Train_Genotypes_Table_Mod_Num_Filt)
    colnames(GenoTable_Filtered)[1] <- "StrainID"
	
	PhenoTable_Filtered <- Pheno[which(Pheno[,"StrainID"] %in% trainStrainID),]
  
    Data_Table1_Num <- merge(GenoTable_Filtered, PhenoTable_Filtered,by="StrainID")

     print("Merge Done")
    # Check if merge was successful
    mergedIDs <- Data_Table1_Num$StrainID
    missingInGeno <- setdiff(PhenoTable_Filtered$StrainID, mergedIDs)
    missingInPheno <- setdiff(GenoTable_Filtered$StrainID, mergedIDs)

   
    # Handle merge failure gracefully
	if(length(mergedIDs) > 1){
     if (length(missingInGeno) > 0 | length(missingInPheno) > 0) {
	     mergeSuccess <- TRUE
		 if(length(missingInGeno)==0){missingInGeno="None"} 
		 if(length(missingInPheno)==0){missingInPheno="None"} 
		 warning("Some IDs did not match between genotype and phenotype tables.")
     }else if(length(missingInGeno)==0 && length(missingInPheno)== 0){
	      missingInGeno <- "None"
		  missingInPheno <- "None"
		  mergeSuccess <- TRUE
     }
    }else if(length(mergedIDs) <=1){
        mergeSuccess <- FALSE
    }
	
	mergeStatus <- list(
        missingInGeno = missingInGeno,  # IDs present in Pheno but not in Geno
        missingInPheno = missingInPheno # IDs present in Geno but not in Pheno
    )


    # Handle potential MG columns
    if ("MG" %in% colnames(Data_Table1_Num)) {
        positiveIndices <- which(as.numeric(as.character(Data_Table1_Num[,"MG"])) > 0)
        zeroIndices <- which(as.numeric(as.character(Data_Table1_Num[,"MG"])) == 0)
        negativeIndices <- which(as.numeric(as.character(Data_Table1_Num[,"MG"])) < 0)
      
        StrainIDModPhenoMG <- rep(0, nrow(Data_Table1_Num))
        StrainIDModPhenoMG[positiveIndices] <- paste(Data_Table1_Num[positiveIndices,"StrainID"], "MG", as.roman(Data_Table1_Num[positiveIndices,"MG"]), sep="")
        StrainIDModPhenoMG[zeroIndices] <- paste(Data_Table1_Num[zeroIndices,"StrainID"], "MG", Data_Table1_Num[zeroIndices,"MG"], sep="")
        StrainIDModPhenoMG[negativeIndices] <- paste(Data_Table1_Num[negativeIndices,"StrainID"], "MG00", sep="")
      
        Data_Table1_Num <- cbind.data.frame(Data_Table1_Num, StrainIDModPhenoMG)
        colnames(Data_Table1_Num)[ncol(Data_Table1_Num)] <- "StrainIDModPheno"
    } else {
        Data_Table1_Num <- cbind.data.frame(Data_Table1_Num,Data_Table1_Num[,"StrainID"])
        colnames(Data_Table1_Num)[ncol(Data_Table1_Num)] <- "StrainIDModPheno"
    }

    # Remove duplicate StrainID
    if (anyDuplicated(Data_Table1_Num[,"StrainIDModPheno"])) {
        dupIDIndices <- which(duplicated(Data_Table1_Num[,"StrainIDModPheno"]))
        Data_Table_Num <- Data_Table1_Num[-dupIDIndices,]
    } else {
        Data_Table_Num <- Data_Table1_Num
    }
  
    rownames(Data_Table_Num) <- Data_Table_Num[,"StrainIDModPheno"]
  
    return(list(
        Train_Data_Table_Num_Filt = Data_Table_Num, 
        Test_Genotypes_Table_Mod_Num_Filt = Test_Genotypes_Table_Mod_Num_Filt, 
        mergeStatus = mergeStatus,
        mergeSuccess = mergeSuccess
    ))

}


getProcessedData <- function(Data_Table_Num_List,trait){

     TrainData_Table_Num <- Data_Table_Num_List[[1]]
	 TestData_Table_Num_Filt<- Data_Table_Num_List[[2]]
	 
	if(length(trait)>0){
	 ### Remove lines with 'NA' for trait values
	  if(length(trait)==1){
	   NAIndices <-  which(is.na(TrainData_Table_Num[,trait]))
	   if(length(NAIndices)>=1){
	    Train_Data_Table_Num_Filt <- TrainData_Table_Num[-NAIndices,]
	   }
	   if(length(NAIndices)<1){
	    Train_Data_Table_Num_Filt <- TrainData_Table_Num
	   }
	  }else if(length(trait)>1){
	   NAIndices <- c(unlist(apply(TrainData_Table_Num[,trait],2,function(x)which(is.na(x)))))
	   if(length(NAIndices)>=1){
	  
        Train_Data_Table_Num_Filt <- TrainData_Table_Num[-NAIndices,]
	   }
	   if(length(NAIndices)<1){
	  
        Train_Data_Table_Num_Filt <- TrainData_Table_Num
	   }
      }
	  
     return(list(Train_Data_Table_Num_Filt,TestData_Table_Num_Filt)) 
	 
	 }else if(length(trait)==0){
	 
	  return("Warning !.You've not selected any trait")
	  }
}



getTasObj <- function(infileVCF){
    tasGeno <- rTASSEL::readGenotypeTableFromPath(
		path = infileVCF,
		sortPositions=TRUE
	)
    return(tasGeno)
}



getFilteredSitesGenoData <- function(tasGeno,siteMinCnt,MAF){
   
	tasGenoFilt <- rTASSEL::filterGenotypeTableSites(
		tasObj = tasGeno,
		siteMinCount = siteMinCnt,
		siteMinAlleleFreq = MAF,
		siteMaxAlleleFreq = 1.0,
		siteRangeFilterType = "none"
	)

   
   return(tasGenoFilt)
}



getFilteredTaxaGenoData <- function(tasGeno,MinNotMissing){

   	
    tasGenoFilt <- rTASSEL::filterGenotypeTableTaxa(
	   tasGeno,
	   minNotMissing = MinNotMissing,
	   minHeterozygous = 0,
	   maxHeterozygous = 1,
	   taxa = NULL
	)

   return(tasGenoFilt)
}




# getImputedData <- function(FiltGeno,l,k,impMethod){ 

  # if(impMethod=="LDKNNI"){
   # tasGenoImp <- imputeLDKNNi(FiltGeno, highLDSSites = l, knnTaxa = k, maxDistance = 1e+07)
  # } 
  # if(impMethod=="Numeric"){
   # tasGenoImp <- imputeNumeric(FiltGeno,byMean = TRUE,nearestNeighbors = 5, distance = c("Euclidean", "Manhattan", "Cosine")[1])
  # }
  
  # return(tasGenoImp)
# } 


getImputedData_LDKNNI <- function(FiltGeno,l,k){ 

   tasGenoImp <- rTASSEL::imputeLDKNNi(FiltGeno, highLDSSites = l, knnTaxa = k, maxDistance = 1e+07)
  
  return(tasGenoImp)
} 

getImputedData_Num <- function(FiltGeno,nN,Dist){
  
  
   tasGenoImp <- rTASSEL::imputeNumeric(FiltGeno,byMean = TRUE,nearestNeighbors = nN, distance = Dist)
  
  return(tasGenoImp)
}


getGenoData_API <- function(FiltGeno){
  
    filtGenoMat <- as.matrix(FiltGeno)
    filtGenoMat[is.na(filtGenoMat)] <- 9
    currentGenoMat <- cbind.data.frame(rownames(filtGenoMat),filtGenoMat)

    tableReport <- rJava::new(
    rJava::J("net.maizegenetics.dna.map.PositionListTableReport"),
    FiltGeno %>% rTASSEL:::getPositionList()) %>% 
    rTASSEL:::tableReportToDF() %>% as.data.frame()
      	
	varSplit <- strsplit(tableReport[,"VARIANT"],"/")
	varSplitTab <- cbind.data.frame(unlist(lapply(varSplit,function(x) x[1])),unlist(lapply(varSplit,function(x) x[2])))

    vcfIDTab <- cbind.data.frame(tableReport[,c("Name","Chromosome","Position")],varSplitTab)
	colnames(vcfIDTab) <- c("SNPID","Chrom","Position","REF","ALT")
	

    # print(dim(vcfIDTab))
	# print(is.data.frame(vcfIDTab))
    write.table(vcfIDTab,"currentVCFIDTab.txt",quote=FALSE,sep="\t",row.names=FALSE,col.names=TRUE)
	
    write.table(currentGenoMat,"current_GenoTable.genotypes",quote=FALSE,sep=" ",row.names=FALSE,col.names=FALSE)
 
}

#####

getImpGenoData_API <- function(vcfIDTab){
    
	# vcfIDTab_DF <- as.data.frame(vcfIDTab)
    genoImp <-  read.table("imputed_out.genotypes",sep=" ",header=FALSE)
	vcfIDTab_DF <- as.data.frame(read.table("currentVCFIDTab.txt",sep="\t",header=TRUE))
	
	## Add check to verify that the dimensions match and send a message to the app.   
	genoImpDF <- as.data.frame(genoImp[,-1])
    rownames(genoImpDF) <- genoImp[,1]
	colnames(genoImpDF) <- as.vector(unlist(vcfIDTab_DF[,"SNPID"]))
    genoImpDFT <- as.data.frame(t(genoImpDF))
	genoImpDFT$SNPID <- as.vector(unlist(vcfIDTab_DF[,"SNPID"]))
	# print(dim(genoImpDFT))
    genoImpDFOut <- merge(vcfIDTab_DF,genoImpDFT,by="SNPID")
	genoImpDFOut_Sort <- genoImpDFOut[order(genoImpDFOut$Chrom,genoImpDFOut$Position),]
	
	
	# print(dim(genoImpDFOut))
    return(as_tibble(genoImpDFOut_Sort))
}

######


getGenoTas_to_DF_Old <- function(tasGeno){

    tasSumExp <- rTASSEL::getSumExpFromGenotypeTable(tasObj = tasGeno)
	
	tasGenoDF <- (SummarizedExperiment::assays(tasSumExp)[[1]])
	colnames(tasGenoDF) <- SummarizedExperiment::colData(tasSumExp)[,"Sample"]
	
   	
    ### Extract Table Report DF 
	
	tableReport <- rJava::new(
    rJava::J("net.maizegenetics.dna.map.PositionListTableReport"),
    tasGeno %>% rTASSEL:::getPositionList()) %>% 
    rTASSEL:::tableReportToDF() %>% as.data.frame()
      	
	varSplit <- strsplit(tableReport[,"VARIANT"],"/")
	varSplitTab <- cbind.data.frame(unlist(lapply(varSplit,function(x) x[1])),unlist(lapply(varSplit,function(x) x[2])))

    vcfIDTab <- cbind.data.frame(tableReport[,c("Name","Chromosome","Position")],varSplitTab)
	colnames(vcfIDTab) <- c("SNPID","Chrom","Position","REF","ALT")
		
	gt2d_tasGeno <-as_tibble(cbind.data.frame(vcfIDTab,tasGenoDF))
	
	return(gt2d_tasGeno)
  
}



getGenoTas_to_DF <- function(tasGeno){

    tasGenoMat <- as.matrix(tasGeno)
	
	tasGenoDF <- as.data.frame(t(tasGenoMat))
   	tasGenoDF$SNPID <- rownames(tasGenoDF)
	
    ### Extract Table Report DF 
	
	tableReport <- rJava::new(
		rJava::J("net.maizegenetics.dna.map.PositionListTableReport"),
		tasGeno %>% rTASSEL:::getPositionList()) %>% 
        rTASSEL:::tableReportToDF() %>% as.data.frame()
      	
	varSplit <- strsplit(tableReport[,"VARIANT"],"/")
	varSplitTab <- cbind.data.frame(unlist(lapply(varSplit,function(x) x[1])),unlist(lapply(varSplit,function(x) x[2])))

    vcfIDTab <- cbind.data.frame(tableReport[,c("Name","Chromosome","Position")],varSplitTab)
	colnames(vcfIDTab) <- c("SNPID","Chrom","Position","REF","ALT")
		
	# gt2d_tasGeno <-as_tibble(cbind.data.frame(vcfIDTab,tasGenoDF))
	gt2d_tasGeno <- as_tibble(merge(vcfIDTab,tasGenoDF,by="SNPID"))
	return(gt2d_tasGeno)
  
}




getPredictionData <- function(Data_Table_Num_List,noCandidates){

     TrainData_Table_Num_Filt <- Data_Table_Num_List[[1]]
	 TestData_Table_Num_Filt <- Data_Table_Num_List[[2]]
	 set.seed(125)
	 CandidateIndices <- sample(c(1:nrow(TrainData_Table_Num_Filt)),noCandidates)
	 Candidates <- as.character(TrainData_Table_Num_Filt[CandidateIndices,1])
	 
	 if(length(Candidates)==nrow(TrainData_Table_Num_Filt)){
	  
      Candidate_Data_Table_Num_Filt <- TrainData_Table_Num_Filt
	 }
	 if(length(Candidates)< nrow(TrainData_Table_Num_Filt)){
	  
	  Candidate_Data_Table_Num_Filt <- TrainData_Table_Num_Filt[CandidateIndices,]
      
	 }
     
     return(list(Candidate_Data_Table_Num_Filt,TestData_Table_Num_Filt)) 
	 
} 


### Step 2 : Get predicted genetic values usin kin.blup 

getRankedPredictedValues_V2 <- function(Data_Table_Num_Filt_List,nTraits,trait,GPModel,optTS=NULL){ 
   
	 TrainData_Table_Num_Filt <- Data_Table_Num_Filt_List[[1]]
	 TestData_Table_Num_Filt <- Data_Table_Num_Filt_List[[2]]
	 
	
	 TestGenoTable <- apply(TestData_Table_Num_Filt[,-1],2,as.numeric)
	 initCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[1]
	
	 if(is.null(optTS)){
	    
		 trainPheno0 <- as.numeric(as.character(TrainData_Table_Num_Filt[,trait]))
		 geno_012 <- apply(TrainData_Table_Num_Filt[,c(initCol:(ncol(TrainData_Table_Num_Filt)-nTraits))],2,as.numeric)
		 trainGeno <- apply(geno_012,2,function(x) x-1)
		 Geno <- as.character(TrainData_Table_Num_Filt[,1])
	 }
	 
	 if(!is.null(optTS)){
	     strainID <- as.character(TrainData_Table_Num_Filt[,1])
		 trainSetID <- as.character(as.vector(optTS))
	     trainIndices <- which(strainID %in% trainSetID)
		 trainPheno0 <- as.numeric(as.character(TrainData_Table_Num_Filt[trainIndices,trait]))
		 geno_012 <- apply(TrainData_Table_Num_Filt[trainIndices,c(initCol:(ncol(TrainData_Table_Num_Filt)-nTraits))],2,as.numeric)
		 trainGeno <- apply(geno_012,2,function(x) x-1)
		 Geno <- as.character(TrainData_Table_Num_Filt[trainIndices,1])
	 } 
	 
	 
	 if(anyNA(trainGeno)){	 
		trainGeno_Imp0 <- snpQC(trainGeno,impute=TRUE,remove=FALSE)
	 }else{trainGeno_Imp0 <- trainGeno}
	 
	 
	  if(anyNA(TestGenoTable)){ 
	    testGeno_Imp0 <- snpQC(TestGenoTable,impute=TRUE,remove=FALSE)
		testGeno_Imp1 <- apply(testGeno_Imp0,2,function(x) as.numeric(x-1))
		testNA <- apply(testGeno_Imp,2,function(x) length(which(is.na(x))))
		testNAIndices <-(which(unlist(testNA) !=0))
	 }else{testGeno_Imp1 <- apply(TestGenoTable,2,function(x) as.numeric(x-1)) 
	    testNAIndices <- NULL
	 }
	
### Remove lines with NA	 
	 if(anyNA(trainPheno0)){
	   ph_NA_Indices <- which(is.na(trainPheno0))
	   trainPheno <- trainPheno0[-ph_NA_Indices] 
	   trainGeno_Imp1 <- trainGeno_Imp0[-ph_NA_Indices,]
	   Geno <- as.character(TrainData_Table_Num_Filt[-ph_NA_Indices,1])
	   
	 }
	 if(!anyNA(trainPheno0)){
	  
	   trainPheno <- trainPheno0
	   trainGeno_Imp1 <- trainGeno_Imp0
	   Geno <- as.character(TrainData_Table_Num_Filt[,1])
	 }
	 

### Check trainGeno and testGeno contain the same marker set 
    if(!is.null(testNAIndices)){
	  trainssIDs <- colnames(trainGeno_Imp1)
	  testssIDs <- colnames(testGeno_Imp1)
	   if(length(trainssIDs) > length(testssIDs)){
		 NAssID <- setdiff(trainssIDs,testssIDs)
		 NAssIDIndex <- which(trainssIDs %in% NAssID)
		 trainGeno_Imp <-  trainGeno_Imp1[,-NAssIDIndex]
		 testGeno_Imp <-  testGeno_Imp1[,-testNAIndices]
	   }
	   if(length(trainssIDs) < length(testssIDs)){
		   NAssID <- setdiff(testssIDs,trainssIDs)
		   NAssIDIndex <- which(testssIDs %in% NAssID)
		   testGeno_Imp <-  testGeno_Imp1[,-c(NAssIDIndex,testNAIndices)]
		   trainGeno_Imp <-  trainGeno_Imp1
	   }
	   if(length(trainssIDs) == length(testssIDs)){
	       if(length(which(trainssIDs %in% testssIDs)) == length(trainssIDs)){ 
			   testGeno_Imp <-  testGeno_Imp1
			   trainGeno_Imp <-  trainGeno_Imp1
		   }
		   if(length(which(trainssIDs %in% testssIDs)) != length(trainssIDs)){ 
		       commonTestIndices <- which(testssIDs %in% trainssIDs)
			   commonTrainIndices <- which(trainssIDs %in% testssIDs)
			   testGeno_Imp <-  testGeno_Imp1[,commonTestIndices]
			   trainGeno_Imp <-  trainGeno_Imp1[,commonTrainIndices]
		   }
	   }
	 
	}
		
	if(is.null(testNAIndices) | length(testNAIndices)==0){
	
	     trainssIDs <- colnames(trainGeno_Imp1)
	     testssIDs <- colnames(testGeno_Imp1)
	   if(length(trainssIDs) > length(testssIDs)){
		 NAssID <- setdiff(trainssIDs,testssIDs)
		 NAssIDIndex <- which(trainssIDs %in% NAssID)
		 trainGeno_Imp <-  trainGeno_Imp1[,-NAssIDIndex]
		 testGeno_Imp <-  testGeno_Imp1[,-testNAIndices]
	   }
	   if(length(trainssIDs) < length(testssIDs)){
		   NAssID <- setdiff(testssIDs,trainssIDs)
		   NAssIDIndex <- which(testssIDs %in% NAssID)
		   testGeno_Imp <-  testGeno_Imp1[,-NAssIDIndex]
		   trainGeno_Imp <-  trainGeno_Imp1
	   }
	   if(length(trainssIDs) == length(testssIDs)){
	       if(length(which(trainssIDs %in% testssIDs)) == length(trainssIDs)){ 
			   testGeno_Imp <-  testGeno_Imp1
			   trainGeno_Imp <-  trainGeno_Imp1
		   }
		   if(length(which(trainssIDs %in% testssIDs)) != length(trainssIDs)){ 
		       commonTestIndices <- which(testssIDs %in% trainssIDs)
			   commonTrainIndices <- which(trainssIDs %in% testssIDs)
			   testGeno_Imp <-  testGeno_Imp1[,commonTestIndices]
			   trainGeno_Imp <-  trainGeno_Imp1[,commonTrainIndices]
		   }
	   }
			 
	 }	 
	 
	 
	 

## Kinship Matrix
	 # A <- A.mat(trainGeno_Imp)	
	 # colnames(A) <- Geno
	 # rownames(A) <- Geno

## Prepare Data Table for GP 
	 Data <- cbind.data.frame(Geno,trainPheno)
	 colnames(Data) <- c("Geno","Pheno")
	 Geno <- "Geno"
	 Pheno <- "Pheno"

	
	
	 
	 
	
#### Impute trainGeno and train using mixed.solve
	
	
	 
	if(GPModel == "rrBLUP (rrBLUP)"){ 
	 
	 pred <- mixed.solve(trainPheno,Z=trainGeno_Imp,SE=FALSE,return.Hinv =FALSE) 
	 Mean <- as.numeric(pred$beta)
	 Effects <- pred$u
     PredictedValues <- Mean + (trainGeno_Imp %*% Effects)
     SortedPredictedValues <- sort.int(PredictedValues,decreasing=TRUE,index.return=TRUE)
		
	 Test_PredictedValues <-  Mean + (testGeno_Imp %*% Effects)
	  
	 Test_SortedPredictedValues <- sort.int(Test_PredictedValues,decreasing=TRUE,index.return=TRUE) 
	 Test_StrainID <- rownames(TestData_Table_Num_Filt)
    
	 }
	 
	 
	 if(GPModel == "rrBLUP (bWGR)"){
	 
		 pred <- emRR(trainPheno,trainGeno_Imp) 
		 Mean <- as.numeric(pred$mu)
		 Effects <- pred$b
		 
		 
		 PredictedValues <- Mean + (trainGeno_Imp %*% Effects)
		 SortedPredictedValues <- sort.int(PredictedValues,decreasing=TRUE,index.return=TRUE)
		 
	   
		
		 Test_PredictedValues <-  Mean + (testGeno_Imp %*% Effects)
		
		
		 Test_SortedPredictedValues <- sort.int(Test_PredictedValues,decreasing=TRUE,index.return=TRUE) 
		 Test_StrainID <- rownames(TestData_Table_Num_Filt)
    
	 }
	 
	 
	  if(GPModel == "BayesB (bWGR)"){ 
	 
		 pred <- emBB(trainPheno,trainGeno_Imp) 
		 Mean <- as.numeric(pred$mu)
		 Effects <- pred$b
		 
		 
		 PredictedValues <- Mean + (trainGeno_Imp %*% Effects)
		 SortedPredictedValues <- sort.int(PredictedValues,decreasing=TRUE,index.return=TRUE)
		 Test_PredictedValues <-  Mean + (testGeno_Imp %*% Effects)
	     
		 
		 Test_SortedPredictedValues <- sort.int(Test_PredictedValues,decreasing=TRUE,index.return=TRUE) 
		 Test_StrainID <- rownames(TestData_Table_Num_Filt)
      }
	  
	  if(GPModel == "BayesLASSO (bWGR)"){ 
	 
		 pred <- emBL(trainPheno,trainGeno_Imp) 
		 Mean <- as.numeric(pred$mu)
		 Effects <- pred$b
		 	 
		 PredictedValues <- Mean + (trainGeno_Imp %*% Effects)
		 SortedPredictedValues <- sort.int(PredictedValues,decreasing=TRUE,index.return=TRUE)
			 		
		 Test_PredictedValues <-  Mean + (testGeno_Imp %*% Effects)
	     Test_SortedPredictedValues <- sort.int(Test_PredictedValues,decreasing=TRUE,index.return=TRUE) 
		 Test_StrainID <- rownames(TestData_Table_Num_Filt)
      }
	  
### 
	# pred.kb <- kin.blup(as.data.frame(Data),Geno,Pheno,GAUSS=FALSE,K=A,covariate=NULL,PEV=TRUE,n.core=1,theta.seq=NULL)
		 
### Upper bound of Reliability
    # if(length(testNAIndices)>0){
       # trainGeno_Imp2 <- apply(trainGeno_Imp[,-testNAIndices],2,function(x) x+1)  
	# }
	# if(length(testNAIndices)==0){
	    # trainGeno_Imp2 <- apply(trainGeno_Imp,2,function(x) x+1)  
	# }
    cleanData <- cleanREP(trainPheno,trainGeno_Imp)
    M <-  cleanData[[2]]
    M.Pdt <- t(M)%*% solve(M %*% t(M) + diag(nrow(M))) %*% M
      
    getU <- function(M.Pdt,v){
	   v.hat <- M.Pdt %*% v
	   U <- (t(v.hat)%*% v.hat)/ (t(v) %*% v)
	   return(U)
    }
	
	# if(length(testNAIndices)>0){
      # U <- apply(testGeno_Imp[,-testNAIndices],1,function(x) getU(M.Pdt,x)) 
	# }
	
	  U <- apply(testGeno_Imp,1,function(x) getU(M.Pdt,x)) 
	
	
	Test_SortedIndices <- Test_SortedPredictedValues[[2]]
	Sorted_Test_StrainID <- Test_StrainID[Test_SortedIndices]
	U_Sorted <- U[(Test_SortedIndices)]
	
	outputDF <- cbind.data.frame(Sorted_Test_StrainID ,round(Test_SortedPredictedValues[[1]],digits=2),round(U_Sorted,digits=5))
	colnames(outputDF) <- c("LineID",paste("Predicted Value for ",trait,sep=""),"Upper Bound of Reliability")
	
	
   return(outputDF)
	
 }



### Step 2 : Get predicted genetic values usin kin.blup 

 getRankedPredictedValues_Old <- function(Data_Table_Num_Filt_List,nTraits,trait,GPModel,fixedX=NULL,optTS=NULL){ 
    
     if(!is.null(fixedX) & fixedX !="NULL"){ 
	   GPModel <- "rrBLUP (rrBLUP)"
	   Fixed.X <- fixedX[[1]]
	   Test.X <- fixedX[[2]]
	   
	 }
	   
	 TrainData_Table_Num_Filt <- Data_Table_Num_Filt_List[[1]]
	 TestData_Table_Num_Filt <- Data_Table_Num_Filt_List[[2]]
	 
	
	 TestGenoTable <- apply(TestData_Table_Num_Filt[,-1],2,as.numeric)
	 initCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[1]
	 finalCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[length(grep("ss",colnames(TrainData_Table_Num_Filt)))]
	 
	
	 if(is.null(optTS)){
	    
		 trainPheno0 <- as.numeric(as.character(TrainData_Table_Num_Filt[,trait]))
		 geno_012 <- apply(TrainData_Table_Num_Filt[,c(initCol:finalCol)],2,as.numeric)
		 trainGeno <- apply(geno_012,2,function(x) x-1)
		 Geno <- as.character(TrainData_Table_Num_Filt[,1])
		 rownames(trainGeno) <- Geno
	 }
	 
	 if(!is.null(optTS)){
	     strainID <- as.character(TrainData_Table_Num_Filt[,1])
		 trainSetID <- as.character(as.vector(optTS))
	     trainIndices <- which(strainID %in% trainSetID)
		 trainPheno0 <- as.numeric(as.character(TrainData_Table_Num_Filt[trainIndices,trait]))
		 geno_012 <- apply(TrainData_Table_Num_Filt[trainIndices,c(initCol:finalCol)],2,as.numeric)
		 trainGeno <- apply(geno_012,2,function(x) x-1)
		 Geno <- as.character(TrainData_Table_Num_Filt[trainIndices,1])
		 rownames(trainGeno) <- Geno
	 } 
	 
	### Check if the markers are missing in > 99% of the lines 
	 
	    allNAMarkers <- apply(trainGeno,2,function(x) if(length(which(is.na(x)))==nrow(trainGeno)){1}else{0})
        allNAMarkerIndices <- which(allNAMarkers!=0)
		if(length(allNAMarkerIndices)>=1){
		 trainGeno0 <- trainGeno[,-allNAMarkerIndices]
		}else{ trainGeno0 <- trainGeno}
	 
	 
		 
	 
	 if(anyNA(trainGeno0)){	 
		trainGeno_Imp0 <- snpQC(trainGeno0,impute=TRUE,remove=FALSE)
	 }else{trainGeno_Imp0 <- trainGeno0}
	 
	 
	  if(anyNA(TestGenoTable)){ 
	    testGeno_Imp0 <- snpQC(TestGenoTable,impute=TRUE,remove=FALSE)
		testGeno_Imp <- apply(testGeno_Imp0,2,function(x) as.numeric(x-1))
		
		testNA <- apply(testGeno_Imp,2,function(x) length(which(is.na(x))))
		testNAIndices <-(which(unlist(testNA) !=0))
		if(length(testNAIndices)<1){
		   testNAIndices <- NULL
		}
	 }else{testGeno_Imp <- apply(TestGenoTable,2,function(x) as.numeric(x-1)) 
	    testNAIndices <- NULL
	 }
	 
	

 ### Remove lines with missing pheno	 
	  
	if(anyNA(trainPheno0)){
	   ph_NA_Indices <- which(is.na(trainPheno0))
	   trainPheno <- trainPheno0[-ph_NA_Indices] 
	   trainGeno_Imp <- trainGeno_Imp0[-ph_NA_Indices,]
	   Geno <- as.character(TrainData_Table_Num_Filt[-ph_NA_Indices,1])
	   if(!is.null(fixedX)  & fixedX !="NULL" ){
	     Fixed.X.Mod <- Fixed.X[-ph_NA_Indices,]
	   }
	   
	 }
	 if(!anyNA(trainPheno0)){
	  
	   trainPheno <- trainPheno0
	   trainGeno_Imp <- trainGeno_Imp0
	   Geno <- as.character(TrainData_Table_Num_Filt[,1])
	   if(!is.null(fixedX)  & fixedX !="NULL"){
	     Fixed.X.Mod <- Fixed.X
	   }
	  
	 } 
	 
####### Set the same set of markers for both train and test sets with the same order 
     ##Check with sorted markers and check with test set 
	  trainssIDs <- colnames(trainGeno_Imp)
	  testssIDs <- colnames(testGeno_Imp) 
	  testGeno_Imp_Ord <- testGeno_Imp[, match(trainssIDs,testssIDs)]
	  testGeno_Imp <- testGeno_Imp_Ord
	 
	  
## Kinship Matrix
	 # A <- A.mat(trainGeno_Imp)	
	 # colnames(A) <- Geno
	 # rownames(A) <- Geno

## Prepare Data Table for GP 
	 Data <- cbind.data.frame(Geno,trainPheno)
	 colnames(Data) <- c("Geno","Pheno")
	 Geno <- "Geno"
	 Pheno <- "Pheno"
	
#### Impute trainGeno and train using mixed.solve
	
	
	 
	if(GPModel == "rrBLUP (rrBLUP)"){ 
	  
	
	 if(!is.null(fixedX) & fixedX !="NULL"){
	   pred <- mixed.solve(trainPheno,Z=trainGeno_Imp,X=Fixed.X.Mod,SE=FALSE,return.Hinv =FALSE) 
	   Mean <- Fixed.X.Mod %*% pred$beta
	 }
	 if(is.null(fixedX) | fixedX =="NULL"){
	     pred <- mixed.solve(trainPheno,Z=trainGeno_Imp,SE=FALSE,return.Hinv =FALSE) 
	     Mean <- as.numeric(pred$beta)
	 }
 	  Effects <- pred$u
   
    while(anyNA(testGeno_Imp)){
      testGeno_Imp_Mod <- testGeno_Imp
      trainGeno_Imp_Mod <- trainGeno_Imp
      Effects_Mod <- Effects
      testNA <- apply(testGeno_Imp_Mod,2,function(x) length(which(is.na(x))))
      testNAIndices <-(which(unlist(testNA) !=0))
      testGeno_Imp <-testGeno_Imp_Mod[,-testNAIndices]
      Effects <- Effects_Mod[-testNAIndices]
      trainGeno_Imp <- trainGeno_Imp_Mod[,-testNAIndices]
    }
 	  PredictedValues <- Mean + (trainGeno_Imp %*% Effects)
 	  SortedPredictedValues <- sort.int(PredictedValues,decreasing=TRUE,index.return=TRUE)
 	  
   
	   if(!is.null(fixedX) & fixedX !="NULL"){
	        Mean.tst <- Test.X %*% pred$beta
		  }
		  if(is.null(fixedX) | fixedX =="NULL" ){
		    Mean.tst <- as.numeric(pred$beta)
		  }
     
    
		 		  
	   Test_PredictedValues <-  Mean.tst + (testGeno_Imp %*% Effects)
	 
	   Test_SortedPredictedValues <- sort.int(Test_PredictedValues,decreasing=TRUE,index.return=TRUE) 
	   Test_StrainID <- rownames(TestData_Table_Num_Filt)
    
	 }
	 
	 
	 if(GPModel == "rrBLUP (bWGR)"){
	 
		 pred <- emRR(trainPheno,trainGeno_Imp) 
		 Mean <- as.numeric(pred$mu)
		 Effects <- pred$b
		 
		 while(anyNA(testGeno_Imp)){
		   testGeno_Imp_Mod <- testGeno_Imp
		   trainGeno_Imp_Mod <- trainGeno_Imp
		   Effects_Mod <- Effects
		   testNA <- apply(testGeno_Imp_Mod,2,function(x) length(which(is.na(x))))
		   testNAIndices <-(which(unlist(testNA) !=0))
		   testGeno_Imp <-testGeno_Imp_Mod[,-testNAIndices]
		   Effects <- Effects_Mod[-testNAIndices]
		   trainGeno_Imp <- trainGeno_Imp_Mod[,-testNAIndices]
		 }
		 
		 PredictedValues <- Mean + (trainGeno_Imp %*% Effects)
		 SortedPredictedValues <- sort.int(PredictedValues,decreasing=TRUE,index.return=TRUE)
		 Test_PredictedValues <-  Mean + (testGeno_Imp %*% Effects)
		 Test_SortedPredictedValues <- sort.int(Test_PredictedValues,decreasing=TRUE,index.return=TRUE) 
		 Test_StrainID <- rownames(TestData_Table_Num_Filt)
    
	 }
	 
	 
	  if(GPModel == "BayesB (bWGR)"){ 
	 
		 pred <- emBB(trainPheno,trainGeno_Imp) 
		 Mean <- as.numeric(pred$mu)
		 Effects <- pred$b
		 
		 while(anyNA(testGeno_Imp)){
		   testGeno_Imp_Mod <- testGeno_Imp
		   trainGeno_Imp_Mod <- trainGeno_Imp
		   Effects_Mod <- Effects
		   testNA <- apply(testGeno_Imp_Mod,2,function(x) length(which(is.na(x))))
		   testNAIndices <-(which(unlist(testNA) !=0))
		   testGeno_Imp <-testGeno_Imp_Mod[,-testNAIndices]
		   Effects <- Effects_Mod[-testNAIndices]
		   trainGeno_Imp <- trainGeno_Imp_Mod[,-testNAIndices]
		 }
		 
		 
		 PredictedValues <- Mean + (trainGeno_Imp %*% Effects)
		 SortedPredictedValues <- sort.int(PredictedValues,decreasing=TRUE,index.return=TRUE)
		 
		 Test_PredictedValues <-  Mean + (testGeno_Imp %*% Effects)
		 Test_SortedPredictedValues <- sort.int(Test_PredictedValues,decreasing=TRUE,index.return=TRUE) 
		 Test_StrainID <- rownames(TestData_Table_Num_Filt)
    }
	  
	  if(GPModel == "BayesLASSO (bWGR)"){ 
	 
		 pred <- emBL(trainPheno,trainGeno_Imp) 
		 Mean <- as.numeric(pred$mu)
		 Effects <- pred$b
		 
		 while(anyNA(testGeno_Imp)){
		   testGeno_Imp_Mod <- testGeno_Imp
		   trainGeno_Imp_Mod <- trainGeno_Imp
		   Effects_Mod <- Effects
		   testNA <- apply(testGeno_Imp_Mod,2,function(x) length(which(is.na(x))))
		   testNAIndices <-(which(unlist(testNA) !=0))
		   testGeno_Imp <-testGeno_Imp_Mod[,-testNAIndices]
		   Effects <- Effects_Mod[-testNAIndices]
		   trainGeno_Imp <- trainGeno_Imp_Mod[,-testNAIndices]
		 }
		 
		 	 
		 PredictedValues <- Mean + (trainGeno_Imp %*% Effects)
		 SortedPredictedValues <- sort.int(PredictedValues,decreasing=TRUE,index.return=TRUE)
	   Test_PredictedValues <-  Mean + (testGeno_Imp %*% Effects)
	   Test_SortedPredictedValues <- sort.int(Test_PredictedValues,decreasing=TRUE,index.return=TRUE) 
	   Test_StrainID <- rownames(TestData_Table_Num_Filt)
    }
	  
### 
	# pred.kb <- kin.blup(as.data.frame(Data),Geno,Pheno,GAUSS=FALSE,K=A,covariate=NULL,PEV=TRUE,n.core=1,theta.seq=NULL)
		 
### Upper bound of Reliability
    # if(length(testNAIndices)>0){
       # trainGeno_Imp2 <- apply(trainGeno_Imp[,-testNAIndices],2,function(x) x+1)  
	# }
	# if(length(testNAIndices)==0){ }
	 
	#print(anyNA(trainGeno_Imp2))
	#print(anyNA(trainPheno))
	#write.table(trainPheno,"trainPhenoCRep.csv")
	#write.table(trainGeno_Imp2,"trainGenoTab.txt",sep="\t",quote=FALSE,row.names=FALSE)
   	trainGeno_Imp2 <- apply(trainGeno_Imp,2,function(x) x+1) 
	cleanData <- cleanREPV2(trainPheno,trainGeno_Imp2)
    M <-  cleanData[[2]]
    M.Pdt <- t(M)%*% solve(M %*% t(M) + diag(nrow(M))) %*% M
      
    getU <- function(M.Pdt,v){
	   v.hat <- M.Pdt %*% v
	   U <- (t(v.hat)%*% v.hat)/ (t(v) %*% v)
	   return(U)
    }
	
	# if(length(testNAIndices)>0){
      # U <- apply(testGeno_Imp[,-testNAIndices],1,function(x) getU(M.Pdt,x)) 
	# }
	# if(length(testNAIndices)==0){ }
	  
	U <- apply(testGeno_Imp,1,function(x) getU(M.Pdt,x)) 
	
	
	Test_SortedIndices <- Test_SortedPredictedValues[[2]]
	Sorted_Test_StrainID <- Test_StrainID[Test_SortedIndices]
	U_Sorted <- U[(Test_SortedIndices)]
	
	outputDF <- cbind.data.frame(Sorted_Test_StrainID ,round(Test_SortedPredictedValues[[1]],digits=2),round(U_Sorted,digits=5))
	colnames(outputDF) <- c("LineID",paste("Predicted Value for ",trait,sep=""),"Upper Bound of Reliability")
	
	
   return(outputDF)
	
 }
 
 
	
### 


 getRankedPredictedValues <- function(Data_Table_Num_Filt_List,nTraits,trait,GPModel,fixedX=NULL,fixedData=NULL,optTS=NULL){ 
    
     if(!is.null(fixedX) & fixedX != "NULL" & fixedData !="NULL"){ 
	   GPModel <- "rrBLUP (rrBLUP)"
	   Fixed.X <- fixedData[[1]]
	   Test.X <- fixedData[[2]]
	 }
	   
	 TrainData_Table_Num_Filt <- Data_Table_Num_Filt_List[[1]]
	 TestData_Table_Num_Filt <- Data_Table_Num_Filt_List[[2]]
	 
	
## TrainData Table Processing 
	 
	  initCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[1]
	  finalCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[length(grep("ss",colnames(TrainData_Table_Num_Filt)))]
	  	
	  if(is.null(optTS)){
	    
		 trainPheno0 <- as.numeric(as.character(TrainData_Table_Num_Filt[,trait]))
		 geno_012 <- apply(TrainData_Table_Num_Filt[,c(initCol:finalCol)],2,as.numeric)
		 trainGeno <- apply(geno_012,2,function(x) x-1)
		 Geno <- as.character(TrainData_Table_Num_Filt[,1])
		 rownames(trainGeno) <- Geno
	  }
	 
	  if(!is.null(optTS)){
	     strainID <- as.character(TrainData_Table_Num_Filt[,1])
		 StrainID <- as.character(TrainData_Table_Num_Filt[,ncol(TrainData_Table_Num_Filt)])
		 trainSetID <- as.character(as.vector(optTS))
	     trainIndices <- which(StrainID %in% trainSetID)
		 trainPheno0 <- as.numeric(as.character(TrainData_Table_Num_Filt[trainIndices,trait]))
		 geno_012 <- apply(TrainData_Table_Num_Filt[trainIndices,c(initCol:finalCol)],2,as.numeric)
		 trainGeno <- apply(geno_012,2,function(x) x-1)
		 Geno <- as.character(TrainData_Table_Num_Filt[trainIndices,1])
		 rownames(trainGeno) <- Geno
	  } 
	 
### Check if the markers are missing in > 99% of the lines 
	 
	  allNAMarkers <- apply(trainGeno,2,function(x) if(length(which(is.na(x)))==nrow(trainGeno)){1}else{0})
     
	  allNAMarkerIndices <- which(allNAMarkers!=0)
	  
	  if(length(allNAMarkerIndices)>=1){
		 trainGeno0 <- trainGeno[,-allNAMarkerIndices]
	  }else{ trainGeno0 <- trainGeno}
	 
	  if(anyNA(trainGeno0)){	 
		 trainGeno_Imp0 <- snpQC(trainGeno0,impute=TRUE,remove=FALSE)
	  }else{trainGeno_Imp0 <- trainGeno0}


### Remove lines with missing pheno	 
	  
	if(anyNA(trainPheno0)){
	   ph_NA_Indices <- which(is.na(trainPheno0))
	   trainPheno <- trainPheno0[-ph_NA_Indices] 
	   trainGeno_Imp <- trainGeno_Imp0[-ph_NA_Indices,]
	  # Geno <- as.character(TrainData_Table_Num_Filt[-ph_NA_Indices,1])
	   Geno <- as.character(rownames(trainGeno_Imp))
	   if(!is.null(fixedX)  & fixedX !="NULL" & fixedData != "NULL" ){
	     Fixed.X.Mod <- Fixed.X[-ph_NA_Indices,]
	   }
	 }
	 if(!anyNA(trainPheno0)){
	  
	   trainPheno <- trainPheno0
	   trainGeno_Imp <- trainGeno_Imp0
	  # Geno <- as.character(TrainData_Table_Num_Filt[,1])
	   Geno <- as.character(rownames(trainGeno_Imp))
	   if(!is.null(fixedX)  & fixedX !="NULL" & fixedData != "NULL"){
	     Fixed.X.Mod <- Fixed.X
	   }
	 }
	 
	 trainssIDs <- colnames(trainGeno_Imp)
	 
####### Set the same set of markers for both train and test sets with the same order 

#### Test Geno Table
	
   	 if(!is.null(TestData_Table_Num_Filt)){
	   TestGenoTable <- apply(TestData_Table_Num_Filt[,-1],2,as.numeric)
	 }else{TestGenoTable <- NULL}
	
	 if(!is.null(TestGenoTable)){
	 
		 if(anyNA(TestGenoTable)){ 
			testGeno_Imp0 <- snpQC(TestGenoTable,impute=TRUE,remove=FALSE)
			testGeno_Imp <- apply(testGeno_Imp0,2,function(x) as.numeric(x-1))
			
			testNA <- apply(testGeno_Imp,2,function(x) length(which(is.na(x))))
			testNAIndices <-(which(unlist(testNA) !=0))
			if(length(testNAIndices)<1){
			   testNAIndices <- NULL
			}
		 }else{testGeno_Imp <- apply(TestGenoTable,2,function(x) as.numeric(x-1)) 
			testNAIndices <- NULL
		 }
	 
	  ##Check with sorted markers and check with test set 
		  
	  testssIDs <- colnames(testGeno_Imp) 
	  testGeno_Imp_Ord <- testGeno_Imp[, match(trainssIDs,testssIDs)]
	  testGeno_Imp <- testGeno_Imp_Ord
	 
	 }else if(is.null(TestGenoTable)){testGeno_Imp <- NULL}
      


	  
## Kinship Matrix
	 # A <- A.mat(trainGeno_Imp)	
	 # colnames(A) <- Geno
	 # rownames(A) <- Geno

## Prepare Data Table for GP 
	 # Data <- cbind.data.frame(Geno,trainPheno)
	 # colnames(Data) <- c("Geno","Pheno")
	 # Geno <- "Geno"
	 # Pheno <- "Pheno"
	
#### Impute trainGeno and train using mixed.solve
		 
	if(GPModel == "rrBLUP (rrBLUP)"){ 
	  	
	 if(!is.null(fixedX) & fixedX !="NULL" & fixedData != "NULL"){
	   pred <- mixed.solve(trainPheno,Z=trainGeno_Imp,X=Fixed.X.Mod,SE=FALSE,return.Hinv =FALSE) 
	   Mean <- Fixed.X.Mod %*% pred$beta
	 }
	 if(is.null(fixedX) | fixedX =="NULL" | fixedData == "NULL"){
	     pred <- mixed.solve(trainPheno,Z=trainGeno_Imp,SE=FALSE,return.Hinv =FALSE) 
	     Mean <- as.numeric(pred$beta)
	 }
	 
 	 Effects <- pred$u

	
 	 PredictedValues <- Mean + (trainGeno_Imp %*% Effects)
 	 SortedPredictedValues <- sort.int(PredictedValues,decreasing=TRUE,index.return=TRUE)
 	  
   
	 if(!is.null(fixedX) & fixedX !="NULL" & fixedData != "NULL" ){
	        Mean.tst <- Test.X %*% pred$beta
	 }
	 if(is.null(fixedX) | fixedX =="NULL" | fixedData == "NULL" ){
		    Mean.tst <- as.numeric(pred$beta)
	  }
     
	 if(!is.null(testGeno_Imp)){
	   
	   while(anyNA(testGeno_Imp)){
		  testGeno_Imp_Mod <- testGeno_Imp
		  trainGeno_Imp_Mod <- trainGeno_Imp
		  Effects_Mod <- Effects
		  testNA <- apply(testGeno_Imp_Mod,2,function(x) length(which(is.na(x))))
		  testNAIndices <-(which(unlist(testNA) !=0))
		  testGeno_Imp <-testGeno_Imp_Mod[,-testNAIndices]
		  Effects <- Effects_Mod[-testNAIndices]
		  trainGeno_Imp <- trainGeno_Imp_Mod[,-testNAIndices]
       }
   		 		  
	   Test_PredictedValues <-  Mean.tst + (testGeno_Imp %*% Effects)
	   Test_SortedPredictedValues <- sort.int(Test_PredictedValues,decreasing=TRUE,index.return=TRUE) 
	   Test_StrainID <- rownames(TestData_Table_Num_Filt)
    
	  }
	 }
	 
	 
	if(GPModel == "rrBLUP (bWGR)"){
	 
		 pred <- emRR(trainPheno,trainGeno_Imp) 
		 Mean <- as.numeric(pred$mu)
		 Effects <- pred$b
			 
		 PredictedValues <- Mean + (trainGeno_Imp %*% Effects)
		 SortedPredictedValues <- sort.int(PredictedValues,decreasing=TRUE,index.return=TRUE)
		
		if(!is.null(testGeno_Imp)){
			 while(anyNA(testGeno_Imp)){
			   testGeno_Imp_Mod <- testGeno_Imp
			   trainGeno_Imp_Mod <- trainGeno_Imp
			   Effects_Mod <- Effects
			   testNA <- apply(testGeno_Imp_Mod,2,function(x) length(which(is.na(x))))
			   testNAIndices <-(which(unlist(testNA) !=0))
			   testGeno_Imp <-testGeno_Imp_Mod[,-testNAIndices]
			   Effects <- Effects_Mod[-testNAIndices]
			   trainGeno_Imp <- trainGeno_Imp_Mod[,-testNAIndices]
			 }

			 Test_PredictedValues <-  Mean + (testGeno_Imp %*% Effects)
			 Test_SortedPredictedValues <- sort.int(Test_PredictedValues,decreasing=TRUE,index.return=TRUE) 
			 Test_StrainID <- rownames(TestData_Table_Num_Filt)
		
		}
	  }
	  
    if(GPModel == "BayesB (bWGR)"){ 
	 
		 pred <- emBB(trainPheno,trainGeno_Imp) 
		 Mean <- as.numeric(pred$mu)
		 Effects <- pred$b
		 
		 PredictedValues <- Mean + (trainGeno_Imp %*% Effects)
		 SortedPredictedValues <- sort.int(PredictedValues,decreasing=TRUE,index.return=TRUE)
		 
		 
		if(!is.null(testGeno_Imp)){
		 
			 while(anyNA(testGeno_Imp)){
			   testGeno_Imp_Mod <- testGeno_Imp
			   trainGeno_Imp_Mod <- trainGeno_Imp
			   Effects_Mod <- Effects
			   testNA <- apply(testGeno_Imp_Mod,2,function(x) length(which(is.na(x))))
			   testNAIndices <-(which(unlist(testNA) !=0))
			   testGeno_Imp <-testGeno_Imp_Mod[,-testNAIndices]
			   Effects <- Effects_Mod[-testNAIndices]
			   trainGeno_Imp <- trainGeno_Imp_Mod[,-testNAIndices]
			 }
			 
			 Test_PredictedValues <-  Mean + (testGeno_Imp %*% Effects)
			 Test_SortedPredictedValues <- sort.int(Test_PredictedValues,decreasing=TRUE,index.return=TRUE) 
			 Test_StrainID <- rownames(TestData_Table_Num_Filt)
		 
		}
     }
	  
    if(GPModel == "BayesLASSO (bWGR)"){ 
	 
		 pred <- emBL(trainPheno,trainGeno_Imp) 
		 Mean <- as.numeric(pred$mu)
		 Effects <- pred$b
		 PredictedValues <- Mean + (trainGeno_Imp %*% Effects)
		 SortedPredictedValues <- sort.int(PredictedValues,decreasing=TRUE,index.return=TRUE)
		 
		 
		 if(!is.null(testGeno_Imp)){
		 
			 while(anyNA(testGeno_Imp)){
			   testGeno_Imp_Mod <- testGeno_Imp
			   trainGeno_Imp_Mod <- trainGeno_Imp
			   Effects_Mod <- Effects
			   testNA <- apply(testGeno_Imp_Mod,2,function(x) length(which(is.na(x))))
			   testNAIndices <- (which(unlist(testNA) !=0))
			   testGeno_Imp <- testGeno_Imp_Mod[,-testNAIndices]
			   Effects <- Effects_Mod[-testNAIndices]
			   trainGeno_Imp <- trainGeno_Imp_Mod[,-testNAIndices]
			 }
			 
			 Test_PredictedValues <-  Mean + (testGeno_Imp %*% Effects)
			 Test_SortedPredictedValues <- sort.int(Test_PredictedValues,decreasing=TRUE,index.return=TRUE) 
			 Test_StrainID <- rownames(TestData_Table_Num_Filt)
		 }
    }

### Train Output Table
	
	Train_StrainID <- rownames(trainGeno_Imp)
	Train_SortedStrainID <- Train_StrainID[SortedPredictedValues[[2]]]
	Train_SortedPredValues <- SortedPredictedValues[[1]]
	TrainOutputDF <- cbind.data.frame(Train_SortedStrainID,Train_SortedPredValues)
	colnames(TrainOutputDF) <- c("LineID",paste("Predicted Value for ",trait,sep=""))


### Upper bound of Reliability
   
	# trainGeno_Imp2 <- apply(trainGeno_Imp,2,function(x) as.numeric(x)+1)
	# rownames(trainGeno_Imp2) <- rownames(trainGeno_Imp)
	# print(dim(trainGeno_Imp2))
	# print(length(trainPheno))
   	
# function to remove repeated genotypes

 
 cleanREPV2 <- function(y,gen,fam=NULL,thr=0.95){ 

  if(is.vector(y)) y=matrix(y,ncol=1)
  if(is.null(fam)) fam = rep(1,nrow(y))
    
  ibs = function(gen){
  f1 = function(x,gen) apply(gen,1,function(y,x) mean(y==x,na.rm = T),x=x)
  f2 = apply(gen,1,f1,gen=gen)
  return(f2)}  
  
  GG = function(gen, r = 1) {
    a1 = (gen - 1)
    a1[a1 == -1] = 0
    A1 = (tcrossprod(a1))
    a2 = -(gen - 1)
    a2[a2 == -1] = 0
    A2 = (tcrossprod(a2))
    d = round(exp(-abs(gen - 1)))
    D = tcrossprod(d)
    G = A1 + A2 + D
    G = (G/ncol(gen))^r
    return(G)
  }
  cat("solving identity matrix\n")
  G = GG(gen)
  
  rownames(G) = 1:nrow(G)
  
  lt = G*lower.tri(G) # lower triang
  r = 1* lt>thr # logical matrix: repetitions
  
  # starting point of new data
  #rownames(gen) = 1:nrow(gen)
  Ny=y;  Nfam=fam;  Ngen=gen 
  NGen <- gen
  # summary
  cs = colSums(r) # how many times id will be repeated
  while(any(cs>0)){
  
    i = which(cs>0)[1]
    cat("indiviual",rownames(gen)[i],"had",cs[i],'duplicate(s)\n')
    w = which(r[,i])
    if(ncol(y)>1){y[i,] = colMeans(y[c(i,w),],na.rm=T)
    }else{y[i] = mean(y[c(i,w)],na.rm=T)}
    if(ncol(y)>1){Ny=Ny[-w,] ;rownames(Ny) <- rownames(Ny)[-w]}else{Ny=Ny[-w];names(Ny) <- names(Ny)[-w]}
    Nfam=Nfam[-w]
    Ngen=NGen[-w,]
	rownames(Ngen) <- rownames(NGen)[-w]
	NGen <- Ngen
    r = r[-w,]
    cs = colSums(r)
  }
  return(list(y=Ny,gen=Ngen,fam=Nfam))
}


	cleanData <- cleanREPV2(trainPheno,apply(trainGeno_Imp,2,function(x) x+1))
	
	M <-  cleanData[[2]]
    M.Pdt <- t(M)%*% solve(M %*% t(M) + diag(nrow(M))) %*% M
      
    getU <- function(M.Pdt,v){
	   v.hat <- M.Pdt %*% v
	   U <- (t(v.hat)%*% v.hat)/ (t(v) %*% v)
	   return(U)
    }

### 
	
	if(!is.null(testGeno_Imp)){
		  
		U <- apply(testGeno_Imp,1,function(x) getU(M.Pdt,x)) 
			
		Test_SortedIndices <- Test_SortedPredictedValues[[2]]
		Sorted_Test_StrainID <- Test_StrainID[Test_SortedIndices]
		U_Sorted <- U[(Test_SortedIndices)]
			
		TrgtoutputDF <- cbind.data.frame(Sorted_Test_StrainID ,round(Test_SortedPredictedValues[[1]],digits=2),round(U_Sorted,digits=5))
		colnames(TrgtoutputDF) <- c("LineID",paste("Predicted Value for ",trait,sep=""),"Upper Bound of Reliability")
		outputDF_List <- list(TrainOutputDF,TrgtoutputDF)
	}else if(is.null(testGeno_Imp)){
	
	    TrgtoutputDF <- "Target set has not been defined. Select training set to view from the side panel." 
		outputDF_List <- list(TrainOutputDF,TrgtoutputDF)
	}
   
      
    return(outputDF_List)
 }
 
 
	
####  predictionData(),nTraits(),unlist(Trait()),GPModelMT(),optTS()

 # Data_Table_Num_Filt_List <- predictionData()
 # nTraits <- nTraits()
 # trait <- unlist(Trait())
 # GPModelMT <- GPModelMT()


getRankedPredictedValuesMT <- function(Data_Table_Num_Filt_List,nTraits,trait,GPModelMT,optTS=NULL){ 
   
	 TrainData_Table_Num_Filt <- Data_Table_Num_Filt_List[[1]]
	 TestData_Table_Num_Filt <- Data_Table_Num_Filt_List[[2]]
	 	
### Train data processing	
		
	 set.seed(125)
	 strainID <- as.character(TrainData_Table_Num_Filt[,1])
		
	 trainSetID <- as.character(as.vector(strainID))
	 optTS <- cbind(trainSetID,c(1:length(trainSetID)))
	 
	 initCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[1]
	 finalCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[length(grep("ss",colnames(TrainData_Table_Num_Filt)))]
	 
	
	 if(is.null(optTS)){
	
		 trainPheno0 <- TrainData_Table_Num_Filt[,trait]
		 geno_012 <- apply(TrainData_Table_Num_Filt[,c(initCol:finalCol)],2,as.numeric)
		 trainGeno <- apply(geno_012,2,function(x) x-1)
		 Geno <- as.character(TrainData_Table_Num_Filt[,1])
	 }else if(!is.null(optTS)){
	     
	     strainID <- as.character(TrainData_Table_Num_Filt[,1])
		 trainSetID <- as.character(as.vector(optTS[,1]))
	     trainIndices <- which(strainID %in% trainSetID)
		 trainPheno0 <- TrainData_Table_Num_Filt[trainIndices,trait]
		 geno_012 <- apply(TrainData_Table_Num_Filt[trainIndices,c(initCol:finalCol)],2,as.numeric)
		 trainGeno <- apply(geno_012,2,function(x) x-1)
		 Geno <- as.character(TrainData_Table_Num_Filt[trainIndices,1])
	 }
	  
	
### Check if the markers are missing in > 99% of the lines 
	 
	 allNAMarkers <- apply(trainGeno,2,function(x) if(length(which(is.na(x)))==nrow(trainGeno)){1}else{0})
     allNAMarkerIndices <- which(allNAMarkers!=0)
	  
	 if(length(allNAMarkerIndices)>=1){
		trainGeno0 <- trainGeno[,-allNAMarkerIndices]
	 }else{trainGeno0 <- trainGeno}
	 	 
	 
	 if(anyNA(trainGeno0)){	 
		trainGeno_Imp0 <- snpQC(trainGeno0,impute=TRUE,remove=FALSE)
	 }else{trainGeno_Imp0 <- trainGeno0}
	 
	 	 
 ### Remove lines with missing pheno	 
	  
	 if(anyNA(trainPheno0)){
	   ph_NA_Indices_Tab <- apply(trainPheno0,2,function(x) which(is.na(x)))
	   ph_NA_Indices <- unique(c(unlist(ph_NA_Indices_Tab)))
	   trainPheno <- trainPheno0[-ph_NA_Indices,]
	   trainGeno_Imp <- trainGeno_Imp0[-ph_NA_Indices,]
	   Geno <- as.character(TrainData_Table_Num_Filt[-ph_NA_Indices,1])
	 }else if(!anyNA(trainPheno0)){
	  
	   trainPheno <- trainPheno0
	   trainGeno_Imp <- trainGeno_Imp0
	   Geno <- as.character(TrainData_Table_Num_Filt[,1])
	 }
	 
####### Set the same set of markers for both train and test sets in the same order 
##Check with sorted markers and check with test set 
	  trainssIDs <- colnames(trainGeno_Imp)
	 

#### Test geno table  
	if(!is.null(TestData_Table_Num_Filt)){
	 TestGenoTable <- apply(TestData_Table_Num_Filt[,-1],2,as.numeric)
	 rownames(TestGenoTable) <- TestData_Table_Num_Filt[,1]
	 
	 if(anyNA(TestGenoTable)){ 
	    testGeno_Imp0 <- snpQC(TestGenoTable,impute=TRUE,remove=FALSE)
		testGeno_Imp <- apply(testGeno_Imp0,2,function(x) as.numeric(x-1))
		
		testNA <- apply(testGeno_Imp,2,function(x) length(which(is.na(x))))
		testNAIndices <-(which(unlist(testNA) !=0))
		if(length(testNAIndices)<1){
		   testNAIndices <- NULL
		}
	 }else{
	    TestGenoTable <- apply(TestData_Table_Num_Filt[,-1],2,as.numeric)
	    rownames(TestGenoTable) <- TestData_Table_Num_Filt[,1]
	    testGeno_Imp <- apply(TestGenoTable,2,function(x) as.numeric(x-1)) 
	    testNAIndices <- NULL
	 }

### Make sure trainGenoImp and testGenoImp have the same markers in matching order and ensure no NA in testGeno_Imp
	 
  	  testssIDs <- colnames(testGeno_Imp) 
	  mtchInd <- match(trainssIDs,testssIDs)
	  matchInd <- mtchInd[which(!is.na(mtchInd))]
	  testGeno_Imp_Ord <- testGeno_Imp[,matchInd]
	  testGeno_Imp <- testGeno_Imp_Ord

    }else{testGeno_Imp <- NULL}
	
## Kinship Matrix 
    	 
	 A <- A.mat(trainGeno_Imp)	
	 colnames(A) <- Geno
	 rownames(A) <- Geno

	 Y <- trainPheno

    if(!is.null(testGeno_Imp)){
	
	
	### Make sure trainGenoImp and testGenoImp have the same markers in matching order and ensure no NA in X 
	 testssIDs <- colnames(testGeno_Imp) 
	 trainssIDs <- colnames(trainGeno_Imp) 
	 mtchInd2 <- match(testssIDs,trainssIDs)
	 matchInd2 <- mtchInd2[which(!is.na(mtchInd2))]
	 trainGeno_Imp_Ord <- trainGeno_Imp[,matchInd]
	 trainGeno_Imp <- trainGeno_Imp_Ord
	
	 X <- rbind(trainGeno_Imp,testGeno_Imp)
	 #rownames(X) <- c(rownames(trainGeno_Imp),rownames(TestGenoTable))
	 n <- nrow(X)
	 p <- ncol(X)
	 
	 nTst <- nrow(testGeno_Imp)
	 Ytst <- matrix(rep(NA,nTst*ncol(Y)),nrow=nTst,ncol=ncol(Y))
	 colnames(Ytst) <- colnames(Y)
	 yNA <- as.matrix(rbind(Y,Ytst))
	 yNA_DF <- as.data.frame(yNA)
	 #yNA_DF$id <- as.factor(paste(c(Geno,rownames(testGeno_Imp)),"_",yNA_DF[,1],sep=""))
	 
	}else if(is.null(testGeno_Imp)){
	 X <- trainGeno_Imp
	 n <- nrow(X)
	 p <- ncol(X)
	 yNA <- as.matrix(Y)
	 yNA_DF <- as.data.frame(yNA)
	 #yNA_DF$id <- as.factor(paste(Geno,"_",yNA_DF[,1],sep=""))	 
	}
	 
	if(GPModelMT == "BRR (BGLR)"){ 
				  
			ETA <- list(list(X=X,model="BRR"))
			fm3 <- Multitrait(y=yNA,ETA=ETA,nIter=1000,burnIn=500)
	}else if(GPModelMT == "RKHS (BGLR)"){ 
	        A.Tot <- A.mat(X)
			ETA <- list(list(K=A.Tot,model="RKHS"))
			fm3 <- Multitrait(y=yNA,ETA=ETA,nIter=1000,burnIn=500)
	}else if(GPModelMT == "Spike-Slab (BGLR)"){ 
				  
			ETA <- list(list(X=X,model="SpikeSlab"))
			fm3 <- Multitrait(y=yNA,ETA=ETA,nIter=1000,burnIn=500)
	 }else if(GPModelMT == "GBLUP (SOMMER)"){ 
	         
			A.Tot <- A.mat(X)
		    rownames(A.Tot) <- yNA_DF$id 
			colnames(A.Tot) <- yNA_DF$id 
			fm3 <- mmer(as.formula(paste("cbind(",paste(trait,collapse=","),")~1",sep="")),
            random=~vs(id,Gu=A.Tot),
            rcov=~units,data=yNA_DF,verbose = TRUE)
	 }
	

### Upper bound of Reliability
 
 cleanREPV2 <- function(y,gen,fam=NULL,thr=0.95){ 

  if(is.vector(y)) y=matrix(y,ncol=1)
  if(is.null(fam)) fam = rep(1,nrow(y))
    
  ibs = function(gen){
  f1 = function(x,gen) apply(gen,1,function(y,x) mean(y==x,na.rm = T),x=x)
  f2 = apply(gen,1,f1,gen=gen)
  return(f2)}  
  
  GG = function(gen, r = 1) {
    a1 = (gen - 1)
    a1[a1 == -1] = 0
    A1 = (tcrossprod(a1))
    a2 = -(gen - 1)
    a2[a2 == -1] = 0
    A2 = (tcrossprod(a2))
    d = round(exp(-abs(gen - 1)))
    D = tcrossprod(d)
    G = A1 + A2 + D
    G = (G/ncol(gen))^r
    return(G)
  }
  cat("solving identity matrix\n")
  G = GG(gen)
  
  rownames(G) = 1:nrow(G)
  
  lt = G*lower.tri(G) # lower triang
  r = 1* lt>thr # logical matrix: repetitions
  
  # starting point of new data
  #rownames(gen) = 1:nrow(gen)
  Ny=y;  Nfam=fam;  Ngen=gen 
  NGen <- gen
  # summary
  cs = colSums(r) # how many times id will be repeated
  while(any(cs>0)){
  
    i = which(cs>0)[1]
    cat("indiviual",rownames(gen)[i],"had",cs[i],'duplicate(s)\n')
    w = which(r[,i])
    if(ncol(y)>1){y[i,] = colMeans(y[c(i,w),],na.rm=T)
    }else{y[i] = mean(y[c(i,w)],na.rm=T)}
    if(ncol(y)>1){Ny=Ny[-w,] ;rownames(Ny) <- rownames(Ny)[-w]}else{Ny=Ny[-w];names(Ny) <- names(Ny)[-w]}
    Nfam=Nfam[-w]
    Ngen=NGen[-w,]
	rownames(Ngen) <- rownames(NGen)[-w]
	NGen <- Ngen
    r = r[-w,]
    cs = colSums(r)
  }
  return(list(y=Ny,gen=Ngen,fam=Nfam))
}


    cleanData <- cleanREPV2(trainPheno[,1],apply(trainGeno_Imp,2,function(x) x+1))
    M <-  cleanData[[2]]
    M.Pdt <- t(M)%*% solve(M %*% t(M) + diag(nrow(M))) %*% M
      
    getU <- function(M.Pdt,v){
	   v.hat <- M.Pdt %*% v
	   U <- (t(v.hat)%*% v.hat)/ (t(v) %*% v)
	   return(U)
    }
	
	
	trnInd <- c(1:length(trainSetID))
	Train_PredictedValues <- fm3$ETAHat[trnInd,]
    Train_SortedPredictedValues <- sort.int(Train_PredictedValues[,1],decreasing=TRUE,index.return=TRUE) 
	Train_StrainID <- rownames(yNA_DF)	 

   # U <- apply(trainGeno_Imp,1,function(x) getU(M.Pdt,x))

### Sort Output
	
	Train_SortedIndices <- Train_SortedPredictedValues[[2]]
	Sorted_Train_StrainID <- Train_StrainID[Train_SortedIndices]
	
	#U_Sorted <- U[(Train_SortedIndices)]
	
	Train_SortedPredValuesTab <- apply(Train_PredictedValues[Train_SortedIndices,],2,function(x) round(x,digits=2))
		
## Output DF
		
	TrainOutputDF <- cbind.data.frame(Sorted_Train_StrainID,Train_SortedPredValuesTab)
	colnames(TrainOutputDF) <- c("LineID",colnames(Train_SortedPredValuesTab))
	
	if(!is.null(testGeno_Imp)){
	
	  ### grep tstIDs and trainIDs
		tst <- c((length(trainSetID)+1):nrow(X))
		
		if(GPModelMT != "GBLUP (SOMMER)"){ 
		  Test_PredictedValues <- fm3$ETAHat[tst,]
		}else if(GPModelMT == "GBLUP (SOMMER)"){  
		  UMat <- do.call(cbind,lapply(fm3$U$`u:id`,function(x) x))
		  Test_PredictedValues <- c()
		  for(nT in 1:length(trait)){
			Test_PredictedValues <- cbind.data.frame(Test_PredictedValues,(UMat[,nT]+fm3$Beta[nT,3])[tst])
		  }
		}
	 
	   Test_SortedPredictedValues <- sort.int(Test_PredictedValues[,1],decreasing=TRUE,index.return=TRUE) 
	   Test_StrainID <- rownames(TestData_Table_Num_Filt)	 

    
	   U <- apply(testGeno_Imp,1,function(x) getU(M.Pdt,x)) 

### Sort Output
	
		Test_SortedIndices <- Test_SortedPredictedValues[[2]]
		Sorted_Test_StrainID <- Test_StrainID[Test_SortedIndices]
		U_Sorted <- U[(Test_SortedIndices)]
		Test_SortedPredValuesTab <- apply(Test_PredictedValues[Test_SortedIndices,],2,function(x) round(x,digits=2))
		
		### Output DF
		
		TargetOutputDF <- cbind.data.frame(Sorted_Test_StrainID ,Test_SortedPredValuesTab,round(U_Sorted,digits=5))
		colnames(TargetOutputDF) <- c("LineID",paste("Predicted Values for ",colnames(Test_SortedPredValuesTab),sep=""),"Upper Bound of Reliability")
 
        outputDF_List <- list(TrainOutputDF,TargetOutputDF)

       }else{ 
	   
	     TargetOutputDF <- "Target set not defined. Select training set to view from side panel."
	     outputDF_List <- list(TrainOutputDF,TargetOutputDF)

	   }
	   
	 return(outputDF_List)
	
 }
 
 ### 
 
 
 
 getLibStats <- function(buildLib){
    
    nInd <- nrow(buildLib)/2
    nMarkers <- ncol(buildLib[,-1]) 
    out <- paste("Uploaded haplotype library contains ",nInd," individuals and ",nMarkers," markers",sep="")
    return(out)
  }
  
  ##


  
	
  getemCVR <- function(Data_Table_Num_Filt_List,trait,nTraits,k,nIter){
  
     TrainData_Table_Num_Filt <- Data_Table_Num_Filt_List[[1]]
	 initCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[1]
	 finalCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[length(grep("ss",colnames(TrainData_Table_Num_Filt)))]
	 
	 pheno0 <- as.numeric(as.character(TrainData_Table_Num_Filt[,trait]))
	 
	  
	 geno_012 <- apply(TrainData_Table_Num_Filt[,c(initCol:finalCol)],2,as.numeric)
	 geno <- apply(geno_012,2,function(x) x-1)
	 Geno <- rownames(TrainData_Table_Num_Filt)
  
     if(anyNA(geno)){	 
		geno_Imp0 <- snpQC(geno,impute=TRUE,remove=FALSE)
	 }else{geno_Imp0 <- geno}
	 
	 if(anyNA(pheno0)){ 
	  ph_NA_Indices  <- which(is.na(pheno0))
	  pheno <- pheno0[-ph_NA_Indices] 
	  geno_Imp <- geno_Imp0[-ph_NA_Indices,] 
     } 
     if(!anyNA(pheno0)){ 
	   pheno <- pheno0
	   geno_Imp <- geno_Imp0
     }
	 
     emCVR <- emCV(pheno,geno_Imp,k,nIter)
  
     return(emCVR)
  }
  
################################# 
 

# Data_Table_Num_Filt_List <- predictionData()
# trait<- unlist(Trait())
# nTraits <- nTraits()
# k<- k()
# nIter <- nIter()
  
 
# getMTCVR <- function(Data_Table_Num_Filt_List,trait,nTraits,k,nIter){
  
     # TrainData_Table_Num_Filt <- Data_Table_Num_Filt_List[[1]]
	
	 # pheno_wNA <- apply(TrainData_Table_Num_Filt[,trait],2,function(x)  as.numeric(as.character(x)))
	 # genoInd <- grep("ss",colnames(TrainData_Table_Num_Filt))
	 # geno_012 <- apply(TrainData_Table_Num_Filt[,genoInd],2,as.numeric)
	 # geno_wNA <- apply(geno_012,2,function(x) x-1)
	 # Geno_wNA <- rownames(TrainData_Table_Num_Filt)
	 
	 # NAIndices <- unlist(apply(pheno_wNA,2,function(x)which(is.na(x))))
     # if(length(NAIndices) >0){
		 # pheno <- pheno_wNA[-NAIndices,]
		 # geno <- geno_wNA[-NAIndices,]
		 # Geno <- Geno_wNA[-NAIndices]
	 # }else if(length(NAIndices)==0){ 
	     # pheno <- pheno_wNA
		 # geno <- geno_wNA
		 # Geno <- Geno_wNA
	 # }
	 # if(anyNA(geno)){	 
		# geno_Imp <- snpQC(geno,impute=TRUE,remove=FALSE,MAF=0.02)
	 # }else{geno_Imp <- geno}

     # n <- nrow(geno_Imp)
# ##############################################################
	 
	 # # nTr <- round(n*((k-1)/k),digits=0) 
	 # # trainIndices <- sample(c(1:n),nTr)
	 # # testIndices <- setdiff(c(1:n),trainIndices)
	  
	 # # trPheno <- pheno[trainIndices,]
	 # # trGeno <- geno_Imp[trainIndices,]
	 # # testPheno <- pheno[testIndices,]
	 # # testGeno <- geno_Imp[testIndices,]
	 
	 # # trGenoNames <- Geno[trainIndices]
	 # # tstGenoNames <- Geno[testIndices]
	 
# ############################################################

  # GPModelMT_List <- list("BRR (BGLR)","RKHS (BGLR)","Spike-Slab (BGLR)") #,"GBLUP (SOMMER)")
  # PA_Out_GP <- list()
  
  

  # for(nGP in 1:length(GPModelMT_List)){ 
    
	# GPModelMT <- GPModelMT_List[[nGP]]
	
	# PA_List <- list()
	
	# for(nrep in 1:nIter){
     # nK <- floor(n/k)
	 # k_List <- list()
	 # set.seed(125+nrep) 
	 # tot <- c(1:n)
	 # Test_Pred <- list()
	 # Y_Tst <- list() 
     # for(i in 1:k){
	   # k_List[[i]] <- sample(tot,nK)
	   # tot <- setdiff(tot,k_List[[i]]) 
	 # }
	 # trIndices_List <- list()
	 # tstIndices_List <- list()
     # for(i in 1:k){ 
	   # trIndices_List[[i]] <- unlist(k_List[-i])
	   # tstIndices_List[[i]] <- k_List[[i]]
	 # }	  
	 # PA <- list()
	 
	# for(i in 1:k){
	 # trainIndices <-  trIndices_List[[i]]
	 # testIndices <- tstIndices_List[[i]]
	# #########################################################
	 # Y <- pheno
	 # yNA <- pheno
	 # nTst <- length(testIndices)
	 # yNA[testIndices,] <- matrix(rep(NA,nTst*ncol(yNA)),nrow=nTst,ncol=ncol(yNA))
	 
# ## Kinship Matrix 
     # rownames(geno_Imp) <- Geno
	 # rownames(Y) <- Geno
	 # rownames(yNA) <- Geno
	
	 # X <- geno_Imp
	 # rownames(X) <- rownames(geno_Imp)
	 # n <- nrow(X)
	 # p <- ncol(X)
	 
	 # yNA_DF <- as.data.frame(yNA)
	 # yNA_DF$id <- as.factor(rownames(X))
	 
	 # if(GPModelMT == "BRR (BGLR)"){
				  
			# ETA <- list(list(X=X,model="BRR"))
			# fm3 <- BGLR::Multitrait(y=yNA,ETA=ETA,nIter=1000,burnIn=500)
	 # }
	
	 # if(GPModelMT == "RKHS (BGLR)"){ 
	        # A.Tot <- rrBLUP::A.mat(X)
			# ETA <- list(list(K=A.Tot,model="RKHS"))
			# fm3 <- BGLR::Multitrait(y=yNA,ETA=ETA,nIter=1000,burnIn=500)
	 # }
	 # if(GPModelMT == "Spike-Slab (BGLR)"){ 
				  
			# ETA <- list(list(X=X,model="SpikeSlab"))
			# fm3 <- BGLR::Multitrait(y=yNA,ETA=ETA,nIter=1000,burnIn=500)
	 # }	
	 # if(GPModelMT == "GBLUP (SOMMER)"){ 
	         
			# A.Tot <- A.mat(X)
			# rownames(A.Tot) <- rownames(X) 
			# colnames(A.Tot) <- rownames(X)
			# fm3 <- sommer::mmer(as.formula(paste("cbind(",paste(trait,collapse=","),")~1",sep="")),
            # random=~vs(id,Gu=A.Tot),
            # rcov=~units,
            # data=yNA_DF,verbose = TRUE)
	 # }
	 
	 # tst <- testIndices
	
	 # if(GPModelMT != "GBLUP (SOMMER)"){ 
	  # Test_PredictedValues <- fm3$ETAHat[tst,]
	 # }
	 
	 # if(GPModelMT == "GBLUP (SOMMER)"){  
	  # UMat <- do.call(cbind,lapply(fm3$U$`u:id`,function(x) x))
	  # Test_PredictedValues <- c()
	  # for(nT in 1:length(trait)){
	    # Test_PredictedValues <- cbind(Test_PredictedValues,(UMat[,nT]+fm3$Beta[nT,3])[tst])
		
	  # }
	 # }
	 	 
	 # # PA[[i]] <- diag(cor(Test_PredictedValues,Y[tst,]))
	 
	  # Test_Pred[[i]] <- Test_PredictedValues
	  # Y_Tst[[i]] <- Y[tst,]
	 
	# }
	
	# Test_Pred_Tab <- do.call(rbind,lapply(Test_Pred,function(x) x))
	# Y_Tst_Tab <- do.call(rbind,lapply(Y_Tst,function(x) x))
	
	# PA <- diag(cor(Test_Pred_Tab,Y_Tst_Tab))
	  
	# #PA_List[[nrep]] <- do.call(rbind,lapply(PA,function(x) x))
	 
	 
	 # PA_List[[nrep]] <- PA
	  
	# }
	
	# PA_Out_GP[[nGP]] <- apply(do.call(rbind,lapply(PA_List,function(x)x)),2,mean)
	
  # }
	
	# PA_Out1 <-  apply(do.call(rbind,lapply(PA_Out_GP,function(x) x)),2,function(x) round(x,digits=2))
	# PA_Out2 <- cbind(unlist(GPModelMT_List),PA_Out1)
	
	# #PA_Out <- rbind(c("GPModel",colnames(PA_Out1)),PA_Out2)
	# PA_Out <- PA_Out2
	# colnames(PA_Out) <- c("GPModel",colnames(PA_Out1))
	
	# return(PA_Out)
   
 # }
 

# ## REvised version
# Data_Table_Num_Filt_List <- predictionData()
# trait <- Trait() 
# nTraits <- nTraits() 
# k <- kMT()
# nIter <- nIterMT()
# CVMet <- mtCVMet() 


getMTCVR <- function(Data_Table_Num_Filt_List, trait, nTraits, k, nIter, CVMet) {

  Train <- Data_Table_Num_Filt_List[[1]]

  # --- data extraction ---
  PH <- as.matrix( apply(Train[, trait, drop = FALSE], 2, function(x) as.numeric(as.character(x))) )
  if (is.null(rownames(Train))) stop("Row names (genotype IDs) are required.")
  ids <- rownames(Train)

  # select marker cols 
  genoInd <- grep("^ss", colnames(Train))
  if (length(genoInd) == 0) stop("No marker columns found with pattern '^ss\\d+$'.")
  Xraw <- as.matrix( apply(Train[, genoInd, drop = FALSE], 2, as.numeric) )
  Xraw <- Xraw - 1  # map  0/1/2 -> -1,0,1 (assumes your coding)

  # remove any rows with NA in any target trait
  keep <- stats::complete.cases(PH)
  PH   <- PH[keep, , drop = FALSE]
  Xraw <- Xraw[keep, , drop = FALSE]
  ids  <- ids[keep]

  n <- nrow(Xraw)
  if (n < k) stop("k-fold CV requires n >= k.")

  # global imputation (NOTE: for strict CV, move this inside each fold using only train stats)
  if (anyNA(Xraw)) {
    Ximp <- snpQC(Xraw, impute = TRUE, remove = FALSE, MAF = 0.02)
  } else {
    Ximp <- Xraw
  }
  rownames(Ximp) <- ids
  rownames(PH)   <- ids

  # precompute kernels where applicable
  A_tot <- rrBLUP::A.mat(Ximp)

  # CV fold generator (balanced; uses all samples)
  make_folds <- function(n, k, seed) {
    set.seed(seed)
    idx <- sample.int(n)
    split(idx, rep_len(1:k, n))
  }

  # prediction extractor
  get_yhat <- function(fm) {
    if (!is.null(fm$yHat)) return(fm$yHat)
    if (!is.null(fm$YHat)) return(fm$YHat)
    if (!is.null(fm$ETAHat)) return(fm$ETAHat)
    # last resort: sum ETA + mu
    if (!is.null(fm$ETA) && !is.null(fm$mu)) {
      # try to assemble fitted values
      parts <- lapply(fm$ETA, function(e) if (!is.null(e$u)) e$u else if (!is.null(e$b)) Ximp %*% e$b else 0)
      fit <- Reduce(`+`, parts)
      fit <- sweep(fit, 2, fm$mu, `+`)
      return(fit)
    }
    stop("Could not find predictions (yHat/YHat/ETAHat) in BGLR Multitrait fit.")
  }

  # correlation helper that works for 1 or many traits
  colPA <- function(pred, obs) {
    if (is.null(dim(pred))) return(stats::cor(pred, obs, use = "pairwise.complete.obs"))
    diag(stats::cor(pred, obs, use = "pairwise.complete.obs"))
  }

  GPModelMT_List <- c("BRR (BGLR)", "RKHS (BGLR)", "Spike-Slab (BGLR)")
  out_models <- vector("list", length(GPModelMT_List))

  for (m in seq_along(GPModelMT_List)) {
    model_name <- GPModelMT_List[m]
    rep_list <- vector("list", nIter)

    for (r in seq_len(nIter)) {
      folds <- make_folds(n, k, seed = 125 + r)

      # storage per fold
      pred_all <- list()
      obs_all  <- list()

      if (CVMet == "CV1") {
        for (i in seq_along(folds)) {
          tst <- folds[[i]]
          yNA <- PH
          yNA[tst, ] <- NA

          ETA <-
            if (model_name == "BRR (BGLR)")      list(list(X = Ximp, model = "BRR")) else
            if (model_name == "RKHS (BGLR)")     list(list(K = A_tot, model = "RKHS")) else
            if (model_name == "Spike-Slab (BGLR)") list(list(X = Ximp, model = "SpikeSlab")) else NULL

          fm <- BGLR::Multitrait(y = yNA, ETA = ETA, nIter = 1000, burnIn = 500, verbose = FALSE)
          yhat <- get_yhat(fm)

          pred_all[[i]] <- yhat[tst, , drop = FALSE]
          obs_all[[i]]  <- PH[tst, ,  drop = FALSE]
        }

        pred_tab <- do.call(rbind, pred_all)
        obs_tab  <- do.call(rbind,  obs_all)
        rep_list[[r]] <- colPA(pred_tab, obs_tab)

      } else if (CVMet == "CV2") {
        # evaluate each trait by considering that trait as focal trait 
		# and masking ONLY that trait in the test set
        pa_vec <- numeric(nTraits)
        for (t in seq_len(nTraits)) {
          pred_t <- list()
          obs_t  <- list()
          for (i in seq_along(folds)) {
            tst <- folds[[i]]
            yNA <- PH
            yNA[tst, t] <- NA
            ETA <-
              if (model_name == "BRR (BGLR)")      list(list(X = Ximp, model = "BRR")) else
              if (model_name == "RKHS (BGLR)")     list(list(K = A_tot, model = "RKHS")) else
              if (model_name == "Spike-Slab (BGLR)") list(list(X = Ximp, model = "SpikeSlab")) else NULL
ls()

            fm <- BGLR::Multitrait(y = yNA, ETA = ETA, nIter = 1000, burnIn = 500, verbose = FALSE)
            yhat <- get_yhat(fm)
            pred_t[[i]] <- yhat[tst, t]
            obs_t[[i]]  <- PH[tst, t]
          }
          pred_vec <- unlist(pred_t, use.names = FALSE)
          obs_vec  <- unlist(obs_t,  use.names = FALSE)
          pa_vec[t] <- stats::cor(pred_vec, obs_vec, use = "pairwise.complete.obs")
        }
        rep_list[[r]] <- pa_vec

      } else {
        stop("CVMet must be 'CV1' or 'CV2'.")
      }
    } # end replicates

    # average across replicates
    M <- do.call(rbind, rep_list)
    out_models[[m]] <- colMeans(M, na.rm = TRUE)
  }

  OUT <- do.call(rbind, out_models)
  colnames(OUT) <- colnames(PH)
  OUT <- round(OUT, 2)
  data.frame(GPModel = GPModelMT_List, OUT, row.names = NULL, check.names = FALSE)
}


####

summarize_MT_Fits <- function(){ 

 safe_metrics <- function(pred, obs) {
    ok <- is.finite(pred) & is.finite(obs); n <- sum(ok)
    if (!n) return(list(cor = NA_real_, rmse = NA_real_, n_test = 0L))
    list(cor = if (n > 1) stats::cor(pred[ok], obs[ok]) else NA_real_,
         rmse = sqrt(mean((pred[ok] - obs[ok])^2)),
         n_obs = n)
  }
  
 met  <- safe_metrics(pred_dat, obs_dat)

           metrics_all <- list(); 
		   metrics_all[[length(metrics_all)+1L]] <-
			data.frame(replicate = irep, model = m,
					   cor = met$cor, rmse = met$rmse, n_test = met$n_test,
					   stringsAsFactors = FALSE)
 met_data_list <- list()
 
 # for(m in names(item$models)){ 
		 
		   # met_data <- do.call(rbind.data.frame,lapply(met_dat_list_nF, function(x) x[[m]]))
		   # met_data_list[[m]] <- met_data
		 		   
           # pred_dat <- met_data$pred
		   # obs_dat <- met_data$obs
		   
 
		   # Obs/Pred table — all columns must have the same #rows
		   # tab_core <- DT[ok_idx, IDCols, drop = FALSE]
		   # if (nrow(tab_core)) {
			 # tab <- cbind.data.frame(
			  # tab_core,
			  # Obs = obs,
			  # Pred = pred,
			  # model = rep(m, length(ok_idx)),
			  # replicate = rep(irep, length(ok_idx)),
			  # stringsAsFactors = FALSE
			 # )
			 # if (length(IDCols)) names(tab)[seq_along(IDCols)] <- IDColsMod
			 # fits_all[[length(fits_all)+1L]] <- tab
	# }
	
# --- accumulators ---
  var_all <- list(); fits_all <- list()

  nReps <- length(fit_obj$results)
  N     <- nrow(DT)
 
  for (irep in seq_len(nReps)){
    folds <- fit_obj$results[[irep]]$folds
    nFolds <- length(folds)
	met_dat_list_nF <- list()
	
    for (fold in seq_len(nFolds)) {
      item <- folds[[fold]]
      if (!length(item) || is.null(item$status) || item$status != "ok") next

      tst_idx <- as.integer(item$tst_idx)
      # clamp to valid DT rows
      tst_idx <- tst_idx[is.finite(tst_idx) & tst_idx >= 1L & tst_idx <= N]
      if (!length(tst_idx)) next
	  
	  met_dat_list <- list()
	}

    met_data_list <- list()
    for(m in names(item$models)){ 
		 
		   met_data <- do.call(rbind.data.frame,lapply(met_dat_list_nF, function(x) x[[m]]))
		   met_data_list[[m]] <- met_data
		 		   
           pred_dat <- met_data$pred
		   obs_dat <- met_data$obs
		   met  <- safe_metrics(pred_dat, obs_dat)

		   metrics_all[[length(metrics_all)+1L]] <-
			data.frame(replicate = irep, model = m,
					   cor = met$cor, rmse = met$rmse, n_test = met$n_test,
					   stringsAsFactors = FALSE)
 
		   # Obs/Pred table — all columns must have the same #rows
		   tab_core <- DT[ok_idx, IDCols, drop = FALSE]
		   if (nrow(tab_core)) {
			 tab <- cbind.data.frame(
			  tab_core,
			  Obs = obs,
			  Pred = pred,
			  model = rep(m, length(ok_idx)),
			  replicate = rep(irep, length(ok_idx)),
			  stringsAsFactors = FALSE
			 )
			 if (length(IDCols)) names(tab)[seq_along(IDCols)] <- IDColsMod
			 fits_all[[length(fits_all)+1L]] <- tab
		   }
	}
	
   }

  metrics_long <- if (length(metrics_all)) do.call(rbind, metrics_all) else data.frame()
 
  metrics_summary <- if (nrow(metrics_long)) {
    aggregate(cbind(cor, rmse) ~ model, data = metrics_long, function(x)
      c(mean = mean(x, na.rm = TRUE), sd = stats::sd(x, na.rm = TRUE), n = sum(is.finite(x))))
  } else data.frame()

 
# safe builder for metrics_summary from aggregate(cbind(cor, rmse) ~ model, ...)
  build_metrics_summary <- function(ms) {
   if (!nrow(ms)) return(data.frame())

   to_mat <- function(x) {
    if (is.matrix(x)) return(x)
    if (is.list(x))  return(do.call(rbind, x))
    # single named vector
    m <- matrix(as.numeric(x), nrow = 1)
    colnames(m) <- names(x)
    m
   }

  cor_mat  <- to_mat(ms$cor)
  rmse_mat <- to_mat(ms$rmse)

  # ensure expected colnames
  if (is.null(colnames(cor_mat)))  colnames(cor_mat)  <- c("mean","sd","n")[seq_len(ncol(cor_mat))]
  if (is.null(colnames(rmse_mat))) colnames(rmse_mat) <- c("mean","sd","n")[seq_len(ncol(rmse_mat))]

  data.frame(
    model      = ms$model,
    cor_mean   = cor_mat[,  "mean", drop = TRUE],
    cor_sd     = cor_mat[,  "sd",   drop = TRUE],
    cor_n      = cor_mat[,  "n",    drop = TRUE],
    rmse_mean  = rmse_mat[, "mean", drop = TRUE],
    rmse_sd    = rmse_mat[, "sd",   drop = TRUE],
    rmse_n     = rmse_mat[, "n",    drop = TRUE],
    row.names  = NULL
  )
}

# Build metrics summary
metrics_summary <- if (nrow(metrics_long)) {
  agg <- aggregate(cbind(cor, rmse) ~ model, data = metrics_long, function(x)
    c(mean = mean(x, na.rm = TRUE), sd = stats::sd(x, na.rm = TRUE), n = sum(is.finite(x))))
  build_metrics_summary(agg)
} else data.frame()


  list(
    metrics_long    = metrics_long,
    fits_long       = fits_long,
    metrics_summary = metrics_summary,
    cv              = fit_obj$cv
  )


}
 

# Data_Table_Num_Filt_List <- predictionData() 
# trait <-unlist(Trait()) 
# nTraits <- nTraits() 
# noCandidates <- noCandidates() 
# nTrainToSelect <- nTrainToSelect()
# GAParameters <- GAParams

# save(Data_Table_Num_Filt_List,trait,nTraits,noCandidates,nTrainToSelect,GAParameters,file="TestOptTS.RData")

 getOptimalTS <- function(Data_Table_Num_Filt_List,trait,nTraits,noCandidates,nTrainToSelect,GAParameters){
  
    TrainData_Table_Num_Filt <- Data_Table_Num_Filt_List[[1]]
	TestData_Table_Num_Filt <- Data_Table_Num_Filt_List[[2]]
	
	initCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[1]
	finalCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[length(grep("ss",colnames(TrainData_Table_Num_Filt)))]
	 
	initColTst <- grep("ss",colnames(TestData_Table_Num_Filt))[1]
	finalColTst <- grep("ss",colnames(TestData_Table_Num_Filt))[length(grep("ss",colnames(TestData_Table_Num_Filt)))]
	 
	
	trainPheno <- TrainData_Table_Num_Filt[,trait]
	trainGeno_012 <- apply(TrainData_Table_Num_Filt[,c(initCol:finalCol)],2,as.numeric)
	testGeno_012 <- apply(TestData_Table_Num_Filt[,c(initColTst:finalColTst)],2,as.numeric)
	
	
	
## Complete Genotypes table
	
	geno_012 <- rbind(trainGeno_012,testGeno_012)
    totGeno <-  apply(geno_012,2,function(x) x-1)
	rownames(totGeno) <- c(rownames(TrainData_Table_Num_Filt),rownames(TestData_Table_Num_Filt))
	if(length(trait)==1){
	 names(trainPheno) <- rownames(TrainData_Table_Num_Filt)
    }
	if(length(trait)>1){
	 rownames(trainPheno) <- rownames(TrainData_Table_Num_Filt)
    }
	
    totCandidates <-  rownames(totGeno)
	
    #Test <- testIds
	
	Test <- rownames(TestData_Table_Num_Filt)
	testIndices <- which(totCandidates %in% Test)
 
### Set1 with 99 PCs, 100 candidates , 100 test and 50 nTrain 
    set.seed(125)
	
## Reduce or keep candidate genotypic data 
    
    nTrain <- nrow(TrainData_Table_Num_Filt)
	
	 if(noCandidates!= nTrain){
	   trainSetIndices <-sample(c(1:nTrain),noCandidates)
	 }
	 if(noCandidates== nTrain){
	   trainSetIndices <- c(1:nTrain)
	 }
	
	G <- rbind(totGeno[trainSetIndices,],totGeno[testIndices,])
	rownames(G) <- c(rownames(totGeno)[trainSetIndices],rownames(totGeno)[testIndices])
	Candidates <- rownames(totGeno)[trainSetIndices]
	
	G_Imp <- snpQC(G,remove=FALSE,impute=TRUE)
	rownames(G_Imp) <- rownames(G)
    GenoSVD <- svd(G_Imp,nu=99,nv=99)
    PC99 <- G_Imp%*%GenoSVD$v
    rownames(PC99)<-rownames(G_Imp)
    Train_STPGA <- c()
	
    system.time({
	
	  if(length(GAParameters$errorstat)==1){
         Train_STPGA <- GenAlgForSubsetSelection(P=PC99,Candidates,Test,ntoselect=nTrainToSelect,InitPop=GAParameters$InitPop,
         npop=GAParameters$npop, nelite=GAParameters$nelite, mutprob=GAParameters$mutprob, mutintensity = GAParameters$mutintensity,
         niterations=GAParameters$niterations,minitbefstop=GAParameters$minitbefstop, tabu=GAParameters$tabu,
         tabumemsize = GAParameters$tabumemsize,plotiters=GAParameters$plotiters,errorstat=GAParameters$errorstat,
		 lambda=GAParameters$lambda, mc.cores=GAParameters$mc.cores)
		 
	   }
	   if(length(GAParameters$errorstat)>1){
         Train_STPGA <- GenAlgForSubsetSelectionMO(P=PC99,Candidates,Test,ntoselect=nTrainToSelect,InitPop=GAParameters$InitPop,
         npop=GAParameters$npop, nelite=GAParameters$nelite, mutprob=GAParameters$mutprob, mutintensity = GAParameters$mutintensity,
         niterations=GAParameters$niterations,minitbefstop=GAParameters$minitbefstop, tabu=GAParameters$tabu,
         tabumemsize = GAParameters$tabumemsize,plotiters=GAParameters$plotiters,errorstat=GAParameters$errorstat,
		 lambda=GAParameters$lambda, mc.cores=GAParameters$mc.cores)
		 
	   }
	  
    })
	
	Train_STPGA_Ids <- as.character(Train_STPGA$`Solution with rank 1`)
	Train_STPGA_Indices <-  which(Candidates %in% Train_STPGA_Ids)
    return(list(Train_STPGA,Train_STPGA_Ids,Train_STPGA_Indices))
 }
 
 
 getRandomTS <-  function(Data_Table_Num_Filt_List,trait,nTraits,noCandidates,nTrainToSelect){ 
 
    TrainData_Table_Num_Filt <- Data_Table_Num_Filt_List[[1]]
	TestData_Table_Num_Filt <- Data_Table_Num_Filt_List[[2]]
	
	trainPheno <- TrainData_Table_Num_Filt[,trait]
	if(length(trait)==1){
	 names(trainPheno) <- rownames(TrainData_Table_Num_Filt)
    }
	if(length(trait)>1){
	 rownames(trainPheno) <- rownames(TrainData_Table_Num_Filt)
    }
	
	initCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[1]
	finalCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[length(grep("ss",colnames(TrainData_Table_Num_Filt)))]
	 
	initColTst <- grep("ss",colnames(TestData_Table_Num_Filt))[1]
	finalColTst <- grep("ss",colnames(TestData_Table_Num_Filt))[length(grep("ss",colnames(TestData_Table_Num_Filt)))]
	
	trainGeno_012 <- apply(TrainData_Table_Num_Filt[,c(initCol:finalCol)],2,as.numeric)
	testGeno_012 <- apply(TestData_Table_Num_Filt[,c(initColTst:finalColTst)],2,as.numeric)
	
## Complete genotypic table of all candidates

    trainGeno <-  apply(trainGeno_012,2,function(x) x-1)
	rownames(trainGeno) <- rownames(TrainData_Table_Num_Filt)
	
	Test <- rownames(TestData_Table_Num_Filt)
	
### Set1 with 99 PCs, 100 candidates , 100 test and 50 nTrain 
   
	
## Reduce or keep Candidate Genotypic data 
    nTrain <- nrow(TrainData_Table_Num_Filt)
	set.seed(125)
	# trainSetIndices <- c(1:nTrain)
	
	if(noCandidates!= nTrain){
	  trainSetIndices <-sample(c(1:nTrain),noCandidates)
	}
	if(noCandidates== nTrain){
	 trainSetIndices <- c(1:nTrain)
	}
	
### Define candidate training set
	
    G_Train <- trainGeno[trainSetIndices,]
	Candidates<- rownames(trainGeno)[trainSetIndices]
		
## Impute G_Train 

	G_Train_Imp <- snpQC(G_Train,remove=FALSE,impute=TRUE)
	rownames(G_Train_Imp) <- rownames(G_Train)
	
	trainRandomIndices <- sample(c(1:nrow(G_Train_Imp)),nTrainToSelect) 
	Train_Random <- rownames(G_Train_Imp)[trainRandomIndices]
		
   return(list(Train_Random,trainRandomIndices))

  }
  
  
   
 getTSComparisons <- function(Data_Table_Num_Filt_List,Train_STPGA,Train_Random,trait,nTraits,testIds){ 
  
    TrainData_Table_Num_Filt <- Data_Table_Num_Filt_List[[1]]
	TestData_Table_Num_Filt <- Data_Table_Num_Filt_List[[2]]
	
	trainPheno <- TrainData_Table_Num_Filt[,trait]
	names(trainPheno) <- rownames(TrainData_Table_Num_Filt)
	
	initCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[1]
	finalCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[length(grep("ss",colnames(TrainData_Table_Num_Filt)))]
	 
	initColTst <- grep("ss",colnames(TestData_Table_Num_Filt))[1]
	finalColTst <- grep("ss",colnames(TestData_Table_Num_Filt))[length(grep("ss",colnames(TestData_Table_Num_Filt)))]
	 
   	
	trainGeno_012 <- apply(TrainData_Table_Num_Filt[,c(initCol:finalCol)],2,as.numeric)
	testGeno_012 <- apply(TestData_Table_Num_Filt[,c(initColTst:finalColTst)],2,as.numeric)
	
		
	trainGeno <-  apply(trainGeno_012,2,function(x) x-1)
	testGeno <- apply(testGeno_012,2,function(x) x-1)
	rownames(trainGeno) <- rownames(TrainData_Table_Num_Filt)

    ## TotGeno
	
	geno_012 <- rbind(trainGeno_012,testGeno_012)
    totGeno <-  apply(geno_012,2,function(x) x-1)
	rownames(totGeno) <- c(rownames(TrainData_Table_Num_Filt),rownames(TestData_Table_Num_Filt))
	
    Test <- testIds
    Candidates <- as.character(rownames(trainGeno))
 
   
   ## Train Set for STPGA and Random   
 
	
	  
	 train_STPGA_Ind <- which(Candidates %in% as.character(Train_STPGA[[1]]$`Solution with rank 1`))
	
	
	
     train_Random_Ind <- which(Candidates %in% as.character(Train_Random[[1]]))
     trainGeno_STPGA <- trainGeno[train_STPGA_Ind,]
	 trainGeno_Random <- trainGeno[train_Random_Ind,]
  
	 
	## Impute missing values 
	
	 trainGeno_STPGA_Imp <- snpQC(trainGeno_STPGA,remove=FALSE,impute=TRUE)
	 trainGeno_Random_Imp <- snpQC(trainGeno_Random,remove=FALSE,impute=TRUE)

     trainPheno_STPGA <- trainPheno[train_STPGA_Ind]
     trainPheno_Random <- trainPheno[train_Random_Ind]
             
     pred_STPGA <- emCV(trainPheno_STPGA,trainGeno_STPGA_Imp,5,5)
	 pred_Random <- emCV(trainPheno_Random,trainGeno_Random_Imp,5,5)
		
	 
	 PA_Table <- rbind(pred_STPGA[c("emRR","emBB","emBL")],pred_Random[c("emRR","emBB","emBL")])
 	 colnames(PA_Table) <- c("emRR","emBB","emBL")
	 rownames(PA_Table) <-  c("STPGA Training Set","Random Training Set")
	 
	 Train_STPGA <- list(trainPheno_STPGA,trainGeno_STPGA_Imp) 
	 Train_Random <- list(trainPheno_Random,trainGeno_Random_Imp)
	 return(PA_Table) 
  }
  
   
   
 getTSComparisonsMT <- function(Data_Table_Num_Filt_List,Train_STPGA,Train_Random,trait,nTraits,testIds){ 
  
    TrainData_Table_Num_Filt <- Data_Table_Num_Filt_List[[1]]
	TestData_Table_Num_Filt <- Data_Table_Num_Filt_List[[2]]
		
	
	initCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[1]
	finalCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[length(grep("ss",colnames(TrainData_Table_Num_Filt)))]
	 
	initColTst <- grep("ss",colnames(TestData_Table_Num_Filt))[1]
	finalColTst <- grep("ss",colnames(TestData_Table_Num_Filt))[length(grep("ss",colnames(TestData_Table_Num_Filt)))]
	 
	
	trainGeno_012 <- apply(TrainData_Table_Num_Filt[,c(initCol:finalCol)],2,as.numeric)
	testGeno_012 <- apply(TestData_Table_Num_Filt[,c(initColTst:finalColTst)],2,as.numeric)
		
	trainGeno <-  apply(trainGeno_012,2,function(x) x-1)
	testGeno <- apply(testGeno_012,2,function(x) x-1)
	rownames(trainGeno) <- rownames(TrainData_Table_Num_Filt)

   ## TotGeno
	
	geno_012 <- rbind(trainGeno_012,testGeno_012)
    totGeno <-  apply(geno_012,2,function(x) x-1)
	rownames(totGeno) <- c(rownames(TrainData_Table_Num_Filt),rownames(TestData_Table_Num_Filt))
	
    Test <- testIds
    Candidates <- as.character(rownames(trainGeno))
 
    ## Train Set for STPGA and Random   
 

	train_STPGA_Ind <- which(Candidates %in% as.character(Train_STPGA[[1]]$`Solution with rank 1`))
	
    train_Random_Ind <- which(Candidates %in% as.character(Train_Random[[1]]))
    trainGeno_STPGA <- trainGeno[train_STPGA_Ind,]
	trainGeno_Random <- trainGeno[train_Random_Ind,]
  
	 
	## Impute missing values 
	
	 trainGeno_STPGA_Imp <- snpQC(trainGeno_STPGA,remove=FALSE,impute=TRUE)
	 trainGeno_Random_Imp <- snpQC(trainGeno_Random,remove=FALSE,impute=TRUE)
	
	### ST Models

  STModels<- FALSE
  if(STModels==TRUE){	
	 
	 PA_TableComb <- c()
	 for(nT in 1:length(trait)){
	 
	  trainPheno <- TrainData_Table_Num_Filt[,trait[nT]]
	  names(trainPheno) <- rownames(TrainData_Table_Num_Filt)
   	
 	  trainPheno_STPGA <- trainPheno[train_STPGA_Ind]
      trainPheno_Random <- trainPheno[train_Random_Ind]
      NAIndices_STPGA <- which(is.na(trainPheno_STPGA))   
      NAIndices_Random<- which(is.na(trainPheno_Random))
	  if(length(NAIndices_STPGA) >= 1){
        pred_STPGA <- emCV(trainPheno_STPGA[-NAIndices_STPGA],trainGeno_STPGA_Imp[-NAIndices_STPGA,],5,5)
	  }
	  if(length(NAIndices_Random) >= 1){
	    pred_Random <- emCV(trainPheno_Random[-NAIndices_Random],trainGeno_Random_Imp[-NAIndices_Random,],5,5)
	  }
	  if(length(NAIndices_STPGA) <1){
        pred_STPGA <- emCV(trainPheno_STPGA,trainGeno_STPGA_Imp,5,5)
	  }
	  if(length(NAIndices_Random) < 1){
	   pred_Random <- emCV(trainPheno_Random,trainGeno_Random_Imp,5,5)
	  }
	  PA_Table <- rbind(rep(trait[nT],3),c("RR","BB","BL"),pred_STPGA[c("emRR","emBB","emBL")],pred_Random[c("emRR","emBB","emBL")])
 	  #colnames(PA_Table) <- c("emRR","emBB","emBL")
	  if(nT==1){
	   PA_Table2 <-  cbind(c("Trait","GPModel","STPGA","Random"),PA_Table)
	  }
	  if(nT>1){
	  
	    PA_Table2 <- PA_Table
	  }
	  
	  PA_TableComb <- cbind(PA_TableComb,PA_Table2)
	 } 
	  
	  PA_Out_Table <- PA_TableComb
    }  

  
	 
###MT Models 

  MTModels <- TRUE

  if(MTModels==TRUE){
	
	 TrainData_Table_Num_Filt <- Data_Table_Num_Filt_List[[1]]
	 trainPheno <- TrainData_Table_Num_Filt[,trait]
     rownames(trainPheno) <- rownames(TrainData_Table_Num_Filt)
   	
 	 	 
	 NAIndices <- unlist(apply(TrainData_Table_Num_Filt[,trait],2,function(x)which(is.na(x))))
   
    
	 trainPheno_STPGA <- trainPheno[train_STPGA_Ind,]
     trainPheno_Random <- trainPheno[train_Random_Ind,]
	 trainSet_Pheno <- list(trainPheno_STPGA,trainPheno_Random)
	 trainSet_Geno <-  list(trainGeno_STPGA_Imp,trainGeno_Random_Imp)
	 
	 PA_Out_List <- list()
	 
	 nIter <- 2
	 k<- 2
	 
     for(nTS in 1:2){ 	 
	
	  pheno_wNA<- trainSet_Pheno[[nTS]]
      geno_Imp_wNA <- trainSet_Geno[[nTS]]
	
	  
	  pheno <- pheno_wNA[-NAIndices,]
	  geno_Imp <- geno_Imp_wNA[-NAIndices,]
	    
	  Geno <- rownames(geno_Imp)
	  
	  rownames(geno_Imp) <- Geno
	  rownames(pheno) <- Geno
	  
	  
	  Y <- pheno
	  yNA <- as.matrix(pheno)
	  X <- geno_Imp
	  rownames(X) <- rownames(geno_Imp)
	  n <- nrow(X)
	  p <- ncol(X)
	  	 
		 
	  yNA_DF <- as.data.frame(yNA)
	  yNA_DF$id <- as.factor(rownames(X))
	  
	  PA_TableComb <- c()
	
##############################################################
	 
      GPModelMT_List <- list("BRR (BGLR)","RKHS (BGLR)","Spike-Slab (BGLR)") #,"GBLUP (SOMMER)")
      PA_Out_GP <- list()
  
      n <- nrow(trainPheno_STPGA)

      for(nGP in 1:length(GPModelMT_List)){ 
    
		GPModelMT <- GPModelMT_List[[nGP]]
		
		PA_List <- list()
		
		for(nrep in 2:nIter){
	 
		 nK <- floor(n/k)
		 k_List <- list()
		 set.seed(125+nrep) 
		 tot <- c(1:n)
		  for(i in 1:k){
			set.seed(125+nrep+k+5) 
		   k_List[[i]] <- sample(tot,nK)
		   tot <- setdiff(tot,k_List[[i]]) 
			
		  }

		  trIndices_List <- list()
		  tstIndices_List <- list()
		  for(i in 1:k){ 
		 
			  trIndices_List[[i]] <- unlist(k_List[-i])
			  tstIndices_List[[i]] <- k_List[[i]]
		  }	  
			 
		PA <- list()
		 
		for(i in 1:k){
		
		 trainIndices <-  trIndices_List[[i]]
		 testIndices <- tstIndices_List[[i]]
		 
		
	#########################################################
		
		 nTst <- length(testIndices)
		 
		 pheno[testIndices,] <- matrix(rep(NA,nTst*ncol(pheno)),nrow=nTst,ncol=ncol(pheno))
			 
	## Kinship Matrix 
	     
			
		 
		 if(GPModelMT == "BRR (BGLR)"){
					  
				ETA <- list(list(X=X,model="BRR"))
				fm3 <- Multitrait(y=yNA,ETA=ETA,nIter=1000,burnIn=500)
		 }
		
		 if(GPModelMT == "RKHS (BGLR)"){ 
				A.Tot <- A.mat(X)
				ETA <- list(list(K=A.Tot,model="RKHS"))
				fm3 <- Multitrait(y=yNA,ETA=ETA,nIter=1000,burnIn=500)
		 }
		 if(GPModelMT == "Spike-Slab (BGLR)"){ 
					  
				ETA <- list(list(X=X,model="SpikeSlab"))
				fm3 <- Multitrait(y=yNA,ETA=ETA,nIter=1000,burnIn=500)
		 }	
		 if(GPModelMT == "GBLUP (SOMMER)"){ 
				 
				A.Tot <- A.mat(X)
				rownames(A.Tot) <- rownames(X) 
				colnames(A.Tot) <- rownames(X)
				fm3 <- mmer(as.formula(paste("cbind(",paste(trait,collapse=","),")~1",sep="")),
				random=~vs(id,Gu=A.Tot),
				rcov=~units,
				data=yNA_DF,verbose = TRUE)
		 }
		 
		tst <- testIndices
	
		if(GPModelMT != "GBLUP (SOMMER)"){ 
		  Test_PredictedValues <- fm3$ETAHat[tst,]
		}
		if(GPModelMT == "GBLUP (SOMMER)"){  
		  UMat <- do.call(cbind,lapply(fm3$U$`u:id`,function(x) x))
		  Test_PredictedValues <- c()
		  for(nT in 1:length(trait)){
		 
		    Test_PredictedValues <- cbind(Test_PredictedValues,(UMat[,nT]+fm3$Beta[nT,3])[tst])
		  }
		}
	 	 
	    PA[[i]] <- diag(cor(Test_PredictedValues,Y[tst,]))
	 
	}
	  
	   PA_List[[nrep]] <- do.call(rbind,lapply(PA,function(x) x))
	  
	}
	PA_Out_GP[[nGP]] <- apply(do.call(rbind,lapply(PA_List,function(x)x)),2,function(x) mean(x,na.rm=TRUE))
	
  }
  
	PA_Out1 <-  apply(do.call(rbind,lapply(PA_Out_GP,function(x) x)),2,function(x) round(x,digits=2))
	
	
	PA_Out2 <- cbind(unlist(GPModelMT_List),PA_Out1)
	PA_Out <- rbind(c("GPModel",colnames(PA_Out1)),PA_Out2)
    PA_Out_List[[nTS]] <- PA_Out

  }
  
  STPGAOut <- cbind(rep("STPGA",nrow(PA_Out_List[[1]])),PA_Out_List[[1]])
  RandomOut <- cbind(rep("Random",nrow(PA_Out_List[[2]])),PA_Out_List[[2]])
  
  PA_Out_Table1 <- sapply(c(1:nrow(STPGAOut)),function(x) rbind(STPGAOut[,x],RandomOut[,x]))
  PA_Out_Table <- PA_Out_Table1[-1,]
  PA_Out_Table[1,1] <- "TrainSet"
  } 
#########################	 
	 
	return(PA_Out_Table)
 }
 
 
 
  
	
#function to remove repeated genotypes

cleanREPV2 = function(y,gen,fam=NULL,thr=0.95){ 

  if(is.vector(y)) y=matrix(y,ncol=1)
  if(is.null(fam)) fam = rep(1,nrow(y))
    
  ibs = function(gen){
  f1 = function(x,gen) apply(gen,1,function(y,x) mean(y==x,na.rm = T),x=x)
  f2 = apply(gen,1,f1,gen=gen)
  return(f2)}  
  
  GG = function(gen, r = 1) {
    a1 = (gen - 1)
    a1[a1 == -1] = 0
    A1 = (tcrossprod(a1))
    a2 = -(gen - 1)
    a2[a2 == -1] = 0
    A2 = (tcrossprod(a2))
    d = round(exp(-abs(gen - 1)))
    D = tcrossprod(d)
    G = A1 + A2 + D
    G = (G/ncol(gen))^r
    return(G)
  }
  cat("solving identity matrix\n")
  G = GG(gen)
  
  rownames(G) = 1:nrow(G)
  
  lt = G*lower.tri(G) # lower triang
  r = 1* lt>thr # logical matrix: repetitions
  
  # starting point of new data
  #rownames(gen) = 1:nrow(gen)
  Ny=y;  Nfam=fam;  Ngen=gen 
  NGen <- gen
  # summary
  cs = colSums(r) # how many times id will be repeated
  while(any(cs>0)){
  
    i = which(cs>0)[1]
    cat("indiviual",rownames(gen)[i],"had",cs[i],'duplicate(s)\n')
    w = which(r[,i])
    if(ncol(y)>1){y[i,] = colMeans(y[c(i,w),],na.rm=T)
    }else{y[i] = mean(y[c(i,w)],na.rm=T)}
    if(ncol(y)>1){Ny=Ny[-w,] ;rownames(Ny) <- rownames(Ny)[-w]}else{Ny=Ny[-w];names(Ny) <- names(Ny)[-w]}
    Nfam=Nfam[-w]
    Ngen=NGen[-w,]
	rownames(Ngen) <- rownames(NGen)[-w]
	NGen <- Ngen
    r = r[-w,]
    cs = colSums(r)
  }
  return(list(y=Ny,gen=Ngen,fam=Nfam))
}


###############################################################################


getFixedData_List <- function(Processed_Data_Table_Num_Split_Filt,trait,fixedCoVar,target_ID){

  traitSel <- c(trait,fixedCoVar)
    
  Processed_Merged_BLUEs <- Processed_Data_Table_Num_Split_Filt[[1]][,c("StrainID",traitSel)]
  
  Processed_BLUEs_Test <- matrix(NA,nrow=nrow(Processed_Data_Table_Num_Split_Filt[[2]]), ncol=ncol(Processed_Merged_BLUEs))
  Processed_BLUEs_Test[,1]<- Processed_Data_Table_Num_Split_Filt[[2]][,1]
  Processed_BLUEs_Test[,ncol(Processed_BLUEs_Test)] <- rep("BD",nrow(Processed_BLUEs_Test))
  
  colnames(Processed_BLUEs_Test) <- colnames(Processed_Merged_BLUEs)
  Processed_BLUEs_Comb <- rbind(Processed_Merged_BLUEs,Processed_BLUEs_Test)
  
  
  testIndices <- which(Processed_BLUEs_Comb[,"StrainID"] %in% target_ID)
  trainIndices <- setdiff(c(1:nrow(Processed_BLUEs_Comb)),testIndices)
  
  X <- model.matrix(~as.factor(Processed_BLUEs_Comb[,fixedCoVar]))
  Fixed.X <- X[trainIndices,]
  Test.X <- X[testIndices,]

  return(list(Fixed.X,Test.X))
}



getRankedPredictedValuesME_SOMMER <- function(Data_Table_Num_Filt_List,nTraits,trait,GPModelVarCor,optTS=NULL){ 
   
	 TrainData_Table_Num_Filt <- Data_Table_Num_Filt_List[[1]]
	 TestData_Table_Num_Filt <- Data_Table_Num_Filt_List[[2]]
	 			 
	 TestGenoTable <- apply(TestData_Table_Num_Filt[,-1],2,as.numeric)
	 
	
	 rownames(TestGenoTable) <- TestData_Table_Num_Filt[,1]
	 
	 set.seed(125)
	 strainID <- as.character(TrainData_Table_Num_Filt[,1])
	 
	 initCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[1]
	 
	 # trainSetID <- as.character(as.vector( strainID[sample(c(1:length(strainID)),500)]))
	 # optTS <- cbind(trainSetID,c(1:500))
	 
	 trainSetID <- as.character(as.vector(strainID))
	 optTS <- cbind(trainSetID,c(1:length(trainSetID)))
	 
	 initCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[1]
	 finalCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[length(grep("ss",colnames(TrainData_Table_Num_Filt)))]
	 
	
	 if(is.null(optTS)){
	
		 trainPheno0 <- TrainData_Table_Num_Filt[,c(trait,"environ")]
		 geno_012 <- apply(TrainData_Table_Num_Filt[,c(initCol:finalCol)],2,as.numeric)
		 trainGeno <- apply(geno_012,2,function(x) x-1)
		 #Geno <- rownames(TrainData_Table_Num_Filt)
		 Geno <- as.character(TrainData_Table_Num_Filt[,1])
	 }
	 
	 if(!is.null(optTS)){
	     
	     strainID <- as.character(TrainData_Table_Num_Filt[,1])
		 trainSetID <- as.character(as.vector(optTS[,1]))
	     trainIndices <- which(strainID %in% trainSetID)
		 trainPheno0 <- TrainData_Table_Num_Filt[trainIndices,c(trait,"environ")]
		 geno_012 <- apply(TrainData_Table_Num_Filt[trainIndices,c(initCol:finalCol)],2,as.numeric)
		 trainGeno <- apply(geno_012,2,function(x) x-1)
		 Geno <- as.character(TrainData_Table_Num_Filt[trainIndices,1])
	 }
	  
## Prepare Data Table for GP 
	 # Data <- cbind.data.frame(Geno,trainPheno)
	 # colnames(Data) <- c("Geno","Pheno")
	 # Geno <- "Geno"
	 # Pheno <- "Pheno"
	

#### Impute trainGeno and train using mixed.solve
	
	# if(anyNA(trainGeno)){	 
		# trainGeno_Imp <- snpQC(trainGeno,impute=TRUE,remove=FALSE)
	# }else{trainGeno_Imp <- trainGeno}
	
	
### Check if the markers are missing in > 99% of the lines 
	 
	  allNAMarkers <- apply(trainGeno,2,function(x) if(length(which(is.na(x)))==nrow(trainGeno)){1}else{0})
     
	  allNAMarkerIndices <- which(allNAMarkers!=0)
	  
	  if(length(allNAMarkerIndices)>=1){
		 trainGeno0 <- trainGeno[,-allNAMarkerIndices]
	  }else{ trainGeno0 <- trainGeno}
	 	 
	 
	 if(anyNA(trainGeno0)){	 
		trainGeno_Imp0 <- snpQC(trainGeno0,impute=TRUE,remove=FALSE)
	 }else{trainGeno_Imp0 <- trainGeno0}
	 
	 
	  if(anyNA(TestGenoTable)){ 
	    testGeno_Imp0 <- snpQC(TestGenoTable,impute=TRUE,remove=FALSE)
		testGeno_Imp <- apply(testGeno_Imp0,2,function(x) as.numeric(x-1))
		
		testNA <- apply(testGeno_Imp,2,function(x) length(which(is.na(x))))
		testNAIndices <-(which(unlist(testNA) !=0))
		if(length(testNAIndices)<1){
		   testNAIndices <- NULL
		}
	 }else{testGeno_Imp <- apply(TestGenoTable,2,function(x) as.numeric(x-1)) 
	    testNAIndices <- NULL
	 }
	 
	

 ### Remove lines with missing pheno	 
	  
	if(anyNA(trainPheno0)){
	   ph_NA_Indices_Tab <- apply(trainPheno0,2,function(x) which(is.na(x)))
	   ph_NA_Indices <- unique(c(unlist(ph_NA_Indices_Tab)))
	   trainPheno<- trainPheno0[-ph_NA_Indices,]
	   trainGeno_Imp <- trainGeno_Imp0[-ph_NA_Indices,]
	   Geno <- as.character(TrainData_Table_Num_Filt[-ph_NA_Indices,1])
	}
	if(!anyNA(trainPheno0)){
	  
	   trainPheno <- trainPheno0
	   trainGeno_Imp <- trainGeno_Imp0
	   Geno <- as.character(TrainData_Table_Num_Filt[,1])
	}
	 
####### Set the same set of markers for both train and test sets with the same order 
     ##Check with sorted markers and check with test set 
	  trainssIDs <- colnames(trainGeno_Imp)
	  testssIDs <- colnames(testGeno_Imp) 
	  testGeno_Imp_Ord <- testGeno_Imp[, match(trainssIDs,testssIDs)]
	  testGeno_Imp <- testGeno_Imp_Ord

## Kinship Matrix 
    # rownames(trainGeno_Imp) <- Geno
	 #rownames(trainPheno) <- Geno
	 A <- A.mat(trainGeno_Imp)	
	 colnames(A) <- Geno
	 rownames(A) <- Geno

	 Y <- trainPheno
	 X <- rbind(trainGeno_Imp,TestGenoTable)
	 rownames(X) <- c(Geno,rownames(TestGenoTable))
	 #rownames(X) <- c(rownames(trainGeno_Imp),rownames(TestGenoTable))
	 n <- nrow(X)
	 p <- ncol(X)
	 
	 A.Tot <- A.mat(X)	
	 colnames(A.Tot) <- rownames(X)
	 rownames(A.Tot) <- rownames(X)
	 
	 predEnviron <- PredEnviron
	 nTst <- nrow(TestGenoTable)
	 Ytst <- as.data.frame(matrix(rep(NA,nTst*ncol(Y)),nrow=nTst,ncol=ncol(Y)))
	 colnames(Ytst) <- colnames(Y)
	 Ytst$environ <- as.factor(rep(predEnviron,nTst))
	 yNA <- rbind.data.frame(Y,Ytst)
	 yNA_DF <- as.data.frame(yNA)
	 
	 #yNA_DF$id <- as.factor(rownames(X))
	 #yNA_DF$id <- as.factor(paste(c(Geno,rownames(TestGenoTable)),"_",yNA_DF[,1],sep=""))
	 yNA_DF$strain <- as.factor(c(Geno,rownames(TestGenoTable)))
     yNA_DF$environ <- as.factor(yNA_DF$environ)
	 
	 nTrt <- length(trait)
	 yNA_DF[,c(1:nTrt)] <- apply(yNA_DF[,c(1:nTrt)],2,as.numeric) 
	 
	 # tst <- c((length(trainSetID)+1):nrow(X))
	 # if(GPModelMT != "GBLUP (SOMMER)"){ 
	  # Test_PredictedValues <- fm3$ETAHat[tst,]
	 # }
	 # if(GPModelMT == "GBLUP (SOMMER)"){  
	  # UMat <- do.call(cbind,lapply(fm3$U$`u:id`,function(x) x))
	  # Test_PredictedValues <- c()
	  # for(nT in 1:length(trait)){
	    # Test_PredictedValues <- cbind(Test_PredictedValues,(UMat[,nT]+fm3$Beta[nT,3])[tst])
	  # }
	 # }
	 
	 
#### 
### a) Model with Main Effect

   if(GPModelVarCor == "Main Effect"){

       fitMain1 <- mmer(YieldBuA~factor(environ)-1,
                random=~vsr(strain,Gu=A.Tot),
                rcov=~units,
                data=yNA_DF,verbose=FALSE)
       summary(fitMain1)

	   m <- model.matrix(~factor(environ)-1 ,data=yNA_DF)
	   m1 <- model.matrix(~factor(strain)-1 ,data=yNA_DF)
	   m_beta <- m %*% as.numeric(fitMain1$Beta[,3]) 
	   PredMain1 <- m_beta + (m1%*% fitMain1$U$`u:strain`$YieldBuA)

	   #cor(PredMain1,yNA_DF[,"Yield_blup"]) 

      # plot(yNA_DF[,"Yield_blup"],PredMain,xlab="Observed",ylab="Predicted")

    }

### b) Model with Compound Symmetry Var-CoVar Structure 
  
   if(GPModelVarCor == "Homogeneous Variance (CS)"){
#E <- diag(length(unique(yNA_DF$environ)))

		E <- diag(length(levels(factor(yNA_DF$environ))))
		rownames(E) <- colnames(E) <- levels(factor(yNA_DF$environ))

		EA <- kronecker(E,A.Tot, make.dimnames = TRUE)
		yNA_DF$environ <- as.factor(yNA_DF$environ)
		yNA_DF$strain <- as.factor(yNA_DF$strain)

		fitCS <- mmer(Yield_blup~factor(environ)-1,
					  random= ~ vsr(strain, Gu=A.Tot) + vsr(factor(environ):strain, Gu=EA),
					  rcov= ~ units,tolPar=1e-03,tolParInv=10,
					  data=yNA_DF, verbose = TRUE)
					  

		summary(fitCS)

#####

		 m <- model.matrix(~ factor(environ)-1 ,data=yNA_DF)
		 m_beta <- m %*% as.numeric(fitCS$Beta[,3]) 

		 envNames <- levels(factor(yNA_DF$environ))
		 print(envNames)
		 strainSub <- lapply(envNames,function(x) yNA_DF[which((yNA_DF$environ) %in% x),"strain"])
		 strainEnv <- lapply(c(1:length(envNames)), function(x) paste(envNames[x],strainSub[[x]],sep=":"))
		 strainEnv_Unq <- lapply(strainEnv,unique)
		 
		 strSubInd <- lapply(strainEnv_Unq,function(x) (lapply(x, function(y) grep(y,names(fitCS$U$`u:environ:strain`$Yield_blup)))))
		 length(unlist(strSubInd))
		 unique(names(fitCS$U$`u:environ:strain`$Yield_blup))[unique(unlist(strSubInd))]

		 DT_Sub2 <- cbind.data.frame(yNA_DF,paste(yNA_DF$environ,yNA_DF$strain,sep=":"))
		 colnames(DT_Sub2)[ncol(DT_Sub2)] <- "environ-strain"
		 DT_Sub2A <- DT_Sub2[-which(duplicated(DT_Sub2$`environ-strain`)),]
		 dim(DT_Sub2A)
		 
		 length(which(names(PredCS) %in% DT_Sub2A$`environ-strain`))
		 
		 strEnvSubInd <- lapply(envNames, function(y) grep(y,names(fitCS$U$`u:environ:strain`$Yield_blup)))
		 
		 rmStrain <- setdiff(unique(names(fitCS$U$`u:environ:strain`$Yield_blup))[unique(unlist(strSubInd))],unlist(strainEnv_Unq))
		 # [1] "Wanatah_IN-2020:A14019141"     "Williamston_MI-2020:A14019141"
		 
		 strainEnv_out <- unique(names(fitCS$U$`u:environ:strain`$Yield_blup))[unique(unlist(strSubInd))]
		 strainEnv_unq_out <-  strainEnv_out[-which(unique(names(fitCS$U$`u:environ:strain`$Yield_blup))[unique(unlist(strSubInd))] %in% rmStrain)]

		 which(unique(names(fitCS$U$`u:environ:strain`$Yield_blup))[unique(unlist(strSubInd))] %in% rmStrain)

		 strainEnv_Unq_rm <-  strainEnv_Unq[which(unlist(strainEnv_Unq) %in% rmStrain)]
		 if(length(strainEnv_Unq_rm) ==0){ 
		 
				strainEnv_Unq_rm <- strainEnv_Unq
		 }

		 strSubInd <- lapply(strainEnv_unq_out,function(x) (lapply(x, function(y) grep(y,names(fitCS$U$`u:environ:strain`$Yield_blup)))))
		 length(unlist(strSubInd))
		 strSub<- lapply(strainEnv_unq_out,function(x) (lapply(x, function(y) grep(y,names(fitCS$U$`u:environ:strain`$Yield_blup),value=TRUE))))
		 
		 PredCS <- unlist(lapply(c(1:length(envNames)),function(x) as.numeric(fitCS$Beta[x,3]) + fitCS$U$`u:environ:strain`$Yield_blup[strEnvSubInd[[x]]]))

# strSubInd <- lapply(strainEnv_unq_out,function(y) grep(y,names(PredCS)))

		 
		 PredCS_DTInd <- (which(names(PredCS) %in% DT_Sub2A$`environ-strain`))
		 PredCS_DT_Sub2A <- PredCS[PredCS_DTInd]

		 PredCS_DT_Sub2A_Sort <- PredCS_DT_Sub2A[match(DT_Sub2A[,"environ-strain"],names(PredCS_DT_Sub2A))]
	     cor(PredCS_DT_Sub2A_Sort,DT_Sub2A[,"Yield_blup"])
# 0.9312556
          plot(PredCS,yNA_DF[,"Yield_blup"])
 }
 
#### c) Model with CS+DG (Heterogeneous Var-Covar 
 
   if(GPModelVarCor == "Heterogeneous Variance (CS+DG)"){


		fitCSDG <- mmer(YieldBuA~environ-1,
                random=~vsr(strain,Gu=A.Tot) +vsr(dsr(as.factor(environ)),strain,Gu=A.Tot),
                rcov=~units,tolPar=1e-03,tolParInv=1e-09,
                data=yNA_DF,verbose=TRUE) 
				

		
				
# Error in mmer(Yield_blup ~ environ - 1, random = ~vsr(strain, Gu = A.Tot) +  :
# Cube::init(): requested size is too large; suggest to enable ARMA_64BIT_WORD
# In addition: Warning message:
# fixed-effect model matrix is rank deficient so dropping 1262 columns / coefficients


# Error: Mat::init(): requested size is too large; suggest to enable
# | ARMA_64BIT_WORD or compiling usin C++11
# To enable ARMA_64BIT_WORD in RcppArmadillo on a locally installed version or RcppArmadillo we did

# wget https://cran.r-project.org/src/contrib/RcppArmadillo_0.11.4.0.1.tar.gz
# tar -xvzf RcppArmadillo_0.9.100.5.0.tar.gz
# vi RcppArmadillo/src/Makefile.in
# Add the line PKG_CPPFLAGS = -DARMA_64BIT_WORD=1 after the first line of the file. Then sta
# install.packages("RcppArmadillo", repos=NULL)



		geno_imp <- markov(apply(geno_num5[,-1],2,as.numeric))
		rownames(geno_imp) <- geno_num5[,"strain"]
		dim(geno_imp)
		env_geno_sub_indices <- which(rownames(geno_imp) %in% unique(DT[,"strain"]))
		geno_imp_sub <- geno_imp[env_geno_sub_indices,]

		dim(geno_imp_sub)

		Pheno_DT <- as.matrix(DT_Sub1[,"Yield_blup"]) 
		rownames(Pheno_DT) <- DT_Sub1[,"strain"] 

		genoQC1 <- cleanREPV2(Pheno_DT,geno_imp_sub)

		#### 

		K_rr <- A.mat(genoQC1[[2]])
		colnames(K_rr) <-rownames(genoQC1[[2]])
		rownames(K_rr) <- rownames(genoQC1[[2]])
		A <- K_rr
		dim(A)

		####


		K_rr <- A.mat(geno_imp_sub)
		colnames(K_rr) <-rownames(geno_imp_sub)
		rownames(K_rr) <- rownames(geno_imp_sub)
		A <- K_rr
		dim(A)

		#A_Sub <- A[1:500,1:500]

		#DT_Pheno <- Pheno_DT[which(rownames(Pheno_DT) %in% rownames(A_Sub)),]
		A_Sub <- A+diag(nrow(A))

		DT_Sub <- DT[which(DT[,"strain"] %in% rownames(A_Sub)),]

		E <- diag(length(unique(DT_Sub$environ)))
		rownames(E) <- colnames(E) <- unique(DT_Sub$environ)
		dim(E)

		### Same set of strains in each of the environments 
		# 
		# rmStrains <- names(which(table(DT_Sub[,"strain"]) <45))
		# DT_Sub1 <- DT_Sub[-which(DT_Sub[,"strain"] %in% rmStrains),]
		# 
		# A.Tot <- A_Sub[-which(rownames(A_Sub) %in% rmStrains),-which(rownames(A_Sub) %in% rmStrains)]
		# dim(A.Tot) 

		 EFactors <- levels(factor(DT_Sub$environ)) 
		 EFactors2019 <- EFactors[ grep("2019",levels(factor(DT_Sub$environ)))]
		 EFactors2020 <- EFactors[ grep("2020",levels(factor(DT_Sub$environ)))] 

		 E2019Indx <-  grep("2019",levels(factor(DT_Sub$environ)))
		 E2020Indx <-  grep("2020",levels(factor(DT_Sub$environ))) 
		  
		 Efactors_Sub1 <- c(EFactors2019,EFactors2020)
		 Sub1Indx <- which(as.character(DT_Sub$environ) %in% Efactors_Sub1)
		 #Sub1Indx <- which(as.character(DT_Sub$environ) %in% EFactors2020)


		### NUST - GxE 

		DT_Sub1 <- DT_Sub[Sub1Indx,]
		A_Sub_FiltIndx <- which(rownames(A_Sub) %in% as.character(DT_Sub1[,"strain"]))
		A.Tot <- A_Sub[A_Sub_FiltIndx,A_Sub_FiltIndx]

		fitCSDG1 <- mmer(Yield_blup~factor(environ)-1,
						random=~vsr((strain),Gu=A.Tot) +vsr(dsr(factor(environ)),(strain),Gu=A.Tot),
						rcov=~units,tolParInv=1e-03,
						data=DT_Sub1,verbose=TRUE) 

		summary(fitCSDG) 


  
		  
		m2 <- model.matrix(~factor(environ)-1 ,data=yNA_DF)
		m_beta <- m2 %*% as.numeric(fitCSDG$Beta[,3]) 
		length(m_beta)

		m_env_strain <- do.call(cbind,lapply(fitCSDG$U,function(x) x$Yield_blup))
		dim(m_env_strain)
		envStrain_blup <-c(m_env_strain[,2:4])                              
				

		m1 <- model.matrix(~factor(strain)-1,data=yNA_DF)

		YldBlp <- as.matrix(fitCSDG$U$`u:strain`$Yield_blup)

		YldBlp_Strain <- m1%*% YldB
		Pred <- m_beta+YldBlp_Strain[,1]
		
		cor(Pred,DT_Sub1[,"Yield_blup"])
### 
		summary(fitCSDG1)

		 
		m2 <- model.matrix(~factor(environ)-1 ,data=DT_Sub1)
		m_beta <- m2 %*% as.numeric(fitCSDG1$Beta[,3]) 
		length(m_beta)

		m_env_strain <- do.call(cbind,lapply(fitCSDG1$U,function(x) x$Yield_blup))
		dim(m_env_strain)
		envStrain_blup <-c(m_env_strain[,2:4])                              
				

		m1 <- model.matrix(~factor(strain)-1,data=DT_Sub1)

		YldBlp <- as.matrix(fitCSDG1$U$`u:strain`$Yield_blup)

		YldBlp_Strain <- m1%*% YldBlp
		Pred <- m_beta+YldBlp_Strain[,1]
		length(Pred)
		cor(Pred,DT_Sub1[,"Yield_blup"])

}

#### d) Model with unstructured Var-Covar

   if(GPModelVarCor == "Unstructured (US)"){
	
  	 fitUS <- mmer(YieldBuA~factor(environ)-1,
					random=~vsr(usr(factor(environ)),strain,Gu=A.Tot),
					rcov=~units,tolParInv=10,
					data=yNA_DF,verbose=TRUE) 
	 summary(fitUS) 
  
	 envNames <- levels(factor(yNA_DF$environ))
	 print(envNames)
	 print(names(fitUS$U))

	#env1Ind <- c(1,3,6)
	 EnvSplit <- strsplit(names(fitUS$U),":")
	 env1Ind <- which(unlist(lapply(EnvSplit,length))==2)

	 U_envStrain <- list()
	 PredUS <- list()
		for(i in 1:length(envNames)){
		   envInd <-  grep(envNames[i],names(fitUS$U))
		   envIndNames <-  grep(envNames[i],names(fitUS$U),value=TRUE)
		   strainSub <- yNA_DF[which(factor(yNA_DF$environ) %in% envNames[i]),"strain"]
		   strSubInd <- which(names(fitUS$U[[env1Ind[i]]]$Yield_blup) %in% strainSub)
		   U_envStrain[[i]] <-  as.numeric(fitUS$U[[env1Ind[i]]]$Yield_blup)[strSubInd]
		   
		   for(j  in 2:length(envInd)){ 
			 indJ <- envInd[j]
			 b <- cbind(names(fitUS$U[[indJ]]$Yield_blup),fitUS$U[[indJ]]$Yield_blup)
			 colnames(b) <- c("strain","Yield_blup")
			 b_sub <- b[which(b[,"strain"] %in% strainSub),]
			 b_group <- as_tibble(b_sub) %>% group_by(strain)
			 YldBlup_group <- b_group %>% summarise(Yield_blup = sum(as.numeric(Yield_blup)))
			 U_envStrain[[i]] <- U_envStrain[[i]] +YldBlup_group[,2]
			
		   }
		  # names(U_envStrain[[i]][[1]]) <- unlist(YldBlup_group[,1])
		   
		   PredUS[[i]] <- c(U_envStrain[[i]][[1]] + fitUS$Beta[i,3])
		   names(PredUS[[i]]) <-  paste(envNames[i],unlist(YldBlup_group[,1]),sep=":")
		}

	 PredUS1 <- unlist(PredUS)
	 
	 PredUS_DTInd <- (which(names(PredUS1) %in% DT_Sub2A$`environ-strain`))
	 PredUS_DT_Sub2A <- PredUS1[PredUS_DTInd]
	 PredUS_DT_Sub2A_Sort <- PredUS_DT_Sub2A[match(DT_Sub2A[,"environ-strain"],names(PredUS_DT_Sub2A))]
	 cor(unlist(PredUS_DT_Sub2A_Sort),DT_Sub2A[,"Yield_blup"]) 
	 
	}

	Test_SortedPredictedValues <- sort.int(Test_PredictedValues[,1],decreasing=TRUE,index.return=TRUE) 
	Test_StrainID <- rownames(TestData_Table_Num_Filt)	
	
### Upper bound of Reliability

   # trainGeno_Imp2 <- apply(trainGeno_Imp,2,function(x) x+1)  
   
    cleanData <- cleanREP(trainPheno,trainGeno_Imp)
    M <-  cleanData[[2]]
    M.Pdt <- t(M)%*% solve(M %*% t(M) + diag(nrow(M))) %*% M
      
    getU <- function(M.Pdt,v){
	   v.hat <- M.Pdt %*% v
	   U <- (t(v.hat)%*% v.hat)/ (t(v) %*% v)
	   return(U)
    }
    U <- apply(TestGenoTable,1,function(x) getU(M.Pdt,x)) 

### Sort Output
	
	Test_SortedIndices <- Test_SortedPredictedValues[[2]]
	Sorted_Test_StrainID <- Test_StrainID[Test_SortedIndices]
	U_Sorted <- U[(Test_SortedIndices)]
	
	Test_SortedPredValuesTab <- apply(Test_PredictedValues[Test_SortedIndices,],2,function(x) round(x,digits=2))
	
### Output DF	
	outputDF <- cbind.data.frame(Sorted_Test_StrainID ,Test_SortedPredValuesTab,round(U_Sorted,digits=5))
	colnames(outputDF) <- c("LineID",colnames(Test_SortedPredValuesTab),"Upper Bound of Reliability")
	
	
   return(outputDF)
	
 }



#### 



getRankedPredictedValuesME_BGGE <- function(Data_Table_Num_Filt_List,nTraits,trait,GPModelVarCor,optTS=NULL){ 
   
	 TrainData_Table_Num_Filt <- Data_Table_Num_Filt_List[[1]]
	 TestData_Table_Num_Filt <- Data_Table_Num_Filt_List[[2]]
	 			 
	 TestGenoTable <- apply(TestData_Table_Num_Filt[,-1],2,as.numeric)
	 rownames(TestGenoTable) <- TestData_Table_Num_Filt[,1]
	 
	 set.seed(125)
	 strainID <- as.character(TrainData_Table_Num_Filt[,1])
	 
	 initCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[1]
	 
	 # trainSetID <- as.character(as.vector( strainID[sample(c(1:length(strainID)),500)]))
	 # optTS <- cbind(trainSetID,c(1:500))
	 
	 trainSetID <- as.character(as.vector(strainID))
	 optTS <- cbind(trainSetID,c(1:length(trainSetID)))
	 
	 initCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[1]
	 finalCol <- grep("ss",colnames(TrainData_Table_Num_Filt))[length(grep("ss",colnames(TrainData_Table_Num_Filt)))]
	 
	
	 if(is.null(optTS)){
	
		 trainPheno0 <- TrainData_Table_Num_Filt[,c(trait,"environ")]
		 geno_012 <- apply(TrainData_Table_Num_Filt[,c(initCol:finalCol)],2,as.numeric)
		 trainGeno <- apply(geno_012,2,function(x) x-1)
		 #Geno <- rownames(TrainData_Table_Num_Filt)
		 Geno <- as.character(TrainData_Table_Num_Filt[,1])
	 }
	 
	 if(!is.null(optTS)){
	     
	     strainID <- as.character(TrainData_Table_Num_Filt[,1])
		 trainSetID <- as.character(as.vector(optTS[,1]))
	     trainIndices <- which(strainID %in% trainSetID)
		 trainPheno0 <- TrainData_Table_Num_Filt[trainIndices,c(trait,"environ")]
		 geno_012 <- apply(TrainData_Table_Num_Filt[trainIndices,c(initCol:finalCol)],2,as.numeric)
		 trainGeno <- apply(geno_012,2,function(x) x-1)
		 Geno <- as.character(TrainData_Table_Num_Filt[trainIndices,1])
	 }
	  
## Prepare Data Table for GP 
	 # Data <- cbind.data.frame(Geno,trainPheno)
	 # colnames(Data) <- c("Geno","Pheno")
	 # Geno <- "Geno"
	 # Pheno <- "Pheno"
	

#### Impute trainGeno and train using mixed.solve
	
	# if(anyNA(trainGeno)){	 
		# trainGeno_Imp <- snpQC(trainGeno,impute=TRUE,remove=FALSE)
	# }else{trainGeno_Imp <- trainGeno}
	
	
### Check if the markers are missing in > 99% of the lines 
	 
	  allNAMarkers <- apply(trainGeno,2,function(x) if(length(which(is.na(x)))==nrow(trainGeno)){1}else{0})
     
	  allNAMarkerIndices <- which(allNAMarkers!=0)
	  
	  if(length(allNAMarkerIndices)>=1){
		 trainGeno0 <- trainGeno[,-allNAMarkerIndices]
	  }else{ trainGeno0 <- trainGeno}
	 	 
	 
	 if(anyNA(trainGeno0)){	 
		trainGeno_Imp0 <- snpQC(trainGeno0,impute=TRUE,remove=FALSE)
	 }else{trainGeno_Imp0 <- trainGeno0}
	 
	 
	  if(anyNA(TestGenoTable)){ 
	    testGeno_Imp0 <- snpQC(TestGenoTable,impute=TRUE,remove=FALSE)
		testGeno_Imp <- apply(testGeno_Imp0,2,function(x) as.numeric(x-1))
		
		testNA <- apply(testGeno_Imp,2,function(x) length(which(is.na(x))))
		testNAIndices <-(which(unlist(testNA) !=0))
		if(length(testNAIndices)<1){
		   testNAIndices <- NULL
		}
	 }else{testGeno_Imp <- apply(TestGenoTable,2,function(x) as.numeric(x-1)) 
	    testNAIndices <- NULL
	 }
	 
	

 ### Remove lines with missing pheno	 
	  
	if(anyNA(trainPheno0)){
	   ph_NA_Indices_Tab <- apply(trainPheno0,2,function(x) which(is.na(x)))
	   ph_NA_Indices <- unique(c(unlist(ph_NA_Indices_Tab)))
	   trainPheno<- trainPheno0[-ph_NA_Indices,]
	   trainGeno_Imp <- trainGeno_Imp0[-ph_NA_Indices,]
	   Geno <- as.character(TrainData_Table_Num_Filt[-ph_NA_Indices,1])
	}
	if(!anyNA(trainPheno0)){
	  
	   trainPheno <- trainPheno0
	   trainGeno_Imp <- trainGeno_Imp0
	   Geno <- as.character(TrainData_Table_Num_Filt[,1])
	}
	 
####### Set the same set of markers for both train and test sets with the same order 
     ##Check with sorted markers and check with test set 
	  trainssIDs <- colnames(trainGeno_Imp)
	  testssIDs <- colnames(testGeno_Imp) 
	  testGeno_Imp_Ord <- testGeno_Imp[, match(trainssIDs,testssIDs)]
	  testGeno_Imp <- testGeno_Imp_Ord

## Kinship Matrix 
    # rownames(trainGeno_Imp) <- Geno
	 #rownames(trainPheno) <- Geno
	 A <- A.mat(trainGeno_Imp)	
	 colnames(A) <- Geno
	 rownames(A) <- Geno

	 Y <- trainPheno
	 X <- rbind(trainGeno_Imp,TestGenoTable)
	 rownames(X) <- c(Geno,rownames(TestGenoTable))
	 #rownames(X) <- c(rownames(trainGeno_Imp),rownames(TestGenoTable))
	 n <- nrow(X)
	 p <- ncol(X)
	 
	 A.Tot <- A.mat(X)	
	 colnames(A.Tot) <- rownames(X)
	 rownames(A.Tot) <- rownames(X)
	 
	 predEnviron <- PredEnviron
	 nTst <- nrow(TestGenoTable)
	 Ytst <- as.data.frame(matrix(rep(NA,nTst*ncol(Y)),nrow=nTst,ncol=ncol(Y)))
	 colnames(Ytst) <- colnames(Y)
	 Ytst$environ <- as.factor(rep(predEnviron,nTst))
	 yNA <- rbind.data.frame(Y,Ytst)
	 yNA_DF <- as.data.frame(yNA)
	 
	 #yNA_DF$id <- as.factor(rownames(X))
	 #yNA_DF$id <- as.factor(paste(c(Geno,rownames(TestGenoTable)),"_",yNA_DF[,1],sep=""))
	 yNA_DF$strain <- as.factor(c(Geno,rownames(TestGenoTable)))
     yNA_DF$environ <- as.factor(yNA_DF$environ)
	 
	 nTrt <- length(trait)
	 yNA_DF[,c(1:nTrt)] <- apply(yNA_DF[,c(1:nTrt)],2,as.numeric) 
	 
	 # tst <- c((length(trainSetID)+1):nrow(X))
	 # if(GPModelMT != "GBLUP (SOMMER)"){ 
	  # Test_PredictedValues <- fm3$ETAHat[tst,]
	 # }
	 # if(GPModelMT == "GBLUP (SOMMER)"){  
	  # UMat <- do.call(cbind,lapply(fm3$U$`u:id`,function(x) x))
	  # Test_PredictedValues <- c()
	  # for(nT in 1:length(trait)){
	    # Test_PredictedValues <- cbind(Test_PredictedValues,(UMat[,nT]+fm3$Beta[nT,3])[tst])
	  # }
	 # }
	 
	 
#### 
### a) Model with Main Effect

   if(GPModelVarCor == "Main Effect"){

       fitMain1 <- mmer(YieldBuA~factor(environ)-1,
                random=~vsr(strain,Gu=A.Tot),
                rcov=~units,
                data=yNA_DF,verbose=FALSE)
       summary(fitMain1)

	   m <- model.matrix(~factor(environ)-1 ,data=yNA_DF)
	   m1 <- model.matrix(~factor(strain)-1 ,data=yNA_DF)
	   m_beta <- m %*% as.numeric(fitMain1$Beta[,3]) 
	   PredMain1 <- m_beta + (m1%*% fitMain1$U$`u:strain`$YieldBuA)

	   #cor(PredMain1,yNA_DF[,"Yield_blup"]) 

      # plot(yNA_DF[,"Yield_blup"],PredMain,xlab="Observed",ylab="Predicted")

    }

### b) Model with Compound Symmetry Var-CoVar Structure 
  
   if(GPModelVarCor == "Homogeneous Variance (CS)"){
#E <- diag(length(unique(yNA_DF$environ)))

		E <- diag(length(levels(factor(yNA_DF$environ))))
		rownames(E) <- colnames(E) <- levels(factor(yNA_DF$environ))

		EA <- kronecker(E,A.Tot, make.dimnames = TRUE)
		yNA_DF$environ <- as.factor(yNA_DF$environ)
		yNA_DF$strain <- as.factor(yNA_DF$strain)

		fitCS <- mmer(Yield_blup~factor(environ)-1,
					  random= ~ vsr(strain, Gu=A.Tot) + vsr(factor(environ):strain, Gu=EA),
					  rcov= ~ units,tolPar=1e-03,tolParInv=10,
					  data=yNA_DF, verbose = TRUE)
					  

		summary(fitCS)

#####

		 m <- model.matrix(~ factor(environ)-1 ,data=yNA_DF)
		 m_beta <- m %*% as.numeric(fitCS$Beta[,3]) 

		 envNames <- levels(factor(yNA_DF$environ))
		 print(envNames)
		 strainSub <- lapply(envNames,function(x) yNA_DF[which((yNA_DF$environ) %in% x),"strain"])
		 strainEnv <- lapply(c(1:length(envNames)), function(x) paste(envNames[x],strainSub[[x]],sep=":"))
		 strainEnv_Unq <- lapply(strainEnv,unique)
		 
		 strSubInd <- lapply(strainEnv_Unq,function(x) (lapply(x, function(y) grep(y,names(fitCS$U$`u:environ:strain`$Yield_blup)))))
		 length(unlist(strSubInd))
		 unique(names(fitCS$U$`u:environ:strain`$Yield_blup))[unique(unlist(strSubInd))]

		 DT_Sub2 <- cbind.data.frame(yNA_DF,paste(yNA_DF$environ,yNA_DF$strain,sep=":"))
		 colnames(DT_Sub2)[ncol(DT_Sub2)] <- "environ-strain"
		 DT_Sub2A <- DT_Sub2[-which(duplicated(DT_Sub2$`environ-strain`)),]
		 dim(DT_Sub2A)
		 
		 length(which(names(PredCS) %in% DT_Sub2A$`environ-strain`))
		 
		 strEnvSubInd <- lapply(envNames, function(y) grep(y,names(fitCS$U$`u:environ:strain`$Yield_blup)))
		 
		 rmStrain <- setdiff(unique(names(fitCS$U$`u:environ:strain`$Yield_blup))[unique(unlist(strSubInd))],unlist(strainEnv_Unq))
		 # [1] "Wanatah_IN-2020:A14019141"     "Williamston_MI-2020:A14019141"
		 
		 strainEnv_out <- unique(names(fitCS$U$`u:environ:strain`$Yield_blup))[unique(unlist(strSubInd))]
		 strainEnv_unq_out <-  strainEnv_out[-which(unique(names(fitCS$U$`u:environ:strain`$Yield_blup))[unique(unlist(strSubInd))] %in% rmStrain)]

		 which(unique(names(fitCS$U$`u:environ:strain`$Yield_blup))[unique(unlist(strSubInd))] %in% rmStrain)

		 strainEnv_Unq_rm <-  strainEnv_Unq[which(unlist(strainEnv_Unq) %in% rmStrain)]
		 if(length(strainEnv_Unq_rm) ==0){ 
		 
				strainEnv_Unq_rm <- strainEnv_Unq
		 }

		 strSubInd <- lapply(strainEnv_unq_out,function(x) (lapply(x, function(y) grep(y,names(fitCS$U$`u:environ:strain`$Yield_blup)))))
		 length(unlist(strSubInd))
		 strSub<- lapply(strainEnv_unq_out,function(x) (lapply(x, function(y) grep(y,names(fitCS$U$`u:environ:strain`$Yield_blup),value=TRUE))))
		 
		 PredCS <- unlist(lapply(c(1:length(envNames)),function(x) as.numeric(fitCS$Beta[x,3]) + fitCS$U$`u:environ:strain`$Yield_blup[strEnvSubInd[[x]]]))

# strSubInd <- lapply(strainEnv_unq_out,function(y) grep(y,names(PredCS)))

		 
		 PredCS_DTInd <- (which(names(PredCS) %in% DT_Sub2A$`environ-strain`))
		 PredCS_DT_Sub2A <- PredCS[PredCS_DTInd]

		 PredCS_DT_Sub2A_Sort <- PredCS_DT_Sub2A[match(DT_Sub2A[,"environ-strain"],names(PredCS_DT_Sub2A))]
	     cor(PredCS_DT_Sub2A_Sort,DT_Sub2A[,"Yield_blup"])
# 0.9312556
          plot(PredCS,yNA_DF[,"Yield_blup"])
 }
 
#### c) Model with CS+DG (Heterogeneous Var-Covar 
 
   if(GPModelVarCor == "Heterogeneous Variance (CS+DG)"){


		fitCSDG <- mmer(YieldBuA~environ-1,
                random=~vsr(strain,Gu=A.Tot) +vsr(dsr(as.factor(environ)),strain,Gu=A.Tot),
                rcov=~units,tolPar=1e-03,tolParInv=1e-09,
                data=yNA_DF,verbose=TRUE) 
				

		
				
# Error in mmer(Yield_blup ~ environ - 1, random = ~vsr(strain, Gu = A.Tot) +  :
# Cube::init(): requested size is too large; suggest to enable ARMA_64BIT_WORD
# In addition: Warning message:
# fixed-effect model matrix is rank deficient so dropping 1262 columns / coefficients


# Error: Mat::init(): requested size is too large; suggest to enable
# | ARMA_64BIT_WORD or compiling usin C++11
# To enable ARMA_64BIT_WORD in RcppArmadillo on a locally installed version or RcppArmadillo we did

# wget https://cran.r-project.org/src/contrib/RcppArmadillo_0.11.4.0.1.tar.gz
# tar -xvzf RcppArmadillo_0.9.100.5.0.tar.gz
# vi RcppArmadillo/src/Makefile.in
# Add the line PKG_CPPFLAGS = -DARMA_64BIT_WORD=1 after the first line of the file. Then sta
# install.packages("RcppArmadillo", repos=NULL)



		geno_imp <- markov(apply(geno_num5[,-1],2,as.numeric))
		rownames(geno_imp) <- geno_num5[,"strain"]
		dim(geno_imp)
		env_geno_sub_indices <- which(rownames(geno_imp) %in% unique(DT[,"strain"]))
		geno_imp_sub <- geno_imp[env_geno_sub_indices,]

		dim(geno_imp_sub)

		Pheno_DT <- as.matrix(DT_Sub1[,"Yield_blup"]) 
		rownames(Pheno_DT) <- DT_Sub1[,"strain"] 

		genoQC1 <- cleanREPV2(Pheno_DT,geno_imp_sub)

		#### 

		K_rr <- A.mat(genoQC1[[2]])
		colnames(K_rr) <-rownames(genoQC1[[2]])
		rownames(K_rr) <- rownames(genoQC1[[2]])
		A <- K_rr
		dim(A)

		####


		K_rr <- A.mat(geno_imp_sub)
		colnames(K_rr) <-rownames(geno_imp_sub)
		rownames(K_rr) <- rownames(geno_imp_sub)
		A <- K_rr
		dim(A)

		#A_Sub <- A[1:500,1:500]

		#DT_Pheno <- Pheno_DT[which(rownames(Pheno_DT) %in% rownames(A_Sub)),]
		A_Sub <- A+diag(nrow(A))

		DT_Sub <- DT[which(DT[,"strain"] %in% rownames(A_Sub)),]

		E <- diag(length(unique(DT_Sub$environ)))
		rownames(E) <- colnames(E) <- unique(DT_Sub$environ)
		dim(E)

		### Same set of strains in each of the environments 
		# 
		# rmStrains <- names(which(table(DT_Sub[,"strain"]) <45))
		# DT_Sub1 <- DT_Sub[-which(DT_Sub[,"strain"] %in% rmStrains),]
		# 
		# A.Tot <- A_Sub[-which(rownames(A_Sub) %in% rmStrains),-which(rownames(A_Sub) %in% rmStrains)]
		# dim(A.Tot) 

		 EFactors <- levels(factor(DT_Sub$environ)) 
		 EFactors2019 <- EFactors[ grep("2019",levels(factor(DT_Sub$environ)))]
		 EFactors2020 <- EFactors[ grep("2020",levels(factor(DT_Sub$environ)))] 

		 E2019Indx <-  grep("2019",levels(factor(DT_Sub$environ)))
		 E2020Indx <-  grep("2020",levels(factor(DT_Sub$environ))) 
		  
		 Efactors_Sub1 <- c(EFactors2019,EFactors2020)
		 Sub1Indx <- which(as.character(DT_Sub$environ) %in% Efactors_Sub1)
		 #Sub1Indx <- which(as.character(DT_Sub$environ) %in% EFactors2020)


		### NUST - GxE 

		DT_Sub1 <- DT_Sub[Sub1Indx,]
		A_Sub_FiltIndx <- which(rownames(A_Sub) %in% as.character(DT_Sub1[,"strain"]))
		A.Tot <- A_Sub[A_Sub_FiltIndx,A_Sub_FiltIndx]

		fitCSDG1 <- mmer(Yield_blup~factor(environ)-1,
						random=~vsr((strain),Gu=A.Tot) +vsr(dsr(factor(environ)),(strain),Gu=A.Tot),
						rcov=~units,tolParInv=1e-03,
						data=DT_Sub1,verbose=TRUE) 

		summary(fitCSDG) 


  
		  
		m2 <- model.matrix(~factor(environ)-1 ,data=yNA_DF)
		m_beta <- m2 %*% as.numeric(fitCSDG$Beta[,3]) 
		length(m_beta)

		m_env_strain <- do.call(cbind,lapply(fitCSDG$U,function(x) x$Yield_blup))
		dim(m_env_strain)
		envStrain_blup <-c(m_env_strain[,2:4])                              
				

		m1 <- model.matrix(~factor(strain)-1,data=yNA_DF)

		YldBlp <- as.matrix(fitCSDG$U$`u:strain`$Yield_blup)

		YldBlp_Strain <- m1%*% YldB
		Pred <- m_beta+YldBlp_Strain[,1]
		
		cor(Pred,DT_Sub1[,"Yield_blup"])
### 
		summary(fitCSDG1)

		 
		m2 <- model.matrix(~factor(environ)-1 ,data=DT_Sub1)
		m_beta <- m2 %*% as.numeric(fitCSDG1$Beta[,3]) 
		length(m_beta)

		m_env_strain <- do.call(cbind,lapply(fitCSDG1$U,function(x) x$Yield_blup))
		dim(m_env_strain)
		envStrain_blup <-c(m_env_strain[,2:4])                              
				

		m1 <- model.matrix(~factor(strain)-1,data=DT_Sub1)

		YldBlp <- as.matrix(fitCSDG1$U$`u:strain`$Yield_blup)

		YldBlp_Strain <- m1%*% YldBlp
		Pred <- m_beta+YldBlp_Strain[,1]
		length(Pred)
		cor(Pred,DT_Sub1[,"Yield_blup"])

}

#### d) Model with unstructured Var-Covar

   if(GPModelVarCor == "Unstructured (US)"){
	
  	 fitUS <- mmer(YieldBuA~factor(environ)-1,
					random=~vsr(usr(factor(environ)),strain,Gu=A.Tot),
					rcov=~units,tolParInv=10,
					data=yNA_DF,verbose=TRUE) 
	 summary(fitUS) 
  
	 envNames <- levels(factor(yNA_DF$environ))
	 print(envNames)
	 print(names(fitUS$U))

	#env1Ind <- c(1,3,6)
	 EnvSplit <- strsplit(names(fitUS$U),":")
	 env1Ind <- which(unlist(lapply(EnvSplit,length))==2)

	 U_envStrain <- list()
	 PredUS <- list()
		for(i in 1:length(envNames)){
		   envInd <-  grep(envNames[i],names(fitUS$U))
		   envIndNames <-  grep(envNames[i],names(fitUS$U),value=TRUE)
		   strainSub <- yNA_DF[which(factor(yNA_DF$environ) %in% envNames[i]),"strain"]
		   strSubInd <- which(names(fitUS$U[[env1Ind[i]]]$Yield_blup) %in% strainSub)
		   U_envStrain[[i]] <-  as.numeric(fitUS$U[[env1Ind[i]]]$Yield_blup)[strSubInd]
		   
		   for(j  in 2:length(envInd)){ 
			 indJ <- envInd[j]
			 b <- cbind(names(fitUS$U[[indJ]]$Yield_blup),fitUS$U[[indJ]]$Yield_blup)
			 colnames(b) <- c("strain","Yield_blup")
			 b_sub <- b[which(b[,"strain"] %in% strainSub),]
			 b_group <- as_tibble(b_sub) %>% group_by(strain)
			 YldBlup_group <- b_group %>% summarise(Yield_blup = sum(as.numeric(Yield_blup)))
			 U_envStrain[[i]] <- U_envStrain[[i]] +YldBlup_group[,2]
			
		   }
		  # names(U_envStrain[[i]][[1]]) <- unlist(YldBlup_group[,1])
		   
		   PredUS[[i]] <- c(U_envStrain[[i]][[1]] + fitUS$Beta[i,3])
		   names(PredUS[[i]]) <-  paste(envNames[i],unlist(YldBlup_group[,1]),sep=":")
		}

	 PredUS1 <- unlist(PredUS)
	 
	 PredUS_DTInd <- (which(names(PredUS1) %in% DT_Sub2A$`environ-strain`))
	 PredUS_DT_Sub2A <- PredUS1[PredUS_DTInd]
	 PredUS_DT_Sub2A_Sort <- PredUS_DT_Sub2A[match(DT_Sub2A[,"environ-strain"],names(PredUS_DT_Sub2A))]
	 cor(unlist(PredUS_DT_Sub2A_Sort),DT_Sub2A[,"Yield_blup"]) 
	 
	}

	Test_SortedPredictedValues <- sort.int(Test_PredictedValues[,1],decreasing=TRUE,index.return=TRUE) 
	Test_StrainID <- rownames(TestData_Table_Num_Filt)	
	
### Upper bound of Reliability

   # trainGeno_Imp2 <- apply(trainGeno_Imp,2,function(x) x+1)  
   
    cleanData <- cleanREP(trainPheno,trainGeno_Imp)
    M <-  cleanData[[2]]
    M.Pdt <- t(M)%*% solve(M %*% t(M) + diag(nrow(M))) %*% M
      
    getU <- function(M.Pdt,v){
	   v.hat <- M.Pdt %*% v
	   U <- (t(v.hat)%*% v.hat)/ (t(v) %*% v)
	   return(U)
    }
    U <- apply(TestGenoTable,1,function(x) getU(M.Pdt,x)) 

### Sort Output
	
	Test_SortedIndices <- Test_SortedPredictedValues[[2]]
	Sorted_Test_StrainID <- Test_StrainID[Test_SortedIndices]
	U_Sorted <- U[(Test_SortedIndices)]
	
	Test_SortedPredValuesTab <- apply(Test_PredictedValues[Test_SortedIndices,],2,function(x) round(x,digits=2))
	
### Output DF	
	outputDF <- cbind.data.frame(Sorted_Test_StrainID ,Test_SortedPredValuesTab,round(U_Sorted,digits=5))
	colnames(outputDF) <- c("LineID",colnames(Test_SortedPredValuesTab),"Upper Bound of Reliability")
	
	
   return(outputDF)
	
 }

####

 stdizePhVarNames <- function(PhenoME,IDColsME,StrainME ,EnvVarME){ 
  
      cNamesPhME <- colnames(PhenoME)
	  cNamesPhME[which(cNamesPhME %in% StrainME)] <- "Strain" 
      cNamesPhME[which(cNamesPhME %in% EnvVarME)] <- "Env" 
	  colnames(PhenoME) <- cNamesPhME 
	  
	  
	  IDColsME[which(IDColsME %in% StrainME)] <- "Strain"
	  IDColsME[which(IDColsME %in% EnvVarME)] <- "Env"
     
	 return(list(PhenoME,IDColsME))
  }

####


getPhenoMEData <- function(PhenoME,TraitME,nSelTraits,IDColsME,StrainME){

   print("Get Pheno ME Data")

	Data_Trt_List <- list()
	Data_Trt_Filt_List <- list()

	traits <- TraitME
	nTraits <- nSelTraits
	
	IDCols <- IDColsME

	for(nTrt in 1:nTraits){
	  
	  trait <- traits[nTrt]
	  selCols <- trait
	  Data_Trt <- PhenoME[,c(IDCols,selCols)]
	 
	  print(colnames(Data_Trt))
	  print(StrainME)
	  
	
	  Data_Trt$Strain <- as.factor(Data_Trt$Strain)
	  Data_Trt$Env <- as.factor(Data_Trt$Env)
	  
	  Env <- levels(factor(Data_Trt$env))
	 
	  Data_Trt_Filt <-  Data_Trt
	  Data_Trt_Filt <- droplevels(Data_Trt_Filt)
	  
	  ####
	  Data_Trt_List[[nTrt]] <- Data_Trt
	  Data_Trt_Filt_List[[nTrt]] <- Data_Trt_Filt
	  
	}

## Pheno Mat List for traits
	Ph_Mat_list <- list()
	for(nTrt in 1:nTraits){
	  trait <- traits[nTrt]
	  Ph_Mat_0 <- reshape2::dcast(Strain ~ Env, value.var = trait,fun.aggregate =mean,data=Data_Trt_List[[nTrt]])
	 ##Rm NA
	   naInd <- which(is.na(Ph_Mat_0[,1]) | is.nan (Ph_Mat_0[,1]))
	  if(length(naInd)>0){Ph_Mat_1 <- Ph_Mat_0[-naInd,] }else{Ph_Mat_1 <- Ph_Mat_0[,]}
	 ## Rm Dup  
	  dupInd <- which(duplicated(Ph_Mat_1[,1]))
	  if(length(dupInd)>0){Ph_Mat <- Ph_Mat_1[-dupInd,-1] }else{Ph_Mat <- Ph_Mat_1[,-1]}
	  rownames(Ph_Mat) <-  Ph_Mat_1[,1]
	  Ph_Mat_list[[nTrt]] <- Ph_Mat
	}

  return(list(Ph_Mat_list,Data_Trt_List,Data_Trt_Filt_List))
}




####################################################### 

getMergedDataME <- function(phData,genoImp,TargetIDs){

 print("MergingData")

	 DT_1_List <- list()
	 DT_1_Filt_List <- list()

     Ph_Mat_list <- phData[[1]]
	 Data_Trt_List <- phData[[2]]
	 Data_Trt_Filt_List <- phData[[3]]

	 genoDat_List <- list() 
	 phenoDat_List <- list()
	 
	 nTraits <- length(Ph_Mat_list)

	for(nTrt in 1:nTraits){
	  
	  phData <- Ph_Mat_list[[nTrt]]
	  
	  rmID <- which(colnames(genoImp) %in% c("SNPID","Chrom","Position","REF","ALT"))
	  genoImpDF <- as.data.frame(t(genoImp[,-c(1:5)]))
	  colnames(genoImpDF) <- paste("ss",as.vector(as.data.frame(genoImp)[,"SNPID"]),sep="-")
	  
	  ### Merge Data
	  
	  Data <- merge(phData,genoImpDF,by=0)
	  dim(Data)
	 
	 
	  #### GenoData
	  genoCols <- grep("ss",colnames(Data))
	  genoDat <- as.matrix(apply(Data[,genoCols],2,as.numeric))
	  rownames(genoDat) <- Data[,1]
	  is.matrix(genoDat)
	  
	  anyNA(genoDat)
	  table(genoDat)
	  genoDat_List[[nTrt]] <- genoDat
	  
	  #### PhenoData
	  phCols <- c(2:(genoCols[1]-1))
	  phenoDat <- as.matrix(apply(Data[,phCols],2,as.numeric))
	  rownames(phenoDat) <- Data[,1]
	  is.matrix(phenoDat)
	  
	  phenoDat_List[[nTrt]] <- phenoDat
	  
	  ###
	  
	  StrainGeno <- rownames(genoDat)
	  Trt_Data <- Data_Trt_List[[nTrt]]
	  
	  ###
	  selInd <- which(Trt_Data$Strain %in% StrainGeno)
	  DT_1 <- Trt_Data[selInd,]
	  DT_1_List[[nTrt]] <- DT_1
	  
	  #############
	  
	  Trt_Data_Filt <- Data_Trt_Filt_List[[nTrt]]
	  
	  selInd2 <- which(Trt_Data_Filt$Strain %in% StrainGeno)
	  DT_1_Filt <- Trt_Data_Filt[selInd2,]
	  DT_1_Filt <- droplevels(DT_1_Filt)
	  
	  DT_1_Filt_List[[nTrt]] <- DT_1_Filt
	  
	
	##
	
	 if(nTrt ==1){
		print("Merge Done")
		# Check if merge was successful
		mergedIDs <- Data[,1]
		oriPhIDs <- rownames(phData)
		oriGenoIDs <- rownames(genoImpDF)
		
		missingInGeno <- setdiff(oriPhIDs,mergedIDs)
		missingInPheno <- setdiff(oriGenoIDs,mergedIDs)

		mergeStatus <- list(
			missingInGeno = missingInGeno,  # IDs present in Pheno but not in Geno
			missingInPheno = missingInPheno # IDs present in Geno but not in Pheno
		)

		# Handle merge failure gracefully
		if(length(mergedIDs) >1){
		 if(length(missingInGeno) > 0 || length(missingInPheno) > 0){
		  mergeSuccess <- TRUE
		  warning("Some IDs did not match between genotype and phenotype tables.")
		 }else{ 
		  mergeSuccess <- TRUE
		 }
		}else if(length(mergedIDs) <=1){
		 mergeSuccess <- FALSE
		 warning("IDs did not match between genotype and phenotype tables.")
		}
	 }
	
	}
	
	return(list(
        DT_1_Filt_List = DT_1_Filt_List, 
        genoDat_List = genoDat_List, 
        mergeStatus = mergeStatus,
        mergeSuccess = mergeSuccess
    ))
	
 
}





getPhenoDistbnPlots <- function(DT_1_Filt_List,TraitME,nTrt,EnvVar,outDirPath){

###### Distribution of Trait BLUEs & BLUPs across locations 
     
    DT_1_Filt <- DT_1_Filt_List[[nTrt]]
	trait <- TraitME
#### Trait BLUPs
 
		 
	DT_2B <- DT_1_Filt
	envColInd <- which(colnames(DT_2B) %in% EnvVar)
	
	colnames(DT_2B)[envColInd] <- "EnvVar"
	DT_2B$EnvVar <- as.factor(DT_2B$EnvVar)
	  
	print(table(DT_2B$EnvVar))
	
	nanInd <-   which(is.na(DT_2B[,trait]) | is.nan(DT_2B[,trait]))
	if(length(nanInd)>0){DT_2B <- DT_2B[-nanInd,]}
	
	minY <- min(DT_2B[,trait])-4
	maxY <- max(DT_2B[,trait])+4
	  
	plot3 <- ggplot2::ggplot(DT_2B, aes(x = EnvVar, y = get(trait),fill=EnvVar)) +
		geom_boxplot(position = position_dodge(width = 0.8), color = "black") +
		labs(x = "Environment", y = gsub("_"," ",trait))+
		#scale_fill_manual(values = c("North" = "gray","Central"="blue", "South" = "red")) +
		theme_minimal() +
		theme(axis.text.x = element_text(size=26,angle = 45, hjust = 1,face="bold",color = "black"),
			  axis.text.y= element_text(size=26,face="bold",color="black"),
			  panel.grid = element_blank(),
			  panel.grid.major = element_blank(),
			  panel.grid.minor = element_blank(),
			  axis.title.y = element_text(size = 26, face = "bold"),
			  axis.title.x = element_text(size = 26, face = "bold"),
			  legend.title = element_text(size = 26, face = "bold"),
			  legend.text = element_text(size = 26, face = "bold"))

     if(is.null(outDirPath) || outDirPath==""){
	   oFN <- paste(trait," Distribution.png",sep="")
	 }else{
       oFN <- paste(outDirPath,"/",trait," Distribution.png",sep="")
	 }
	 tryCatch({
             withCallingHandlers({
               png(oFN,width=1024,height=768,pointsize=20)
             }, warning = function(w){
               # This function will execute if a warning is issued
               # Capture the warning message
               warningMessage <- conditionMessage(w)
               print(paste("Warning captured:", warningMessage))
               
               # Invoke the default warning handler (optional)
               invokeRestart("muffleWarning")
             }, error=function(e) {
               print(paste("Error encountered:", e$message))
             })
          })
    
	 
	 print(plot3)
	 dev.off()

    return(plot3) 	 
	 
  }



getEnvData <- function(Coord_Data_Tab,startDate,endDate){
    
	Dat_Loc_Coords_Filter <- Coord_Data_Tab

	Dat_Env <- as.character(Dat_Loc_Coords_Filter[,"Location"])
    Dat_Count <- as.character(Dat_Loc_Coords_Filter[,"Country"])
	lat <- as.numeric(as.character(Dat_Loc_Coords_Filter[,"Lat"]))
	long <- as.numeric(as.character(Dat_Loc_Coords_Filter[,"Long"]))
	startDay <- rep(as.character(startDate),length(Dat_Env)) #as.vector(paste(yrNamesSpl,"-05-01",sep=""))
	endDay <- rep(as.character(endDate),length(Dat_Env)) #paste(yrNamesSpl,"-11-20",sep="")
		
       
    #EnvRtype::
    ### Get weather data for the loc coords within the time interval 

   

	env.data <- get_weather_terra(env.id = Dat_Env,lat = lat,
								  lon =long,start.day = startDay,
								  end.day = endDay, country = Dat_Count,parallel=FALSE)


    return(env.data)

}

###

getEnvKernel <- function(Env.Data,process=FALSE,Gaussian=FALSE){
   
    env.Dat <- Env.Data
	
	
	if(process==FALSE){
	   
		var3 <- c("T2M","T2M_MAX","T2M_MIN","PRECTOT","WS2M","RH2M","T2MDEW","ALLSKY_SFC_LW_DWN","ALLSKY_SFC_SW_DWN")
		EC.Dat = EnvRtype::W_matrix(env.data = env.Dat,env.id="env", var.id = var3) 
		KE <- list(W = EnvRtype::env_kernel(env.data = EC.Dat,gaussian=Gaussian)[[2]])
    }else if(process==TRUE){
	
		prData <- processWTH(env.data = env.Dat)
		var4 <- c("T2M","T2M_MAX","T2M_MIN","PRECTOT","WS2M","RH2M","T2MDEW","ALLSKY_SFC_LW_DWN","ALLSKY_SFC_SW_DWN","RTA","VPD","SPV","ETP","PETP","GDD","FRUE","T2M_RANGE")
			
		EC.Dat.Pr = EnvRtype::W_matrix(env.data = prData,env.id="env", var.id = var4) 
		rmECVar <- which(apply(EC.Dat.Pr,2,function(x) length(which(x %in% NaN)))!=0)
		EC.Dat.Pr.Filt <- EC.Dat.Pr[,-rmECVar]

		KE = list(W = env_kernel(env.data = EC.Dat.Pr.Filt,gaussian=Gaussian)[[2]])
	}
	
	return(KE)
   }
	
# ### Based on four variables

# var2 = c("PRECTOT","T2M","ALLSKY_SFC_SW_DWN","RH2M")
# EC.Dat = W_matrix(env.data = env.data.Dat,env.id="env", var.id = var2) 
# KE.Raw <- list(W = env_kernel(env.data = EC.Dat,gaussian=FALSE)[[2]])


plotEnvRel <- function(KE,outDirPath){
    #dev.off()
	#### Heatmap of Raw Weather Data  ##key.par=list(mar=c(1,4,2,1))
	par(oma = c(1, 1, 1, 1), mar = c(5, 4, 4, 2) + 0.1) # Adjust margins to avoid the 'pin' issue
	Hmp_Plot <- gplots::heatmap.2(KE$W,dendrogram="row",Colv=NA,col=bluered(75),scale="none",margins=c(10,10),key=TRUE,keysize=0.8,key.title="Env Relationship",
			  symm=TRUE,key.par=list(mar=c(5,1,1,1)),cexRow=1.5,cexCol=1.5,trace='none')

    OFN <- paste(outDirPath,"/","Environmental_Relationship.png",sep="")
	
    png(OFN,width=1024,height=768,pointsize=20)
    print(Hmp_Plot)
	Sys.sleep(5)
	dev.off()
    return(Hmp_Plot)

}



###

syncEnvPhenoDat <- function(KE,LocCoord,OtherLoc){

 ke <- KE
 # Create a named vector to map abbreviations to full names
  if(OtherLoc==TRUE){
	  level_mapping <- setNames(as.character(LocCoord[,"OtherLocName"]),as.character(LocCoord[,"Location"]))
	  colnames(ke$W) <- (level_mapping[colnames(ke$W)])
	  rownames(ke$W) <- (level_mapping[rownames(ke$W)])
  }
  
  return(ke)
 }

###

 writeCVOutTable <- function(CVROut,type,outDirPath){
    
    if(type=="ST"){
      oFN <-  paste(outDirPath,"/SingleTrait_CrossValidation_Ouput.txt",sep="")
    }else if(type=="MT"){
      oFN <-  paste(outDirPath,"/MultiTrait_CrossValidation_Ouput.txt",sep="") 
    }else if (type=="ME"){
      oFN <-  paste(outDirPath,"/MultiEnv_CrossValidation_Ouput.txt",sep="") 
    }
    
    write.table(CVROut,oFN,quote=F,sep="\t")
 }


 
 writeGPOutTable <- function(GPOut,type,outDirPath){
    
    if(type=="ST"){
      oFNTr <-  paste(outDirPath,"/SingleTrait_GP_Ouput_TrainingData.txt",sep="")
	  oFNTgt <-  paste(outDirPath,"/SingleTrait_GP_Ouput_TargetData.txt",sep="")
    }else if(type=="MT"){
      oFNTr <-  paste(outDirPath,"/MultiTrait_GP_Ouput_TrainingData.txt",sep="") 
	  oFNTgt <- paste(outDirPath,"/MultiTrait_GP_Ouput_TargetData.txt",sep="") 
    }
	
    
    write.table(GPOut[[1]],oFNTr,quote=F,sep="\t",row.names=FALSE)
	
	if(!is.null(GPOut[[2]])){
	 write.table(GPOut[[2]],oFNTgt,quote=F,sep="\t",row.names=FALSE)
    }
 }
 
###




fixRefMismatches <- function(GenoTable_In, sampleInd){ 

	message("Input dimensions: ", paste(dim(GenoTable_In), collapse = " x "))

	## Get column indices for CHROM, POS, REF, ALT (both .x and .y)
	InfoInd <- unlist(lapply(c("CHROM","POS","REF","ALT"), function(x) grep(x, colnames(GenoTable_In))))
	RefxInd <- InfoInd[5]
	RefyInd <- InfoInd[6]
	AltxInd <- InfoInd[7]
	AltyInd <- InfoInd[8]
	colnames(GenoTable_In)[c(RefxInd,AltxInd)] <- c("REF.x","ALT.x")

	# Identify various match/mismatch types
	REFMatches_a1_a4_Ind <- which(GenoTable_In[,RefxInd] == GenoTable_In[,RefyInd])
	REFMatches_ALT_a1_a4_Ind <- which(GenoTable_In[,RefxInd] == GenoTable_In[,AltyInd])
	ALTMatches_REF_a1_a4_Ind <- which(GenoTable_In[,AltxInd] == GenoTable_In[,RefyInd])
	REF_ALT_Swap_a1_a4_Ind <- intersect(REFMatches_ALT_a1_a4_Ind, ALTMatches_REF_a1_a4_Ind)

	message("REF matches: ", length(REFMatches_a1_a4_Ind))
	message("REF == ALT.y matches: ", length(REFMatches_ALT_a1_a4_Ind))
	message("ALT == REF.y matches: ", length(ALTMatches_REF_a1_a4_Ind))
	message("REF/ALT swaps needed: ", length(REF_ALT_Swap_a1_a4_Ind))

	# Identify mismatches for filtering
	REFMisMatches_a1_a4_Ind0 <- which(GenoTable_In[,RefxInd] != GenoTable_In[,RefyInd])
	REFMatches_Other_a1_a4_Ind <- setdiff(REFMisMatches_a1_a4_Ind0, ALTMatches_REF_a1_a4_Ind)

	message("Total REF mismatches: ", length(REFMisMatches_a1_a4_Ind0))
	message("Non-swap mismatches: ", length(REFMatches_Other_a1_a4_Ind))

	## Fix REF/ALT mismatches
	GenoTable_filt_mod <- GenoTable_In
	swapCorrectedInd <- c()
   
    if(length(REF_ALT_Swap_a1_a4_Ind)>0){
	# Swap REF/ALT fields
	tmpRefToAlt <- GenoTable_filt_mod[REF_ALT_Swap_a1_a4_Ind, AltxInd]
	GenoTable_filt_mod[REF_ALT_Swap_a1_a4_Ind, AltxInd] <- GenoTable_filt_mod[REF_ALT_Swap_a1_a4_Ind, RefxInd]
	GenoTable_filt_mod[REF_ALT_Swap_a1_a4_Ind, RefxInd] <- tmpRefToAlt

	# Genotype re-encoding
	
	swap_genotypes <- function(gt) {
		gt <- gsub("0 / 0", "BB", gt)
		gt <- gsub("1 / 1", "0 / 0", gt)
		gt <- gsub("BB", "1 / 1", gt)
		gt <- gsub("1 / 0", "AB", gt)
		gt <- gsub("0 / 1", "1 / 0", gt)
		gt <- gsub("AB", "1 / 0", gt)
		return(gt)
	}
	
	Gt_for_Swap <- GenoTable_filt_mod[REF_ALT_Swap_a1_a4_Ind, sampleInd]
	Gt_Swapped <- apply(Gt_for_Swap, 2, swap_genotypes)
	GenoTable_filt_mod[REF_ALT_Swap_a1_a4_Ind, sampleInd] <- Gt_Swapped

    REF_ALT_Swap_a1_a4_Corr_Ind <- (which(GenoTable_filt_mod[REF_ALT_Swap_a1_a4_Ind,"REF.x"] == GenoTable_filt_mod[REF_ALT_Swap_a1_a4_Ind,"REF.y"]))

    message("REF/ALT swaps corrected: ", length(REF_ALT_Swap_a1_a4_Corr_Ind))

    swapCorrectedInd <- REF_ALT_Swap_a1_a4_Ind[REF_ALT_Swap_a1_a4_Corr_Ind]
    
	}

	## Strand flips (complementary base matching)
	flipInd <- which(
		(GenoTable_filt_mod[,RefxInd]=="A" & GenoTable_filt_mod[,RefyInd]=="T") |
		(GenoTable_filt_mod[,RefxInd]=="T" & GenoTable_filt_mod[,RefyInd]=="A") |
		(GenoTable_filt_mod[,RefxInd]=="C" & GenoTable_filt_mod[,RefyInd]=="G") |
		(GenoTable_filt_mod[,RefxInd]=="G" & GenoTable_filt_mod[,RefyInd]=="C")
	)
	message("Strand flip candidates: ", length(flipInd))
	
   flips_corrected_ind <- c()	
	
   if(length(flipInd)>0){	
		
	FlipAlleleMat_1 <- GenoTable_filt_mod[flipInd,]
	FlipAlleleMat_1[,"REF.x"] <- chartr("TAGC", "ATCG", FlipAlleleMat_1[,"REF.x"])
	FlipAlleleMat_1[,"ALT.x"] <- chartr("TAGC", "ATCG", FlipAlleleMat_1[,"ALT.x"])
	GenoTable_filt_mod[flipInd,] <- FlipAlleleMat_1
	

    flips_corr_Ind <- (which(GenoTable_filt_mod[flipInd,"REF.x"] == GenoTable_filt_mod[flipInd,"REF.y"])) 
	message("Flips corrected: ", length(flips_corr_Ind))
		
	
	flips_remng_ind <- flipInd[setdiff(seq_len(length(flipInd)),flips_corr_Ind)]
    flips_corrected_ind <- flipInd[flips_corr_Ind]

   }
   
	## Flip-Swap
    RefMismatchInd_for_FlSw <- which(GenoTable_filt_mod[,RefxInd] != GenoTable_filt_mod[,RefyInd])
    flipSwapInd <- setdiff(RefMismatchInd_for_FlSw,unique(c(swapCorrectedInd,flips_corrected_ind)))
		
	message("Flip-swap candidates: ", length(flipSwapInd))
 
   refmatchIndFlipSwap <- c()
   if(length(flipSwapInd)>0){

	AltCompBaseMat_1 <- GenoTable_filt_mod[flipSwapInd,]
	
	TmpFlSwp_in_REF <- AltCompBaseMat_1[,"REF.x"]
	TmpFlSwp_in_ALT <- AltCompBaseMat_1[,"ALT.x"]
	
			
	AltCompBaseMat_1[,"REF.x"] <- chartr("TAGC", "ATCG", AltCompBaseMat_1[,"REF.x"])
	AltCompBaseMat_1[,"ALT.x"] <- chartr("TAGC", "ATCG", AltCompBaseMat_1[,"ALT.x"])
	
	###	
		
	AltCompBaseMat_2 <- AltCompBaseMat_1
	
	##
	tmpNt <- AltCompBaseMat_2[,"REF.x"]
	AltCompBaseMat_2[,"REF.x"] <- AltCompBaseMat_2[,"ALT.x"]
	AltCompBaseMat_2[,"ALT.x"] <- tmpNt
	
    ## keep only those flip-swap markers that match the new ref 
	refmatchIndFlipSwap <- which(AltCompBaseMat_2[,"REF.x"] == AltCompBaseMat_2[,"REF.y"])
	rmFlipSwapInd <- setdiff(seq_len(nrow(AltCompBaseMat_2)), refmatchIndFlipSwap)
	
	##	
	AltCompBaseMat_2[rmFlipSwapInd,"REF.x"] <- TmpFlSwp_in_REF[rmFlipSwapInd]
	AltCompBaseMat_2[rmFlipSwapInd,"ALT.x"] <- TmpFlSwp_in_ALT[rmFlipSwapInd]
	
	Gt_FlipSwapped <- apply(AltCompBaseMat_2[refmatchIndFlipSwap,sampleInd], 2, swap_genotypes)
	AltCompBaseMat_2[refmatchIndFlipSwap,sampleInd] <- Gt_FlipSwapped
		
	GenoTable_filt_mod[flipSwapInd,] <- AltCompBaseMat_2

    flipswap_corr_Ind <- (which(GenoTable_filt_mod[flipSwapInd,"REF.x"] == GenoTable_filt_mod[flipSwapInd,"REF.y"])) 
	message("Flipswaps corrected Ref: ", length(flipswap_corr_Ind))
    }

	# Remove mismatches still present after harmonization
	
	# Remove mismatches still present after harmonization
	flipswapMismatchesRmInd <- which(GenoTable_filt_mod[,"REF.x"] != GenoTable_filt_mod[,"REF.y"])
	message("Remaining REF mismatches after all corrections: ", length(flipswapMismatchesRmInd))
    if(length(flipswapMismatchesRmInd) >0){
	  GenoTable_Out <- GenoTable_filt_mod[-flipswapMismatchesRmInd,]
	}else{
	  GenoTable_Out <- GenoTable_filt_mod
	}
		
	# After fixing mismatches, report summary
	total_snps <- nrow(GenoTable_In)
	kept_snps <- nrow(GenoTable_Out)
	#removed_snps <- length(flipswapMismatchesRmInd)
	removed_snps <- (total_snps-kept_snps)
	n_swap <- length(REF_ALT_Swap_a1_a4_Ind)
	n_flip <- length(flipInd)
	#n_flipswap <- length(flipSwapInd)
	n_flipswap <- length(refmatchIndFlipSwap)
	n_match <- length(REFMatches_a1_a4_Ind)

	meta_info <- list(
		"Total SNPs input" = total_snps,
		"REF matches (kept as-is)" = n_match,
		"REF/ALT swapped" = n_swap,
		"Strand flipped" = n_flip,
		"Flip-swapped" = n_flipswap,
		"Remaining mismatches removed" = removed_snps,
		"SNPs in final output" = kept_snps
	)

	message("=== Harmonization Summary ===")
	for (key in names(meta_info)) {
	  message(sprintf("%-35s : %d", key, meta_info[[key]]))
	}

	return(list(
	  GenoTable_Harmonized = GenoTable_Out,
	  Harmonization_Report = meta_info
	))

}

##### 


### 

getAGPVCF_Data <- function(AGP_Pop_Geno_Filt){

AGP_Pop_Geno_Filt$CHROM <- unlist(lapply(strsplit(rownames(AGP_Pop_Geno_Filt),"_"),function(x) x[4]))
AGP_Pop_Geno_Filt$POS <- unlist(lapply(strsplit(rownames(AGP_Pop_Geno_Filt),"_"),function(x) x[5]))
AGP_Pop_Geno_Filt$REF <- unlist(lapply(strsplit(rownames(AGP_Pop_Geno_Filt),"_"),function(x) x[6]))
AGP_Pop_Geno_Filt$ALT <- unlist(lapply(strsplit(rownames(AGP_Pop_Geno_Filt),"_"),function(x) x[7]))
AGP_Pop_Geno_Filt$ChrPosV1 <- paste(AGP_Pop_Geno_Filt$CHROM,AGP_Pop_Geno_Filt$POS,sep="-")

####

BARC_markerIDs <- grep("BARC",rownames(AGP_Pop_Geno_Filt),value=TRUE)
BARC_markerIDsInd <- grep("BARC",rownames(AGP_Pop_Geno_Filt)) 
trt_markerIDs <- rownames(AGP_Pop_Geno_Filt)[c((BARC_markerIDsInd[length(BARC_markerIDsInd)]+1):length(rownames(AGP_Pop_Geno_Filt)))]
trt_markerIDsInd <- c((BARC_markerIDsInd[length(BARC_markerIDsInd)]+1):length(rownames(AGP_Pop_Geno_Filt)))

### Extract INFO Cols in a1.v1 

INFO_Cols1 <- as.data.frame(do.call(rbind,lapply(strsplit(BARC_markerIDs,"_"),function(x) x[c(4:7)])))
colnames(INFO_Cols1) <- c("CHROM","POS","REF","ALT")
INFO_Cols1$ChrPosV1 <- paste(INFO_Cols1$CHROM,INFO_Cols1$POS,sep="-") 

INFO_Cols <- as.data.frame(do.call(rbind,lapply(strsplit(BARC_markerIDs,"_"),function(x) x[c(4:7)])))
colnames(INFO_Cols) <- c("CHROM","POS","REF","ALT")
INFO_Cols$ChrPosV1 <- paste(INFO_Cols$CHROM,INFO_Cols$POS,sep="-")


###
rownames(AGP_Pop_Geno_Filt)[c(length(rownames(AGP_Pop_Geno_Filt))-1,length(rownames(AGP_Pop_Geno_Filt)))]
AGP_Pop_Geno_Filt[trt_markerIDsInd,1:5]

AGP_Pop_Geno_Filt_Mod <- merge(INFO_Cols1,AGP_Pop_Geno_Filt,by="ChrPosV1")
colnames(AGP_Pop_Geno_Filt_Mod)[1] <- "CHROM.POS"

#### ssIDs are not provided in the AGP Genotype File. ssIDs are extracted from NUST BARCSoySNP6K  
#### data.
#### Read InfoCols from NUST_Geno.vcf BARCSoySNP6K 

infileVCF <- "NUST_Geno.vcf"
# Set the file path to the VCF file
vcf_file <- infileVCF


# Open a connection to the VCF file and skip the meta info lines
vcf_conn <- file(vcf_file, open = "r")
header <- c()
while (TRUE) {
  line <- readLines(vcf_conn, n = 1)
  if (startsWith(line, "##")) {
    header<- c(header,line)
    next
  } else {
    # Once we reach the information row, break out of the loop
    info_row <- line
    break
  }
}

# Read in the data in the VCF file, starting from the information row
NUST_Geno_vcf_data <- read.table(vcf_conn, header = FALSE)
close(vcf_conn)

# Print the information row and the first few rows of the VCF data
colnames(NUST_Geno_vcf_data) <- unlist(strsplit(info_row,"\t"))
#head(NUST_Geno_vcf_data) 

colnames(NUST_Geno_vcf_data)[1]<- "CHROM"

#####

NUST_Geno_IDs <- NUST_Geno_vcf_data[,"ID"]

NUST_Geno_vcf_data <- droplevels(NUST_Geno_vcf_data)

chr9Ind <- which(as.numeric(NUST_Geno_vcf_data$CHROM) <10)
chr10Ind <- which(as.numeric(NUST_Geno_vcf_data$CHROM) >=10)

NUST_Geno_vcf_data$CHROM[chr9Ind] <- paste("Gm0",as.numeric(NUST_Geno_vcf_data$CHROM)[chr9Ind],sep="")
NUST_Geno_vcf_data$CHROM[chr10Ind] <- paste("Gm",NUST_Geno_vcf_data$CHROM[chr10Ind],sep="")
NUST_Geno_vcf_data$ChrPosV1 <- paste(NUST_Geno_vcf_data$CHROM,NUST_Geno_vcf_data$POS,sep="-") 

### Merge NUSTGenoVCF, INFOCols

INFO_Cols_V1 <- merge(INFO_Cols,NUST_Geno_vcf_data,by="ChrPosV1",all.x=TRUE)

### 

REF_Match <- unlist(lapply(c(1:nrow(INFO_Cols_V1)),function(x) if(INFO_Cols_V1[x,"REF.x"]== INFO_Cols_V1[x,"REF.y"]){1}else{0}))
ALT_Match <- unlist(lapply(c(1:nrow(INFO_Cols_V1)),function(x) if(INFO_Cols_V1[x,"ALT.x"]== INFO_Cols_V1[x,"ALT.y"]){1}else{0}))

length(REF_Match)
length(ALT_Match)

INFO_Cols_Mod <- INFO_Cols_V1[,c("CHROM.x","POS.x","ID","REF.x","ALT.x")] 
colnames(INFO_Cols_Mod) <- c("CHROM","POS","ID","REF","ALT")
QUAL <- rep(".",nrow(INFO_Cols_Mod))
FILTER <- rep("PASS",nrow(INFO_Cols_Mod))
INFO <- rep(".",nrow(INFO_Cols_Mod))
FORMAT <- rep("GT",nrow(INFO_Cols_Mod))

INFO_Cols_Tab <- cbind.data.frame(INFO_Cols_Mod,QUAL,FILTER,INFO,FORMAT)
INFO_Cols_Tab$`CHROM.POS` <- paste(INFO_Cols_Tab$CHROM,INFO_Cols_Tab$POS,sep="-")

####
### Create INFO Cols Tab from 

AGP_Pop_Geno_Filt_VCF <- merge(INFO_Cols_Tab,AGP_Pop_Geno_Filt_Mod,by="CHROM.POS")

rmColInd <- grep("\\.[xy]",colnames(AGP_Pop_Geno_Filt_VCF))
if(length(rmColInd) >0){ rmColIndx <- c(1,rmColInd)}else{rmColIndx <- 1}

AGP_Pop_Geno_Filt_VCF$POS <- as.numeric(AGP_Pop_Geno_Filt_VCF$POS)
AGP_Pop_Geno_Filt_VCF_Mod0 <- AGP_Pop_Geno_Filt_VCF[order(AGP_Pop_Geno_Filt_VCF$CHROM,AGP_Pop_Geno_Filt_VCF$POS),-rmColIndx]
print(dim(AGP_Pop_Geno_Filt_VCF_Mod0))


### Scan table for additional ALT alleles and add to ALT Field
InfoCols <- colnames(INFO_Cols_Tab)
 
scan_addALT <- function(AGP_Pop_Geno_Filt_VCF_Mod,InfoCols,nR){
	
	GenoVec <- unlist(AGP_Pop_Geno_Filt_VCF_Mod[nR,])
	GenoVecMod <- (GenoVec)
	samples <- setdiff(colnames(AGP_Pop_Geno_Filt_VCF_Mod),InfoCols)
	sampleColIndx2 <- which(colnames(AGP_Pop_Geno_Filt_VCF_Mod) %in% samples)
	
	markerVals0 <-levels(factor(GenoVec[sampleColIndx2]))
	markerVals0ModInd <- grep("/",markerVals0)
	
	if(length(markerVals0ModInd)>0){ markerVals0Mod_1 <- markerVals0[-markerVals0ModInd]}else{markerVals0Mod_1 <- markerVals0}
	
	markerVals0Mod0 <- grep("/",markerVals0,value=TRUE)
	if(length(markerVals0Mod0) >0){
	  markerVals0Mod <- gsub(" ","",markerVals0Mod0)
	  markerVals0Mod_2 <- unlist(lapply(markerVals0Mod,function(x) unlist(strsplit(x,"/"))))
	}else{markerVals0Mod_2 <- NULL}
	markerVals <- levels(factor(c(markerVals0Mod_1,markerVals0Mod_2)))
	
	markersTrueSet <- c(GenoVec[c("REF","ALT")],"FAIL")
	addtnMarkerStates <- setdiff(markerVals,markersTrueSet)
    if(length(addtnMarkerStates) >0 ){GenoVecMod["ALT"] <- paste(GenoVecMod["ALT"],paste(addtnMarkerStates,collapse=","),sep=",")}
    
	return(GenoVecMod)
}

 AGP_Pop_Geno_Filt_VCF_Mod <- do.call(rbind.data.frame,lapply(1:nrow(AGP_Pop_Geno_Filt_VCF_Mod0),function(x) scan_addALT(AGP_Pop_Geno_Filt_VCF_Mod0,InfoCols,x)))
 colnames(AGP_Pop_Geno_Filt_VCF_Mod) <- colnames(AGP_Pop_Geno_Filt_VCF_Mod0)

##### Translate allelic code to numeric code
InfoCols <- colnames(INFO_Cols_Tab)
samples <- setdiff(colnames(AGP_Pop_Geno_Filt_VCF_Mod),InfoCols)
sampleColIndx2 <- which(colnames(AGP_Pop_Geno_Filt_VCF_Mod) %in% samples)
RefIndx <- which(colnames(AGP_Pop_Geno_Filt_VCF_Mod) %in% "REF")
AltIndx <- which(colnames(AGP_Pop_Geno_Filt_VCF_Mod) %in% "ALT")

# Define a function to translate genotype codes
translate_genotype_vcf_num <- function(genotype,sampleColIndx2,RefIndx,AltIndx){
  genotypeMod <- genotype
  HomIndx <- grep("/",genotypeMod[sampleColIndx2],invert=TRUE)
  HetIndx <- grep("/",genotypeMod[sampleColIndx2],invert=FALSE)
 
  ## FAIL
  genotypeMod[sampleColIndx2] <- gsub("FAIL","\\./\\.",genotypeMod[sampleColIndx2])
  
  ## REF
  genotypeMod[sampleColIndx2] <- gsub(as.character(genotypeMod[RefIndx]),"0",genotypeMod[sampleColIndx2])
  genotypeMod[sampleColIndx2][HomIndx] <- gsub("0","0/0",genotypeMod[sampleColIndx2][HomIndx])
  
  
  ## ALT 
  if(length(grep(",",genotypeMod[AltIndx]))>0){
     AltState <- unlist(strsplit(as.character(genotypeMod[AltIndx]),",")[[1]])
  }else{AltState <- genotypeMod[AltIndx]} 
  
  AltState <- gsub(" ","",AltState)
  
  for(nAlt in 1:length(AltState)){
  #genotypeMod[sampleColIndx2] <- gsub(genotypeMod[AltIndx],"1",genotypeMod[sampleColIndx2])
   genotypeMod[sampleColIndx2] <- gsub(AltState[nAlt],as.character(nAlt),genotypeMod[sampleColIndx2])
  }
  for(nAlt in 1:length(AltState)){
   genotypeMod[sampleColIndx2][HomIndx] <- gsub(as.character(nAlt),paste(as.character(nAlt),"/",as.character(nAlt),sep=""),genotypeMod[sampleColIndx2][HomIndx])
  }
  
  genotypeMod[sampleColIndx2][HetIndx] <- gsub(" ","",genotypeMod[sampleColIndx2][HetIndx])
  genotypeMod
}

# # translate_genotype_vcf_num(AGP_Pop_Geno_Filt_VCF_Mod[1,],sampleColIndx2,RefIndx,AltIndx)
# vcf_data_num <- AGP_Pop_Geno_Filt_VCF_Mod
# for(x in 1:nrow(AGP_Pop_Geno_Filt_VCF_Mod)){ 
 # vcf_data_num[x,] <- translate_genotype_vcf_num(AGP_Pop_Geno_Filt_VCF_Mod[x,],sampleColIndx2,RefIndx,AltIndx)
# }

### Translate genotypes for all samples into numeric code

vcf_data_num <- do.call(rbind,lapply(c(1:nrow(AGP_Pop_Geno_Filt_VCF_Mod)),function(x)translate_genotype_vcf_num(AGP_Pop_Geno_Filt_VCF_Mod[x,],sampleColIndx2,RefIndx,AltIndx))) # Translate genotypes
vcf_data_num$CHROM <- as.factor(vcf_data_num$CHROM)
vcf_data_num$POS <- as.numeric(vcf_data_num$POS)

vcf_data_num_sort <- vcf_data_num[order(vcf_data_num$CHROM,vcf_data_num$POS),]
print(dim(vcf_data_num_sort))

print(table(apply(vcf_data_num_sort[,sampleColIndx2],2,as.character)))

### Write complete VCF 
#### AGP Genotyping Plate 


vcf_data <- vcf_data_num_sort
colCHR <- grep("CHR",colnames(vcf_data))
colFmt <- grep("FORMAT",colnames(vcf_data))
AGP_Geno_Data <- vcf_data

###Filter Markers 
### Filt 1: Rm markers with NA IDs
Filt1_Ind <- which(is.na(AGP_Geno_Data[,"ID"]))
if(length(Filt1_Ind)>0){AGP_Geno_Data_Out_Filt1 <- AGP_Geno_Data[-Filt1_Ind,]}else{AGP_Geno_Data_Out_Filt1 <- AGP_Geno_Data}

### Filt2 Rm markers with duplicated IDs
Filt2_Ind <- which(duplicated(AGP_Geno_Data_Out_Filt1[,"ID"]))
if(length(Filt2_Ind)>0){AGP_Geno_Data_Out_Filt2 <- AGP_Geno_Data_Out_Filt1[-Filt2_Ind,]}else{AGP_Geno_Data_Out_Filt2 <- AGP_Geno_Data_Out_Filt1}
AGP_Geno_Data_Out_Filt2$CHROM <- gsub("Gm[0]*","",AGP_Geno_Data_Out_Filt2$CHROM)

scaffoldInd <- grep("scaffold",AGP_Geno_Data_Out_Filt2$CHROM)
if(length(scaffoldInd)>0){AGP_Geno_Data_Out_Filt3 <- AGP_Geno_Data_Out_Filt2[-scaffoldInd,]}else{AGP_Geno_Data_Out_Filt3 <- AGP_Geno_Data_Out_Filt2}
 
 print(length(samples))
 
 print(dim(AGP_Geno_Data_Out_Filt3))


 ###

 return(AGP_Geno_Data_Out_Filt3)
}


#######

# DT_1_Filt_List <-  DT_Filt_List()
# genoDat_List <- genoDat_List()
# traits <- TraitME()
# KG=NULL 
# KE=NULL 
# KMethod= KGMethod() 
# FitEnvModels= fitEnvCovs()
# fixedME=fixME()
# envVar=varEnv()
# IDColsME = IDColsME()
# LocME=LocationME()
# YrME=YearME()


getMEPred <- function(DT_1_Filt_List,genoDat_List,traits,KG=NULL,KE=NULL,KMethod="Linear",FitEnvModels=FALSE,fixedME=fixME,envVar=varEnv,IDColsME,LocME=LocationME,YrME=YearME){

 nTraits <- length(traits)
 GK_Pred_Trt <- list()
 
 for(nTrt in 1:nTraits){
 
  DT_1 <- DT_1_Filt_List[[nTrt]]
  genoDat <- genoDat_List[[nTrt]]
  trait <- traits[nTrt]
 
   if(LocME == "All"){
		DT_1A <- DT_1
  }else if(LocME != "All"){
	    locInd <- which(DT_1$Loc %in% LocME)
		DT_1A <- DT_1[locInd,]
  } 
 
	 if(YrME =="All"){ 
		DT_1B <- DT_1A
	 }else if(YrME != "All"){ 
		yrInd <- which(DT_1A$Year %in% YrME)
		DT_1B <- DT_1A[yrInd,] 
	 }

  
  DT_2 <- DT_1B
  dim(DT_2)
  
  DT_2$Loc <- as.factor(DT_2$Loc) 
  DT_2$Location <- DT_2$Loc
  Loc <- levels(factor(DT_2$env))
  
  nanInd <-   which(is.nan(DT_2[,trait]))
  if(length(nanInd)>0){DT_2 <- DT_2[-nanInd,]}
  
  DT_2 <- droplevels(DT_2)
  
 #EnvVar <- "Loc"
 
  EnvVar <- envVar
  LineID <- "Strain"
  Trait <- trait

### Set Env and Trait Value Columns   

  selColInd <- match(c(EnvVar,LineID,Trait),colnames(DT_2))
  selIDColInd <- match(c(EnvVar,LineID),IDColsME)
  
  colnames(DT_2)[selColInd] <- c("env","gid","value") 
  loc <- levels(factor(DT_2$Loc))
  
  IDColsMEMod <- IDColsME
  IDColsMEMod[selIDColInd] <- c("env","gid")
  
  Fixed= fixedME
  ke <- KE

 IDColsMEList <- list(IDColsME,IDColsMEMod)
 names(IDColsMEList) <- c("IDCols","IDColsMod")
 
 
 fitMEModels_Predictions <- function(DT,genoDat,strainGeno,KG=NULL,KE=NULL,method,fitEnvModels=FALSE,FixedTerm=Fixed,IDColsList=IDColsMEList){ 
  
### Prepare Data for CV
  
  DT_2A <- DT
  DT_2B <- DT
     
  dim(DT_2B)
  DT_2B <- droplevels(DT_2B)
  
  Y <- DT_2B[,c("env","gid","value")]
  
  y <- "value"
  gid <- "gid"
  env <- "env"
  
  X <- genoDat
  
 ### Here IDCols is the vector with 'gid', 'env' and 'value'
 
  IDCols <- IDColsList$`IDColsMod`
  
 ### IDColsMod is the vector with the original IDs  for output
  IDColsMod <- IDColsList$`IDCols`
  
 ###
  
  if(!is.null(KG)){
    method <- NULL
  }
  
  Fixed <- FixedTerm
  
  if(fitEnvModels==FALSE & is.null(KE) & !is.null(KG) & is.null(method)){
    
    ## Creating kernel models with EnvRtype::get_kernel
    
    system.time({
      MM = EnvRtype::get_kernel(K_G = KG, y=y, gid = gid, env = env, data = DT_2B, model = "MM")
    })
    
    system.time({
      MDs = EnvRtype::get_kernel(K_G = KG, y=y, gid = gid, env = env, data = DT_2B, model = "MDs")
    })
    
    ### Fit heterogeneous variance using BGGE    
    
    MDe <- get_kernel_MDe(Y,KG,KE,intercept.random=FALSE,dimension_KE=NULL)

    fixed= model.matrix(~0+env,DT_2B)
    
    system.time({
      fit_MM= EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MM, fixed=fixed)
    })
    
    
    system.time({
      fit_MDs= EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MDs, fixed=fixed)
    })
    
    
    y_MDe <- DT_2B[,"value"]
    NE <- table(DT_2B$env)
    
    system.time({
      fit_MDe <- BGGE(y_MDe,K=MDe,XF=fixed,ne=NE)
    })
    
    digits <- 3
    VarComp = Vcomp.BGGE(model = fit_MDe, env = Y$env, 
                         gid = Y$gid, digits = digits)
    
    fit_MDe_Out = list(yHat = fit_MDe$yHat, varE = fit_MDe$varE, random = fit_MDe$K, 
                       BGGE = fit_MDe, VarComp = VarComp)
    
    corMM_LOT_CV <- cor(fit_MM$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"])
    corMDs_LOT_CV <- cor(fit_MDs$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"])
    corMDe_LOT_CV <- cor(fit_MDe_Out$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"])
    
    varMM_LOT_CV <- fit_MM$VarComp
    varMDs_LOT_CV <- fit_MDs$VarComp
    varMDe_LOT_CV <- fit_MDe_Out$VarComp
   
  }else if(fitEnvModels ==FALSE & is.null(KE) & is.null(KG) & !is.null(method)){
    if(method=="GB"){
      ## Creating kernel models with EnvRtype::get_kernel
      
      system.time({
        MM_GB = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GB",dimension_KE=NULL)
      })
      
      system.time({
        MDs_GB =get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GB",dimension_KE=NULL)
      })
      
      
      system.time({
        MDe_GB <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GB",dimension_KE=NULL)
        
      })
      
      fixed=model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_MM_GB=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MM_GB, fixed=fixed)
      })
      
      
      system.time({
        fit_MDs_GB=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MDs_GB, fixed=fixed)
      })
	  
      
      ###Fit heterogeneous variance using BGGE    
      
      y_MDe <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      system.time({
        fit_MDe_GB <- BGGE::BGGE(y_MDe,K=MDe_GB,XF=fixed,ne=NE)
      })
      
      digits <- 3
      VarComp = Vcomp.BGGE(model = fit_MDe_GB, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      
      fit_MDe_GB_Out = list(yHat = fit_MDe_GB$yHat, varE = fit_MDe_GB$varE, random = fit_MDe_GB$K, 
                            BGGE = fit_MDe_GB, VarComp = VarComp)
      
      
      corMM_LOT_CV <- cor(fit_MM_GB$yHat,DT_2A[,"value"])
      corMDs_LOT_CV <- cor(fit_MDs_GB$yHat,DT_2A[,"value"])
      corMDe_LOT_CV <- cor(fit_MDe_GB_Out$yHat,DT_2A[,"value"])
      
      varMM_LOT_CV <- fit_MM_GB$VarComp
      varMDs_LOT_CV <- fit_MDs_GB$VarComp
      varMDe_LOT_CV <- fit_MDe_GB_Out$VarComp
          
   
      fit_MM_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_MM_GB$yHat)
      fit_MDs_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_MDs_GB$yHat)
      fit_MDe_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_MDe_GB_Out$yHat)
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
   
    
    }
	if(method=="GK"){
      ## Creating kernel models with EnvRtype::get_kernel
      
      system.time({
        MM_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GK",dimension_KE=NULL)
      })
      
      system.time({
        MDs_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GK",dimension_KE=NULL)
      })
      
      ### Fit heterogeneous variance using BGGE    
      system.time({
        MDe_GK <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GK",dimension_KE=NULL)
        
      })
      
####      
      
      fixed=model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_MM_GK=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MM_GK, fixed=fixed)
      })
      
      
      system.time({
        fit_MDs_GK=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MDs_GK, fixed=fixed)
      })
      
      ### MDe
      
      y_MDe <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      system.time({
        fit_MDe_GK <- BGGE::BGGE(y_MDe,K=MDe_GK,XF=fixed,ne=NE)
      })
      
      digits <- 3
      VarComp = Vcomp.BGGE(model = fit_MDe_GK, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      
      fit_MDe_GK_Out = list(yHat = fit_MDe_GK$yHat, varE = fit_MDe_GK$varE, random = fit_MDe_GK$K, 
                            BGGE = fit_MDe_GK, VarComp = VarComp)
      
      ###
      
      corMM_LOT_CV <- cor(fit_MM_GK$yHat,DT_2A[,"value"])
      corMDs_LOT_CV <- cor(fit_MDs_GK$yHat,DT_2A[,"value"])
      corMDe_LOT_CV <- cor(fit_MDe_GK_Out$yHat,DT_2A[,"value"])
      
      varMM_LOT_CV <- fit_MM_GK$VarComp
      varMDs_LOT_CV <- fit_MDs_GK$VarComp
      varMDe_LOT_CV <- fit_MDe_GK_Out$VarComp
      
    	  
	  fit_MM_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_MM_GK$yHat)
      fit_MDs_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_MDs_GK$yHat)
      fit_MDe_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_MDe_GK_Out$yHat)
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
	  
    }
  }else if(fitEnvModels ==TRUE & !is.null(KE) & !is.null(KG) & is.null(method)){
    
    EMM = EnvRtype::get_kernel(K_G = KG, K_E = KE, y= y, gid = gid, env = env, data = DT_2B,model = "EMM",ne=nrow(KE))
    
    EMDs = EnvRtype::get_kernel(K_G = KG, K_E = KE, y=y, gid = gid, env = env, data = DT_2B,model = "EMDs")
    
    EMDe <- get_kernel_MDe(Y,KG,KE,intercept.random=FALSE,dimension_KE=NULL)
    
    fixed=model.matrix(~0+env,DT_2B)
    
    system.time({
      fit_EMM =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMM, fixed=fixed)
    })
    
    system.time({
      fit_EMDs=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMDs, fixed=fixed)
    })
    
    y <- DT_2B[,"value"]
    NE <- table(DT_2B$env)
    
    system.time({
      fit_EMDe <- BGGE::BGGE(y,K=EMDe,XF=fixed,ne=NE)
    })
    
    digits <-3
    VarComp = Vcomp.BGGE(model = fit_EMDe, env = Y$env, 
                         gid = Y$gid, digits = digits)
    
    fit_EMDe_Out = list(yHat = fit_EMDe$yHat, varE = fit_EMDe$varE, random = fit_EMDe$K, 
                        BGGE = fit_EMDe, VarComp = VarComp)
    
    
    corMM_LOT_CV <- cor(fit_EMM$yHat,DT_2A[,"value"])
    corMDs_LOT_CV <- cor(fit_EMDs$yHat,DT_2A[,"value"])
    corMDe_LOT_CV <- cor(fit_EMDe$yHat,DT_2A[,"value"])
    
	fit_MM_Out <- fit_EMM
	fit_MDs_Out <- fit_EMDs
	fit_MDe_Out <- fit_EMDe_Out
	
    varMM_LOT_CV <- fit_EMM$VarComp
    varMDs_LOT_CV <- fit_EMDs$VarComp
    varMDe_LOT_CV <- fit_EMDe_Out$VarComp
	
	fit_MM_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMM$yHat)
    fit_MDs_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMDs$yHat)
    fit_MDe_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMDe_Out$yHat)
   
    colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
    colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
    colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
	  
	
    
  }else if(fitEnvModels ==TRUE & !is.null(KE) & is.null(KG) & !is.null(method)){
    
    if(method=="GK"){
      system.time({ 
        EMM_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GK",dimension_KE=NULL)
      }) 
      system.time({ 
        EMDs_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GK",dimension_KE=NULL)
      })
      system.time({ 
        EMDe_GK <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GK",dimension_KE=NULL)
      })
      
      fixed= model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_EMM_GK =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMM_GK, fixed=fixed)
      })
      
      system.time({
        fit_EMDs_GK =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMDs_GK, fixed=fixed)
      })
      
      y <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      
      system.time({
        fit_EMDe_GK <- BGGE::BGGE(y,K=EMDe_GK,XF=fixed,ne=NE)
      })
      
      digits <-3
      VarComp = Vcomp.BGGE(model = fit_EMDe_GK, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      fit_EMDe_GK_Out = list(yHat = fit_EMDe_GK$yHat, varE = fit_EMDe_GK$varE, random = fit_EMDe_GK$K, 
                             BGGE = fit_EMDe_GK, VarComp = VarComp)
      
      
      corMM_LOT_CV <- cor(fit_EMM_GK$yHat,DT_2A[,"value"])
      corMDs_LOT_CV <- cor(fit_EMDs_GK$yHat,DT_2A[,"value"])
      corMDe_LOT_CV <- cor(fit_EMDe_GK_Out$yHat,DT_2A[,"value"])
      
      varMM_LOT_CV <- fit_EMM_GK$VarComp
      varMDs_LOT_CV <- fit_EMDs_GK$VarComp
      varMDe_LOT_CV <- fit_EMDe_GK_Out$VarComp
	  
	  # fit_MM_Out <- fit_EMM_GK
	  # fit_MDs_Out <- fit_EMDs_GK
	  # fit_MDe_Out <- fit_EMDe_GK_Out
	  
	  fit_MM_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMM_GK$yHat)
      fit_MDs_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMDs_GK$yHat)
      fit_MDe_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMDe_GK_Out$yHat)
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
	  
      
    } 
	if(method=="GB"){
      system.time({
        EMM_GB = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GB",dimension_KE=NULL)
      })
      
      system.time({
        EMDs_GB =get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GB",dimension_KE=NULL)
      })
      
      ### Fit heterogeneous variance using BGGE    
      system.time({
        EMDe_GB <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GB",dimension_KE=NULL)
        
      })
      
      
      fixed=model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_EMM_GB =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMM_GB, fixed=fixed)
      })
      
      system.time({
        fit_EMDs_GB =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMDs_GB, fixed=fixed)
      })
      
      y <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      
      system.time({
        fit_EMDe_GB <- BGGE::BGGE(y,K=EMDe_GB,XF=fixed,ne=NE)
      })
      
      digits <-3
      VarComp = Vcomp.BGGE(model = fit_EMDe_GB, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      fit_EMDe_GB_Out = list(yHat = fit_EMDe_GB$yHat, varE = fit_EMDe_GB$varE, random = fit_EMDe_GB$K, 
                             BGGE = fit_EMDe_GB, VarComp = VarComp)
      
      
      corMM_LOT_CV <- cor(fit_EMM_GB$yHat,DT_2A[,"value"])
      corMDs_LOT_CV <- cor(fit_EMDs_GB$yHat,DT_2A[,"value"])
      corMDe_LOT_CV <- cor(fit_EMDe_GB_Out$yHat,DT_2A[,"value"])
      
      varMM_LOT_CV <- fit_EMM_GB$VarComp
      varMDs_LOT_CV <- fit_EMDs_GB$VarComp
      varMDe_LOT_CV <- fit_EMDe_GB_Out$VarComp
	  
	  
	  fit_MM_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMM_GB$yHat)
      fit_MDs_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMDs_GB$yHat)
      fit_MDe_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMDe_GB_Out$yHat)
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
    
   }
  }  
  
  cor_LOT_CV_List <- list(corMM_LOT_CV,corMDs_LOT_CV,corMDe_LOT_CV)
  var_LOT_CV_List <- list(varMM_LOT_CV,varMDs_LOT_CV,varMDe_LOT_CV)
  fit_Out_LOT_CV_List <- list(fit_MM_Out,fit_MDs_Out,fit_MDe_Out)
  
  return(list(cor_LOT_CV_List,var_LOT_CV_List,fit_Out_LOT_CV_List))
  
}

  # EMM_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,,dimension_KE=NULL)
      # }) 
	  
	  # model="MM"
	  # method="GK"

get_geno_kernel <- function(Y,X,KG,KE,intercept.random=FALSE,model,method,dimension_KE=NULL){
  
  ne = length(unique(Y$env))
  Zg <- stats::model.matrix(~0 + gid, Y)
  colnames(Zg) = gsub(colnames(Zg), pattern = "gid", replacement = "")
  ng <- length(unique(Y$gid))
  
  K_G = KG 
  K_E = KE
  
  model_b <- model
  
  if(is.null(KG)){
    if(method=="GB"){
      K= getK(Y = Y,X=X, kernel = "GB", model = model_b, intercept.random = intercept.random) 
    }else if(method=="GK"){
      K = getK(Y = Y, X= X,kernel = "GK", model = model_b, intercept.random = intercept.random) 
    }
  }else if(!is.null(KG)){
    
    K= getK(Y = Y, setKernel = K_G, model = model_b, intercept.random = intercept.random) 
  }
  
  names(K)[grep(names(K),pattern="^G$")] <- paste0("KG_", names(K)[grep("^G$",names(K))])
  names(K)[grep("KG_G$",names(K),invert = T)] <- paste0("KGE_", names(K)[grep("KG_G$",names(K),invert = T)])
  
  obs_GxE = paste0(Y$env, ":", Y$gid) 
  
  for (j in 1:length(K)) colnames(K[[j]]$Kernel) = rownames(K[[j]]$Kernel) = obs_GxE
  
  if(!is.null(KE)){
    if (is.null(dimension_KE))
      dimension_KE <- "q"
    
    if (dimension_KE == "q") {
      K_Em = list()
      Jg = matrix(1, ncol = ng, nrow = ng)
      colnames(Jg) = rownames(Jg) = levels(factor(Y$gid))
      for (q in 1:length(K_E)) K_Em[[q]] = kronecker(K_E[[q]],Jg, make.dimnames = T)
      for (q in 1:length(K_Em)) K_Em[[q]] = K_Em[[q]][rownames(K_Em[[q]]) %in% obs_GxE, colnames(K_Em[[q]]) %in% obs_GxE]
    }
    
    if (dimension_KE == "n") {
      K_Em <- K_E
      for (j in 1:length(K_Em)) colnames(K_Em[[j]]) = rownames(K_Em[[j]]) = obs_GxE
      for (q in 1:length(K_Em)) K_Em[[q]] = K_Em[[q]][rownames(K_Em[[q]]) %in% 
                                                        obs_GxE, colnames(K_Em[[q]]) %in% obs_GxE]
    }
    
    
    h <- length(K_E)
    n <- length(K)
    K_e <- list()
    for (q in 1:h) K_e[[q]] = list(Kernel = K_Em[[q]], Type = "D")
    names(K_e) <- paste0("KE_", names(K_E))
    
    K_f <- Map(c, c(K, K_e)) 
    
  }else {K_f <- K } 
  
  return(K_f)
}


#### Function to extract variance components and estimate CI..

Vcomp.BGGE <- function(model, env, gid, digits = digits, 
                       alfa = 0.1){
  t = length(unique(gid))
  e = length(unique(env))
  n = t * e
  K = model$K
  size = length(K)
  comps = data.frame(matrix(NA, ncol = 3, nrow = size))
  VarE = data.frame(matrix(NA, ncol = 3, nrow = 1))
  names(comps) = names(VarE) = c("K", "Var", "SD.var")
  for (k in 1:size) {
    comps[k, 1] = names(K)[k]
    comps[k, 2] = round(K[[k]]$varu, digits)
    comps[k, 3] = round(K[[k]]$varu.sd, digits)
  }
  VarE[1, 1] = "Residual"
  VarE[1, 2] = round(model$varE, digits)
  VarE[1, 3] = round(model$varE.sd, digits)
  comps = rbind(comps, VarE)
  comps$Type <- comps$K
  comps$Type[grep(comps$K, pattern = "KGE_")] = "GxE"
  comps$Type[grep(comps$K, pattern = "KG_")] = "Genotype (G)"
  comps$Type[grep(comps$K, pattern = "^E$")] = "GxE"
  comps$Type[grep(comps$K, pattern = "KE_")] = "Environment (E)"
  comps$CI_upper = NA
  comps$CI_lower = NA
  ENV = which(comps$Type %in% "Environment (E)")
  GID = which(comps$Type %in% "Genotype (G)")
  GE = which(comps$Type %in% "GxE")
  R = which(comps$Type %in% "Residual")
  
  #### Upper CI
  comps$CI_upper[ENV] = (n - e) * comps$Var[ENV]/qchisq((alfa/2), 
                                                        n - e)
  comps$CI_upper[GID] = (n - t) * comps$Var[GID]/qchisq((alfa/2), 
                                                        n - t)
  comps$CI_upper[GE] = (n - t - e) * comps$Var[GE]/qchisq((alfa/2), 
                                                          n - t - e)
  comps$CI_upper[R] = (n - t - e) * comps$Var[R]/qchisq((alfa/2), 
                                                        n - t - e)
  
  #### Lower CI
  comps$CI_lower[ENV] = (n - e) * comps$Var[ENV]/qchisq((1 - 
                                                           alfa/2), n - e)
  comps$CI_lower[GID] = (n - t) * comps$Var[GID]/qchisq((1 - 
                                                           alfa/2), n - t)
  comps$CI_lower[GE] = (n - t - e) * comps$Var[GE]/qchisq((1 - 
                                                             alfa/2), n - t - e)
  comps$CI_lower[R] = (n - t - e) * comps$Var[R]/qchisq((1 - 
                                                           alfa/2), n - t - e)
  
  
  comps$CI_upper = round(comps$CI_upper, digits)
  comps$CI_lower = round(comps$CI_lower, digits)
  comps <- comps[, c(4, 1:2, 6, 5, 3)]
  
  p = c("KG_", "KE_", "KGE_")
  for (i in 1:3) comps$K = gsub(x = comps$K, pattern = p[i], 
                                replacement = "")
  return(comps)
}



getK <- function (Y, X, kernel = c("GK", "GB"), setKernel = NULL, bandwidth = 1, 
          model = c("SM", "MM", "MDs", "MDe"), quantil = 0.5, intercept.random = FALSE) 
{
  Y <- as.data.frame(Y)
  Y[colnames(Y)[1:2]] <- lapply(Y[colnames(Y)[1:2]], factor)
  subjects <- levels(Y[, 2])
  env <- levels(Y[, 1])
  nEnv <- length(env)
  if (any(table(Y[, c(1:2)]) > 1)) 
    warning("There are repeated genotypes in some environment. They were kept")
    switch(model, SM = {
     if (nEnv > 1) stop("Single model choosen, but more than one environment is in the phenotype file")
      Zg <- model.matrix(~factor(Y[, 2L]) - 1)
     }, Cov = {
      Zg <- model.matrix(~factor(subjects) - 1)
     }, {
      Ze <- model.matrix(~factor(Y[, 1L]) - 1)
      Zg <- model.matrix(~factor(Y[, 2L]) - 1)
    })
  if (is.null(setKernel)){
    if (is.null(rownames(X))) 
      stop("Genotype names are missing")
    if (!all(subjects %in% rownames(X))) 
      stop("Not all genotypes presents in the phenotypic file are in marker matrix")
    X <- X[subjects, ]
    switch(kernel, GB = {
      ker.tmp <- tcrossprod(X)/ncol(X)
      G <- list(list(Kernel = Zg %*% tcrossprod(ker.tmp, 
                                                Zg), Type = "D"))
    }, GK = {
      D <- (as.matrix(dist(X)))^2
      G <- list()
      for (i in 1:length(bandwidth)) {
        ker.tmp <- exp(-bandwidth[i] * D/quantile(D, 
                                                  quantil))
        G[[i]] <- list(Kernel = Zg %*% tcrossprod(ker.tmp, 
                                                  Zg), Type = "D")
      }
    }, {
      stop("kernel selected is not available. Please choose one method available or make available other kernel through argument K")
    })
    names(G) <- seq(length(G))
  }
  else {
    nullNames <- sapply(setKernel, function(x) any(sapply(dimnames(x), 
                                                          is.null)))
    if (any(nullNames)) 
      stop("Genotype names are missing in some kernel")
    equalNames <- sapply(setKernel, function(x) mapply(function(z, 
                                                                y) all(z %in% y), z = list(subjects), y = dimnames(x)))
    if (!all(equalNames)) 
      stop("Not all genotypes presents in phenotypic file are in the kernel matrix.\n             Please check dimnames")
    K <- lapply(setKernel, function(x) x[subjects, subjects])
    ker.tmp <- K
    G <- lapply(ker.tmp, function(x) list(Kernel = Zg %*% 
                                            tcrossprod(x, Zg), Type = "D"))
    if (is.null(names(K))) {
      names(G) <- seq(length(G))
    }
    else {
      names(G) <- names(setKernel)
    }
  }
  # tmp.names <- names(G)
  # names(G) <- if (length(G) > 1) 
  #   paste("G", tmp.names, sep = "_")
  # else "G"
  # 
  if (length(G) == 0) {
    names(G) <- character(0)
  } else {
    tmp.names <- names(G)
    if (is.null(tmp.names)) tmp.names <- seq_along(G)
    names(G) <- if (length(G) > 1) 
      paste("G", tmp.names, sep = "_")
    else "G"
  }
  switch(model, SM = {
    out <- G
  }, MM = {
    out <- G
  }, MDs = {
    E <- tcrossprod(Ze)
    GE <- lapply(G, function(x) list(Kernel = x$Kernel * 
                                       E, Type = "BD"))
    names(GE) <- if (length(G) > 1) paste("GE", tmp.names, 
                                          sep = "_") else "GE"
    out <- c(G, GE)
  }, MDe = {
    ZEE <- matrix(data = 0, nrow = nrow(Ze), ncol = ncol(Ze))
    out.tmp <- list()
    for (j in 1:length(G)) {
      out.tmp <- c(out.tmp, lapply(1:nEnv, function(i) {
        ZEE[, i] <- Ze[, i]
        ZEEZ <- ZEE %*% t(Ze)
        K3 <- list(Kernel = G[[j]]$Kernel * ZEEZ, Type = "BD")
        return(K3)
      }))
    }
    if (length(G) > 1) {
      names(out.tmp) <- paste(rep(env, length(G)), rep(tmp.names, 
                                                       each = nEnv), sep = "_")
    } else {
      names(out.tmp) <- env
    }
    out <- c(G, out.tmp)
  }, {
    stop("Model selected is not available ")
  })
  if (intercept.random) {
    Gi <- list(Kernel = Zg %*% tcrossprod(diag(length(subjects)), 
                                          Zg), Type = "D")
    out <- c(out, list(Gi = Gi))
  }
  return(out)
}

 
 
  if(FitEnvModels==FALSE){
    GK_Pred <- fitMEModels_Predictions(DT_2,genoDat,strainGeno,KG=NULL,KE=NULL,method=KMethod,fitEnvModels=FitEnvModels,FixedTerm=Fixed,IDColsList=IDColsMEList)
  }else if(FitEnvModels==TRUE){ 
    GK_Pred <- fitMEModels_Predictions(DT_2,genoDat,strainGeno,KG=NULL,KE=ke,method=KMethod,fitEnvModels=FitEnvModels,FixedTerm=Fixed,IDColsList=IDColsMEList)
  } 
 
  GK_Pred_Trt[[nTrt]] <- GK_Pred 
   
  }
	return(GK_Pred_Trt)
	

}

#### 

# getK
# function (Y, X, kernel = c("GK", "GB"), setKernel = NULL, bandwidth = 1, 
          # model = c("SM", "MM", "MDs", "MDe"), quantil = 0.5, intercept.random = FALSE) 
# {
  # Y <- as.data.frame(Y)
  # Y[colnames(Y)[1:2]] <- lapply(Y[colnames(Y)[1:2]], factor)
  # subjects <- levels(Y[, 2])
  # env <- levels(Y[, 1])
  # nEnv <- length(env)
  # if (any(table(Y[, c(1:2)]) > 1)) 
    # warning("There are repeated genotypes in some environment. They were kept")
    # switch(model, SM = {
     # if (nEnv > 1) stop("Single model choosen, but more than one environment is in the phenotype file")
      # Zg <- model.matrix(~factor(Y[, 2L]) - 1)
     # }, Cov = {
      # Zg <- model.matrix(~factor(subjects) - 1)
     # }, {
      # Ze <- model.matrix(~factor(Y[, 1L]) - 1)
      # Zg <- model.matrix(~factor(Y[, 2L]) - 1)
    # })
  # if (is.null(setKernel)){
    # if (is.null(rownames(X))) 
      # stop("Genotype names are missing")
    # if (!all(subjects %in% rownames(X))) 
      # stop("Not all genotypes presents in the phenotypic file are in marker matrix")
    # X <- X[subjects, ]
    # switch(kernel, GB = {
      # ker.tmp <- tcrossprod(X)/ncol(X)
      # G <- list(list(Kernel = Zg %*% tcrossprod(ker.tmp, 
                                                # Zg), Type = "D"))
    # }, GK = {
      # D <- (as.matrix(dist(X)))^2
      # G <- list()
      # for (i in 1:length(bandwidth)) {
        # ker.tmp <- exp(-bandwidth[i] * D/quantile(D, 
                                                  # quantil))
        # G[[i]] <- list(Kernel = Zg %*% tcrossprod(ker.tmp, 
                                                  # Zg), Type = "D")
      # }
    # }, {
      # stop("kernel selected is not available. Please choose one method available or make available other kernel through argument K")
    # })
    # names(G) <- seq(length(G))
  # }
  # else {
    # nullNames <- sapply(setKernel, function(x) any(sapply(dimnames(x), 
                                                          # is.null)))
    # if (any(nullNames)) 
      # stop("Genotype names are missing in some kernel")
    # equalNames <- sapply(setKernel, function(x) mapply(function(z, 
                                                                # y) all(z %in% y), z = list(subjects), y = dimnames(x)))
    # if (!all(equalNames)) 
      # stop("Not all genotypes presents in phenotypic file are in the kernel matrix.\n             Please check dimnames")
    # K <- lapply(setKernel, function(x) x[subjects, subjects])
    # ker.tmp <- K
    # G <- lapply(ker.tmp, function(x) list(Kernel = Zg %*% 
                                            # tcrossprod(x, Zg), Type = "D"))
    # if (is.null(names(K))) {
      # names(G) <- seq(length(G))
    # }
    # else {
      # names(G) <- names(setKernel)
    # }
  # }
  # # tmp.names <- names(G)
  # # names(G) <- if (length(G) > 1) 
  # #   paste("G", tmp.names, sep = "_")
  # # else "G"
  # # 
  # if (length(G) == 0) {
    # names(G) <- character(0)
  # } else {
    # tmp.names <- names(G)
    # if (is.null(tmp.names)) tmp.names <- seq_along(G)
    # names(G) <- if (length(G) > 1) 
      # paste("G", tmp.names, sep = "_")
    # else "G"
  # }
  # switch(model, SM = {
    # out <- G
  # }, MM = {
    # out <- G
  # }, MDs = {
    # E <- tcrossprod(Ze)
    # GE <- lapply(G, function(x) list(Kernel = x$Kernel * 
                                       # E, Type = "BD"))
    # names(GE) <- if (length(G) > 1) paste("GE", tmp.names, 
                                          # sep = "_") else "GE"
    # out <- c(G, GE)
  # }, MDe = {
    # ZEE <- matrix(data = 0, nrow = nrow(Ze), ncol = ncol(Ze))
    # out.tmp <- list()
    # for (j in 1:length(G)) {
      # out.tmp <- c(out.tmp, lapply(1:nEnv, function(i) {
        # ZEE[, i] <- Ze[, i]
        # ZEEZ <- ZEE %*% t(Ze)
        # K3 <- list(Kernel = G[[j]]$Kernel * ZEEZ, Type = "BD")
        # return(K3)
      # }))
    # }
    # if (length(G) > 1) {
      # names(out.tmp) <- paste(rep(env, length(G)), rep(tmp.names, 
                                                       # each = nEnv), sep = "_")
    # } else {
      # names(out.tmp) <- env
    # }
    # out <- c(G, out.tmp)
  # }, {
    # stop("Model selected is not available ")
  # })
  # if (intercept.random) {
    # Gi <- list(Kernel = Zg %*% tcrossprod(diag(length(subjects)), 
                                          # Zg), Type = "D")
    # out <- c(out, list(Gi = Gi))
  # }
  # return(out)
# }

    
	

fitMEModels_Predictions <- function(DT,genoDat,strainGeno,KG=NULL,KE=NULL,method,fitEnvModels=FALSE,FixedTerm=Fixed,IDColsList=IDColsMEList){ 
  
### Prepare Data for CV
  
  DT_2A <- DT
  DT_2B <- DT
     
  dim(DT_2B)
  DT_2B <- droplevels(DT_2B)
  
  Y <- DT_2B[,c("env","gid","value")]
  
  y <- "value"
  gid <- "gid"
  env <- "env"
  
  X <- genoDat
  
  Y$gid <- as.factor(Y$gid)
  
 ### Here IDCols is the vector with 'gid', 'env' and 'value'
 
  IDCols <- IDColsList$`IDColsMod`
  
 ### IDColsMod is the vector with the original IDs  for output
  IDColsMod <- IDColsList$`IDCols`
  
 ###
  
  if(!is.null(KG)){
    method <- NULL
  }
  
  Fixed <- FixedTerm
  
  if(fitEnvModels==FALSE & is.null(KE) & !is.null(KG) & is.null(method)){
    
    ## Creating kernel models with EnvRtype::get_kernel
    
    system.time({
      MM = EnvRtype::get_kernel(K_G = KG, y=y, gid = gid, env = env, data = DT_2B, model = "MM")
    })
    
    system.time({
      MDs = EnvRtype::get_kernel(K_G = KG, y=y, gid = gid, env = env, data = DT_2B, model = "MDs")
    })
    
    ### Fit heterogeneous variance using BGGE    
    
    MDe <- get_kernel_MDe(Y,KG,KE,intercept.random=FALSE,dimension_KE=NULL)

    fixed= model.matrix(~0+env,DT_2B)
    
    system.time({
      fit_MM= EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MM, fixed=fixed)
    })
    
    
    system.time({
      fit_MDs= EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MDs, fixed=fixed)
    })
    
    
    y_MDe <- DT_2B[,"value"]
    NE <- table(DT_2B$env)
    
    system.time({
      fit_MDe <- BGGE(y_MDe,K=MDe,XF=fixed,ne=NE)
    })
    
    digits <- 3
    VarComp = Vcomp.BGGE(model = fit_MDe, env = Y$env, 
                         gid = Y$gid, digits = digits)
    
    fit_MDe_Out = list(yHat = fit_MDe$yHat, varE = fit_MDe$varE, random = fit_MDe$K, 
                       BGGE = fit_MDe, VarComp = VarComp)
    
    corMM_LOT_CV <- cor(fit_MM$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"])
    corMDs_LOT_CV <- cor(fit_MDs$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"])
    corMDe_LOT_CV <- cor(fit_MDe_Out$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"])
    
    varMM_LOT_CV <- fit_MM$VarComp
    varMDs_LOT_CV <- fit_MDs$VarComp
    varMDe_LOT_CV <- fit_MDe_Out$VarComp
   
  }else if(fitEnvModels ==FALSE & is.null(KE) & is.null(KG) & !is.null(method)){
    if(method=="GB"){
      ## Creating kernel models with EnvRtype::get_kernel
      
      system.time({
        MM_GB = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GB",dimension_KE=NULL)
      })
      
      system.time({
        MDs_GB =get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GB",dimension_KE=NULL)
      })
      
      
      system.time({
        MDe_GB <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GB",dimension_KE=NULL)
        
      })
      
      fixed=model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_MM_GB=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MM_GB, fixed=fixed)
      })
      
      
      system.time({
        fit_MDs_GB=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MDs_GB, fixed=fixed)
      })
	  
      
      ###Fit heterogeneous variance using BGGE    
      
      y_MDe <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      system.time({
        fit_MDe_GB <- BGGE::BGGE(y_MDe,K=MDe_GB,XF=fixed,ne=NE)
      })
      
      digits <- 3
      VarComp = Vcomp.BGGE(model = fit_MDe_GB, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      
      fit_MDe_GB_Out = list(yHat = fit_MDe_GB$yHat, varE = fit_MDe_GB$varE, random = fit_MDe_GB$K, 
                            BGGE = fit_MDe_GB, VarComp = VarComp)
      
      
      corMM_LOT_CV <- cor(fit_MM_GB$yHat,DT_2A[,"value"])
      corMDs_LOT_CV <- cor(fit_MDs_GB$yHat,DT_2A[,"value"])
      corMDe_LOT_CV <- cor(fit_MDe_GB_Out$yHat,DT_2A[,"value"])
      
      varMM_LOT_CV <- fit_MM_GB$VarComp
      varMDs_LOT_CV <- fit_MDs_GB$VarComp
      varMDe_LOT_CV <- fit_MDe_GB_Out$VarComp
          
   
      fit_MM_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_MM_GB$yHat)
      fit_MDs_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_MDs_GB$yHat)
      fit_MDe_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_MDe_GB_Out$yHat)
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
   
    
    }
	if(method=="GK"){
      ## Creating kernel models with EnvRtype::get_kernel
      
      system.time({
        MM_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GK",dimension_KE=NULL)
      })
      
      system.time({
        MDs_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GK",dimension_KE=NULL)
      })
      
      ### Fit heterogeneous variance using BGGE    
      system.time({
        MDe_GK <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GK",dimension_KE=NULL)
        
      })
      
####      
      
      fixed=model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_MM_GK=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MM_GK, fixed=fixed)
      })
      
      
      system.time({
        fit_MDs_GK=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MDs_GK, fixed=fixed)
      })
      
      ### MDe
      
      y_MDe <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      system.time({
        fit_MDe_GK <- BGGE::BGGE(y_MDe,K=MDe_GK,XF=fixed,ne=NE)
      })
      
      digits <- 3
      VarComp = Vcomp.BGGE(model = fit_MDe_GK, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      
      fit_MDe_GK_Out = list(yHat = fit_MDe_GK$yHat, varE = fit_MDe_GK$varE, random = fit_MDe_GK$K, 
                            BGGE = fit_MDe_GK, VarComp = VarComp)
      
      ###
      
      corMM_LOT_CV <- cor(fit_MM_GK$yHat,DT_2A[,"value"])
      corMDs_LOT_CV <- cor(fit_MDs_GK$yHat,DT_2A[,"value"])
      corMDe_LOT_CV <- cor(fit_MDe_GK_Out$yHat,DT_2A[,"value"])
      
      varMM_LOT_CV <- fit_MM_GK$VarComp
      varMDs_LOT_CV <- fit_MDs_GK$VarComp
      varMDe_LOT_CV <- fit_MDe_GK_Out$VarComp
      
    	  
	  fit_MM_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_MM_GK$yHat)
      fit_MDs_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_MDs_GK$yHat)
      fit_MDe_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_MDe_GK_Out$yHat)
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
	  
    }
  }else if(fitEnvModels ==TRUE & !is.null(KE) & !is.null(KG) & is.null(method)){
    
    EMM = EnvRtype::get_kernel(K_G = KG, K_E = KE, y= y, gid = gid, env = env, data = DT_2B,model = "EMM",ne=nrow(KE))
    
    EMDs = EnvRtype::get_kernel(K_G = KG, K_E = KE, y=y, gid = gid, env = env, data = DT_2B,model = "EMDs")
    
    EMDe <- get_kernel_MDe(Y,KG,KE,intercept.random=FALSE,dimension_KE=NULL)
    
    fixed=model.matrix(~0+env,DT_2B)
    
    system.time({
      fit_EMM =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMM, fixed=fixed)
    })
    
    system.time({
      fit_EMDs=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMDs, fixed=fixed)
    })
    
    y <- DT_2B[,"value"]
    NE <- table(DT_2B$env)
    
    system.time({
      fit_EMDe <- BGGE::BGGE(y,K=EMDe,XF=fixed,ne=NE)
    })
    
    digits <-3
    VarComp = Vcomp.BGGE(model = fit_EMDe, env = Y$env, 
                         gid = Y$gid, digits = digits)
    
    fit_EMDe_Out = list(yHat = fit_EMDe$yHat, varE = fit_EMDe$varE, random = fit_EMDe$K, 
                        BGGE = fit_EMDe, VarComp = VarComp)
    
    
    corMM_LOT_CV <- cor(fit_EMM$yHat,DT_2A[,"value"])
    corMDs_LOT_CV <- cor(fit_EMDs$yHat,DT_2A[,"value"])
    corMDe_LOT_CV <- cor(fit_EMDe$yHat,DT_2A[,"value"])
    
	fit_MM_Out <- fit_EMM
	fit_MDs_Out <- fit_EMDs
	fit_MDe_Out <- fit_EMDe_Out
	
    varMM_LOT_CV <- fit_EMM$VarComp
    varMDs_LOT_CV <- fit_EMDs$VarComp
    varMDe_LOT_CV <- fit_EMDe_Out$VarComp
	
	fit_MM_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMM$yHat)
    fit_MDs_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMDs$yHat)
    fit_MDe_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMDe_Out$yHat)
   
    colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
    colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
    colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
	  
	
    
  }else if(fitEnvModels ==TRUE & !is.null(KE) & is.null(KG) & !is.null(method)){
    
    if(method=="GK"){
      system.time({ 
        EMM_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GK",dimension_KE=NULL)
      }) 
      system.time({ 
        EMDs_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GK",dimension_KE=NULL)
      })
      system.time({ 
        EMDe_GK <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GK",dimension_KE=NULL)
      })
      
      fixed= model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_EMM_GK =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMM_GK, fixed=fixed)
      })
      
      system.time({
        fit_EMDs_GK =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMDs_GK, fixed=fixed)
      })
      
      y <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      
      system.time({
        fit_EMDe_GK <- BGGE::BGGE(y,K=EMDe_GK,XF=fixed,ne=NE)
      })
      
      digits <-3
      VarComp = Vcomp.BGGE(model = fit_EMDe_GK, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      fit_EMDe_GK_Out = list(yHat = fit_EMDe_GK$yHat, varE = fit_EMDe_GK$varE, random = fit_EMDe_GK$K, 
                             BGGE = fit_EMDe_GK, VarComp = VarComp)
      
      
      corMM_LOT_CV <- cor(fit_EMM_GK$yHat,DT_2A[,"value"])
      corMDs_LOT_CV <- cor(fit_EMDs_GK$yHat,DT_2A[,"value"])
      corMDe_LOT_CV <- cor(fit_EMDe_GK_Out$yHat,DT_2A[,"value"])
      
      varMM_LOT_CV <- fit_EMM_GK$VarComp
      varMDs_LOT_CV <- fit_EMDs_GK$VarComp
      varMDe_LOT_CV <- fit_EMDe_GK_Out$VarComp
	  
	  # fit_MM_Out <- fit_EMM_GK
	  # fit_MDs_Out <- fit_EMDs_GK
	  # fit_MDe_Out <- fit_EMDe_GK_Out
	  
	  fit_MM_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMM_GK$yHat)
      fit_MDs_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMDs_GK$yHat)
      fit_MDe_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMDe_GK_Out$yHat)
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
	  
      
    } 
	if(method=="GB"){
      system.time({
        EMM_GB = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GB",dimension_KE=NULL)
      })
      
      system.time({
        EMDs_GB =get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GB",dimension_KE=NULL)
      })
      
      ### Fit heterogeneous variance using BGGE    
      system.time({
        EMDe_GB <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GB",dimension_KE=NULL)
        
      })
      
      
      fixed=model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_EMM_GB =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMM_GB, fixed=fixed)
      })
      
      system.time({
        fit_EMDs_GB =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMDs_GB, fixed=fixed)
      })
      
      y <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      
      system.time({
        fit_EMDe_GB <- BGGE::BGGE(y,K=EMDe_GB,XF=fixed,ne=NE)
      })
      
      digits <-3
      VarComp = Vcomp.BGGE(model = fit_EMDe_GB, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      fit_EMDe_GB_Out = list(yHat = fit_EMDe_GB$yHat, varE = fit_EMDe_GB$varE, random = fit_EMDe_GB$K, 
                             BGGE = fit_EMDe_GB, VarComp = VarComp)
      
      
      corMM_LOT_CV <- cor(fit_EMM_GB$yHat,DT_2A[,"value"])
      corMDs_LOT_CV <- cor(fit_EMDs_GB$yHat,DT_2A[,"value"])
      corMDe_LOT_CV <- cor(fit_EMDe_GB_Out$yHat,DT_2A[,"value"])
      
      varMM_LOT_CV <- fit_EMM_GB$VarComp
      varMDs_LOT_CV <- fit_EMDs_GB$VarComp
      varMDe_LOT_CV <- fit_EMDe_GB_Out$VarComp
	  
	  
	  fit_MM_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMM_GB$yHat)
      fit_MDs_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMDs_GB$yHat)
      fit_MDe_Out <- cbind.data.frame(DT_2A[,IDCols],DT_2A[,"value"],fit_EMDe_GB_Out$yHat)
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
    
   }
  }  
  
  cor_LOT_CV_List <- list(corMM_LOT_CV,corMDs_LOT_CV,corMDe_LOT_CV)
  var_LOT_CV_List <- list(varMM_LOT_CV,varMDs_LOT_CV,varMDe_LOT_CV)
  fit_Out_LOT_CV_List <- list(fit_MM_Out,fit_MDs_Out,fit_MDe_Out)
  
  return(list(cor_LOT_CV_List,var_LOT_CV_List,fit_Out_LOT_CV_List))
  
}

######

 #save(outputListME,TraitME,IDColsME,IDColME,fitEnvCovs,nModel,outResults_Dir,file="ModPlot_Test.RData")


 # outputListME <- gpOutputListSTME()
 # TraitME <- TraitME()
  # IDColME <- IDColME()
  # IDColsME <- IDColsME()
getCombinedTab_V0 <- function(outputListME,TraitME,IDColsME,IDColME,fitEnvCov){

 if(fitEnvCov==FALSE){
  Models <- c("MM","MDs","MDe")
 }else if(fitEnvCov == TRUE){
  Models <- c("EMM","EMDs","EMDe")
 }
  nTraits <- length(TraitME)
  Pred_Out <- outputListME$preds
  
  for(nTrt in 1:nTraits){
  
	traitME <- TraitME[nTrt]
    Fit_Pred <- Pred_Out[[nTrt]]
    nMod <- length(Fit_Pred)
	
    for(nM in 1:nMod){
	 if(nM==1){
	    Fit_Out <- Fit_Pred[[nM]]
		uniqIDCol <- which(colnames(Fit_Out) == IDColME)
		colnames(Fit_Out)[uniqIDCol] <- "UniqID"
		colnames(Fit_Out) <- gsub("Obs",paste("Obs",Models[nM],sep="-"),colnames(Fit_Out))
		colnames(Fit_Out) <- gsub("Pred",paste("Pred",Models[nM],sep="-"),colnames(Fit_Out))
	 }else if(nM>1){ 
	 
	    Fit_Pred_Tab <- Fit_Pred[[nM]]
		uniqIDCol <- which(colnames(Fit_Pred_Tab) == IDColME)
		colnames(Fit_Pred_Tab)[uniqIDCol] <- "UniqID"
		colnames(Fit_Pred_Tab) <- gsub("Obs",paste("Obs",Models[nM],sep="-"),colnames(Fit_Pred_Tab))
		colnames(Fit_Pred_Tab) <- gsub("Pred",paste("Pred",Models[nM],sep="-"),colnames(Fit_Pred_Tab))
		
	    Fit_Out <- merge(Fit_Out,Fit_Pred_Tab,by="UniqID",all=TRUE)
	 }
	}
	
	if(nTrt ==1){
	 colnames(Fit_Out) <- gsub("Obs",paste(traitME,"Obs",sep=""),colnames(Fit_Out))
	 colnames(Fit_Out) <- gsub("Pred",paste(traitME,"Pred",sep=""),colnames(Fit_Out))
	 Fit_Out_Tab <- Fit_Out
	 
	}else{
	 colnames(Fit_Out) <- gsub("Obs",paste(traitME,"Obs",sep=""),colnames(Fit_Out))
	 colnames(Fit_Out) <- gsub("Pred",paste(traitME,"Pred",sep=""),colnames(Fit_Out))
	 Fit_Out_Tab <- merge(Fit_Out_Tab,Fit_Out,by="UniqID",all=TRUE) 
	}

    	
   }
   
    valCols <- colnames(Fit_Out_Tab)[grep("Obs|Pred",colnames(Fit_Out_Tab))]
	selOutCols <- c("UniqID",setdiff(IDColsME,IDColME),valCols)
	print(colnames(Fit_Out_Tab))
	print(selOutCols)
	print(setdiff(selOutCols,colnames(Fit_Out_Tab)))
	Fit_Out_Tab_Sel <- Fit_Out_Tab[,selOutCols]
   
	
	return(Fit_Out_Tab_Sel)
	
  }


getCombinedTab <- function(outputListME, TraitME, IDColsME, IDColME,envVar,fitEnvCov,reaction) {

  # 1) Model labels
  if(fitEnvCov){ Models <-c("EMM","EMDs","EMDe")} else { Models <-c("MM","MDs","MDe")}
  if(reaction){ Models <-  c("RN-MM","RN-MDs","RN-MDe")}

  Pred_Out <- outputListME$preds
  nTraits  <- length(TraitME)

  # Helper: ensure a column exists, else stop with message
  .require_col <- function(df, col, who = "table") {
    if (!col %in% names(df)) stop(sprintf("Column '%s' not found in %s.", col, who), call. = FALSE)
  }

  # Helper: rename IDColME -> "UniqID" only if needed
  .rename_to_uniqid <- function(df) {
    if ("UniqID" %in% names(df)) return(df)
    .require_col(df, IDColME, "prediction table")
    names(df)[names(df) == IDColME] <- "UniqID"
    df
  }

  # Helper: suffix Obs/Pred with model label
  .tag_obs_pred <- function(df, label) {
    nn <- names(df)
    nn <- sub("^Obs$",  paste0("Obs-",  label), nn)
    nn <- sub("^Pred$", paste0("Pred-", label), nn)
    names(df) <- nn
    df
  }

  # Helper: left merge by UniqID and coalesce duplicate ID columns
  .safe_merge_by_uid <- function(x, y) {
    x <- .rename_to_uniqid(x)
    y <- .rename_to_uniqid(y)

    keep_idcols <- setdiff(IDColsME, IDColME) # other ID columns we care about

    out <- merge(x, y, by = "UniqID", all = TRUE, suffixes = c(".x", ".y"))
	
	#out <- apply(out,2,as.character)

    # Coalesce duplicated ID columns if present
    for (cid in keep_idcols) {
      cx <- paste0(cid, ".x")
      cy <- paste0(cid, ".y")
      if (cx %in% names(out) && cy %in% names(out)) {
        # prefer non-NA from .x, else .y
        out[[cid]] <- ifelse(!is.na(out[[cx]]), out[[cx]], out[[cy]])
        out[[cx]] <- NULL
        out[[cy]] <- NULL
      }
    }

    # Also drop any leftover ".x"/".y" duplicates for columns that are exactly identical
    dup_pairs <- grep("\\.(x|y)$", names(out), value = TRUE)
    if (length(dup_pairs)) {
      base_nms <- unique(sub("\\.(x|y)$", "", dup_pairs))
      for (bn in base_nms) {
        cx <- paste0(bn, ".x")
        cy <- paste0(bn, ".y")
        if (cx %in% names(out) && cy %in% names(out)) {
          if (identical(out[[cx]], out[[cy]])) {
            out[[bn]] <- out[[cx]]
            out[[cx]] <- NULL
            out[[cy]] <- NULL
          }
        }
      }
    }

    out
  }

  Fit_Out_Tab <- NULL

  for (nTrt in seq_len(nTraits)) {
    traitME  <- TraitME[nTrt]
    Fit_Pred <- Pred_Out[[nTrt]]

    # 2) Guard: models vs provided tables
    nMod <- length(Fit_Pred)
    if (nMod == 0L) stop(sprintf("No prediction tables for trait '%s'.", traitME), call. = FALSE)
    if (nMod != length(Models)) {
      warning(sprintf("Trait '%s': number of model tables (%d) != length(Models) (%d). Will label by index.",
                      traitME, nMod, length(Models)))
    }

    # Build per-trait combined table
    Fit_Out <- NULL
    for (nM in seq_len(nMod)) {
      lab <- if (nM <= length(Models)) Models[nM] else paste0("M", nM)

      tab <- Fit_Pred[[nM]]
      if (!is.data.frame(tab)) stop(sprintf("Trait '%s' model %d is not a data.frame.", traitME, nM), call. = FALSE)
      tab$Strain <- as.character(tab$Strain)
	  tab$Env <- as.character(tab$Env)
	  
      tab <- .rename_to_uniqid(tab)
      tab <- .tag_obs_pred(tab, lab)

      if (is.null(Fit_Out)){
        Fit_Out <- tab
      } else {
        Fit_Out <- .safe_merge_by_uid(Fit_Out, tab)
      }
    }

    # Prefix Obs/Pred with trait name (as requested)
    names(Fit_Out) <- sub("^Obs-",  paste0(traitME, "Obs-"),  names(Fit_Out))
    names(Fit_Out) <- sub("^Pred-", paste0(traitME, "Pred-"), names(Fit_Out))

    # Merge across traits (by UniqID)
    if (is.null(Fit_Out_Tab)) {
      Fit_Out_Tab <- Fit_Out
    } else {
      Fit_Out_Tab <- .safe_merge_by_uid(Fit_Out_Tab, Fit_Out)
    }
  }
  
  envInd <- which(IDColsME %in% envVar)
  IDColsME[envInd] <- "Env"
  
  # 3) Final selection: ensure selOutCols all exist, else error
  valCols   <- grep("Obs-|Pred-", names(Fit_Out_Tab), value = TRUE)
  selOutCols <- c("UniqID", setdiff(IDColsME, IDColME), valCols)

  missing_cols <- setdiff(selOutCols, names(Fit_Out_Tab))
  
  
  if (length(missing_cols)) {
    
	selOutFiltCols <- setdiff(selOutCols,missing_cols)
	# stop(sprintf(
      # "Cannot subset final table: the following columns are missing: %s\nAvailable columns: %s",
      # paste(missing_cols, collapse = ", "),
      # paste(names(Fit_Out_Tab), collapse = ", ")
    # ), call. = FALSE)
  }else{ selOutFiltCols <- selOutCols }
  if(length(selOutFiltCols)){ 
     Fit_Out_Tab_Sel <- Fit_Out_Tab[, selOutFiltCols, drop = FALSE]
  }else {Fit_Out_Tab_Sel <- Fit_Out_Tab}
  
  return(Fit_Out_Tab_Sel)
}




getModelPredictiveAbilityPlots <- function(outputListME,TraitME,IDColsME,IDColME,fitEnvCov,nModel,outDirPath){
 
 print("PlotFnCall_In")
 library(dplyr)
 if(fitEnvCov==FALSE){
  Models <- c("MM","MDs","MDe")
 }else if(fitEnvCov == TRUE){
  Models <- c("EMM","EMDs","EMDe")
 }
  nTraits <- length(TraitME)
  
  #for(nTrt in 1:nTraits){
  
  nTrt <- 1
  Pred_Out <- outputListME$preds
  traitME <- TraitME[nTrt]
  Fit_Pred <- Pred_Out[[nTrt]]
  nMod <- length(Fit_Pred)
  nM <- nModel
	 
  Fit_Out <- as.data.frame(Fit_Pred[[nM]])
  uniqIDCol <- which(colnames(Fit_Out) == IDColME)
  colnames(Fit_Out)[uniqIDCol] <- "UniqID"

  print(paste("Plot_Fit_Out-",dim(Fit_Out))) 
  print(head(Fit_Out))
	
  FitValues_Summary_DF <- Fit_Out %>% dplyr::group_by(Strain) %>% dplyr::summarise(AxLoc_Avg.Obs = mean(Obs,na.rm=TRUE),AxLoc_Avg.Pred = mean(Pred,na.rm=TRUE),.groups = "drop")
  print(paste("Plot_DF_Dims-",dim(FitValues_Summary_DF)))
  print(colnames(FitValues_Summary_DF)) 
  print(head(FitValues_Summary_DF))
  
  mainTitle <- paste(Models[nM]," Model Predictive Ability",sep="") 

  p <- plot_model_eval_strains_marginal(DF=FitValues_Summary_DF,
										title_size = 18,
										axis_title_size = 18,
										axis_text_size = 14,
										text_size = 5.0,
										point_size= 6,
										point_color = "red",
										line_color = "blue",
									    main_title =  mainTitle
									)
  OFN <- paste(outDirPath,"/",Models[nM],"_Model_PredAbility_PercentileGrid.png",sep="")
  png(OFN,w=760, h=760, pointsize=20)
  print(p)
  Sys.sleep(5)
  dev.off()
  return(p)
	
   }
 
# df <- FitValues_Summary_DF
# strain_col = "Strain"
# obs_col = "AxLoc_Avg.Obs"
# pred_col = "AxLoc_Avg.Pred"
# probs = c(0, 0.20, 0.50, 0.80, 1)
# point_alpha = 0.5
# point_size = 4
# point_color = "black"
# line_color = "red"
# text_size = 4
# title_size = 16
# axis_title_size = 14
# axis_text_size = 12


### V4
plot_model_eval_strains_marginal <- function(DF,
                                             strain_col = Strain,
                                             obs_col = AxLoc_Avg.Obs,
                                             pred_col = AxLoc_Avg.Pred,
                                             probs = c(0, 0.20, 0.50, 0.80, 1),
                                             point_alpha = 0.5,
                                             point_size = 4,
                                             point_color = "black",
                                             line_color = "red",
                                             text_size = 4,
                                             title_size = 16,
											 main_title = "Model Predictive Ability" ,
                                             axis_title_size = 14,
                                             axis_text_size = 12) {
  library(dplyr)
  library(ggplot2)
  library(grid)
  
  # Rename columns
  DF <- DF %>% dplyr::rename(
      Strain = {{ strain_col }},
      observed = {{ obs_col }},
      predicted = {{ pred_col }}
    )
  
  # Percentile breaks
  pred_breaks <- quantile(DF$predicted, probs = probs, na.rm = TRUE)
  obs_breaks  <- quantile(DF$observed,  probs = probs, na.rm = TRUE)
  labels <- paste0(100 * probs[-length(probs)], "-", 100 * probs[-1], "%")
  
  # Bin assignment
  DF <- DF %>%
    dplyr::mutate(
      pred_bin = cut(predicted, breaks = pred_breaks, include.lowest = TRUE, labels = labels),
      obs_bin  = cut(observed,  breaks = obs_breaks, include.lowest = TRUE, labels = labels)
    )
  
  # Proportion within each pred_bin (conditional proportions)
  DF_summary <- DF %>%
    dplyr::group_by(pred_bin, obs_bin) %>%
    dplyr::summarise(unique_strains = n_distinct(Strain), .groups = "drop") %>%
    dplyr::group_by(pred_bin) %>%
    dplyr::mutate(proportion = unique_strains / sum(unique_strains)) %>%
    dplyr::ungroup()
  
  # Midpoints for placing text
  pred_mids <- sapply(1:(length(pred_breaks)-1), function(i) mean(pred_breaks[i:(i+1)]))
  obs_mids  <- sapply(1:(length(obs_breaks)-1),  function(i) mean(obs_breaks[i:(i+1)]))+2
  
  DF_summary <- DF_summary %>%
    dplyr::mutate(
      pred_mid = pred_mids[as.numeric(pred_bin)],
      obs_mid  = obs_mids[as.numeric(obs_bin)],
      x_min = pred_breaks[as.numeric(pred_bin)],
      x_max = pred_breaks[as.numeric(pred_bin)+1],
      y_min = obs_breaks[as.numeric(obs_bin)],
      y_max = obs_breaks[as.numeric(obs_bin)+1]
    )
  
  # Global statistics
  lm_fit <- lm(observed ~ predicted, data = DF)
  mse <- mean((DF$observed - DF$predicted)^2,na.rm=TRUE)
  cor_val <- cor(DF$predicted, DF$observed,use = "pairwise.complete")
  
  stats_text <- paste0(
    "Linear Fit: y = ", round(coef(lm_fit)[1], 2), " + ",
    round(coef(lm_fit)[2], 2), "x\n",
    "MSE = ", round(mse, 3), "\n",
    "Correlation = ", round(cor_val, 3)
  )
  
  # Plot
  p <- ggplot(DF, aes(x = predicted, y = observed)) +
    geom_rect(data = DF_summary,
              aes(xmin = x_min, xmax = x_max, ymin = y_min, ymax = y_max,
                  fill = proportion),
              inherit.aes = FALSE, alpha = 0.5) +
    scale_fill_gradient(low = "white", high = "steelblue", name = "Proportion within \n Pred Bin") +
    geom_point(alpha = point_alpha,size=point_size,color=point_color) +
    geom_vline(xintercept = pred_breaks[c(1,2,4,5)], linetype = "dashed", color = "gray50") +
    geom_vline(xintercept = pred_breaks[3], linetype = "solid", color = "black") +
    geom_hline(yintercept = obs_breaks[c(1,2,4,5)], linetype = "dashed", color = "gray50") +
    geom_hline(yintercept = obs_breaks[3], linetype = "solid", color = "black") +
    geom_text(data = DF_summary,
              aes(x = pred_mid, y = obs_mid,
                  label = paste0(round(100 * proportion, 1), "%")),
              color = "black", size = text_size, inherit.aes = FALSE) +
    geom_smooth(method = "lm", color = line_color, se = FALSE) +
	annotate("text",
             x = min(DF$predicted) + 0.05 * diff(range(DF$predicted)),
             y = max(DF$observed,na.rm=TRUE) - 0.05 * diff(range(DF$observed,na.rm=TRUE)),
             label = stats_text, hjust = 0, vjust = 1, size = text_size, color = "black") +
    annotate("text", x = pred_mids, y = min(DF$observed,na.rm=TRUE) - 0.15 * diff(range(DF$observed,na.rm=TRUE)),
             label = labels, angle = 0, vjust = 1,size = text_size, fontface = "bold") +
    annotate("text", y = obs_mids, x = min(DF$predicted) - 0.1 * diff(range(DF$predicted)),
             label = labels, angle = 90, hjust = 1,size = text_size, fontface = "bold") +
    labs(
      title = main_title,
      #title="",
      x = "Predicted Values (percentile bins)",
      y = "Observed Values (percentile bins)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = title_size, face = "bold"),
      axis.title = element_text(size = axis_title_size, face = "bold"),
      axis.text = element_text(size = axis_text_size),
      panel.grid.major = element_blank(),  # remove major grid lines
      panel.grid.minor = element_blank()  # remove minor grid lines
    )
  
  # # Draw the plot
  # grid.newpage()
  # pushViewport(viewport(layout = grid.layout(nrow = 2, ncol = 2, widths = unit(c(0.72, 0.28), "npc"))))
  
  # # Add the text on the right-top
  # grid.text(label = stats_text,
            # x = unit(0.82, "npc"), y = unit(0.95, "npc"),
            # just = "left",
            # gp = gpar(fontsize = text_size * 2.0, fontface = "bold"))
  
  # # Draw the ggplot in the layout
  # print(p, vp = viewport(layout.pos.row = 1:2, layout.pos.col = 1:2))
  
  return(p)
}


#######

# getME_CV <- function(DT_1_Filt_List,genoDat_List,traits,KG=NULL,KE=NULL,CVMet,factVar,K,NIter,KMethod="Linear",FitEnvModels=FALSE,fixedME=fixME,envVar=varEnv,IDColsME,IDColME,LocME=LocationME,YrME=YearME){

 # print("ME_CV_In")
 # nTraits <- length(traits)
 # ME_Out_CV_Trt <- list()
 
 # UniqID <- IDColME
 
 # for(nTrt in 1:nTraits){
 
  # DT_1 <- DT_1_Filt_List[[nTrt]]
  # genoDat <- genoDat_List[[nTrt]]
  # trait <- traits[nTrt]
 
	 # if(LocME == "All"){
		# DT_1A <- DT_1
	 # }else if(LocME != "All"){
	    # locInd <- which(DT_1$Loc %in% LocME)
		# DT_1A <- DT_1[locInd,]
	 # } 
 
	 # if(YrME =="All"){ 
		# DT_1B <- DT_1A
	 # }else if(YrME != "All"){ 
		# yrInd <- which(DT_1A$Year %in% YrME)
		# DT_1B <- DT_1A[yrInd,] 
	 # }

  
  # DT_2 <- DT_1B
  # dim(DT_2)
  # DT_2$Loc <- as.factor(DT_2$Loc) 
  # DT_2$Location <- DT_2$Loc
  # Loc <- levels(factor(DT_2$env))
  
  # nanInd <-   which(is.nan(DT_2[,trait]))
  # if(length(nanInd)>0){DT_2 <- DT_2[-nanInd,]}
  
  # DT_2 <- droplevels(DT_2)
  # EnvVar <- envVar
  # LineID <- "Strain"
  # Trait <- trait

  
# ### Set Env and Trait Value Columns   

  # selColInd <- match(c(EnvVar,LineID,Trait,UniqID),colnames(DT_2))
  # selIDColInd <- match(c(EnvVar,LineID,UniqID),IDColsME)
  
  # colnames(DT_2)[selColInd] <- c("env","gid","value","uniqID") 
  # loc <- levels(factor(DT_2$Loc))
  
  # IDColsMEMod <- IDColsME
  # IDColsMEMod[selIDColInd] <- c("env","gid","uniqID")
  
  # Fixed= fixedME
  # ke <- KE

	 # IDColsMEList <- list(IDColsME,IDColsMEMod)
	 # names(IDColsMEList) <- c("IDCols","IDColsMod")
	 
	 # if(CVMet=="CV_LOFO"){
	 
	    # print(paste("Running Leave One ",factVar," Out CV",sep=""))
		 # factorsVar <- levels(factor(DT_2[,factVar]))
	 
		 # if(FitEnvModels==FALSE){
			# ME_LOFCV <-   foreach(nFact=1:length(factorsVar),.export=c("fitMEModels_LOF_CV","get_kernel_MDe","get_geno_kernel","Vcomp.BGGE"),.packages=c("BGGE","EnvRtype")) %dopar%
			   # (fitMEModels_LOF_CV(DT_2,genoDat,strainGeno,KG=NULL,KE=NULL,factVar,factorsVar[nFact],method=KMethod,fitEnvModels=FitEnvModels,FixedTerm=Fixed,IDColsList=IDColsMEList))
		 # }else if(FitEnvModels==TRUE){ 
			# ME_LOFCV <- foreach(nFact=1:length(factorsVar),.export=c("fitMEModels_LOF_CV","get_kernel_MDe","get_geno_kernel","Vcomp.BGGE"),.packages=c("BGGE","EnvRtype")) %dopar% (fitMEModels_LOF_CV(DT_2,genoDat,strainGeno,KG=NULL,KE=ke,factVar,factorsVar[nFact],method=KMethod,fitEnvModels=FitEnvModels,FixedTerm=Fixed,IDColsList=IDColsMEList))
		 # }
		
		 # ME_Out_CV_Trt[[nTrt]] <- ME_LOFCV
	  
	 # }else if(CVMet!= "CV_LOFO"){
		 # if(FitEnvModels==FALSE){
			# ME_CV <- fitMEModels_CV(DT_2,genoDat,strainGeno,KG=NULL,KE=NULL,CVMet,K,NIter,method=KMethod,fitEnvModels=FitEnvModels,FixedTerm=Fixed,IDColsList=IDColsMEList)
		 # }else if(FitEnvModels==TRUE){ 
			# ME_CV <- fitMEModels_CV(DT_2,genoDat,strainGeno,KG=NULL,KE=ke,CVMet,K,NIter,method=KMethod,fitEnvModels=FitEnvModels,FixedTerm=Fixed,IDColsList=IDColsMEList)
		 # }
		 # ME_Out_CV_Trt[[nTrt]] <- ME_CV
	  # }
  # }
  
  # return(ME_Out_CV_Trt)
# }

### 

# resultsTab <- getOutTab_ME_CV(result,traits)
# resultsTab3 <- getOutTab_ME_CV(result3,CVMet,traits)
 # resultsTab4 <- getOutTab_ME_CV(result4,CVMet,traits)
 # resultsTab5 <- getOutTab_ME_CV(result5,CVMet,traits)

getOutTab_ME_CV <- function(ME_Out_CV_Trt,CVMet,Traits){
  
   nTraits <- length(ME_Out_CV_Trt) 
   
   if(CVMet=="CV_LOFO"){
	   Cor_LOF_CV_Tab_Out_Trt <- list()
	   
	   
	   for(nTrt in 1:nTraits){
		 ME_LOFCV <- ME_Out_CV_Trt[[nTrt]]
		 CorMM_LOF_CV <- unlist(lapply(ME_LOFCV,function(x) x[[1]][[1]]))
		 CorMDs_LOF_CV <- unlist(lapply(ME_LOFCV,function(x) x[[1]][[2]]))
		 CorMDe_LOF_CV <- unlist(lapply(ME_LOFCV,function(x) x[[1]][[3]]))
		 cor_LOF_CV_Tab <- cbind(CorMM_LOF_CV,CorMDs_LOF_CV,CorMDe_LOF_CV)
		 cor_LOF_CV_Tab_Out <- apply(cor_LOF_CV_Tab,2,summary)
		 colnames(cor_LOF_CV_Tab_Out) <- c("MM","MDs","MDe")
		 Cor_LOF_CV_Tab_Out_Trt[[nTrt]] <- cor_LOF_CV_Tab_Out
		}
	   
	   Cor_LOF_CV_Out_Trt_Tab <- do.call(cbind,lapply(c(1:nTraits),function(x) { 
				tab <- Cor_LOF_CV_Tab_Out_Trt[[x]]
				colnames(tab) <- paste(Traits[x],colnames(tab),sep="-")
				tab
		  })
		)
	
   	   Cor_CV_Out_Trt_Tab <- Cor_LOF_CV_Out_Trt_Tab

    }else if(CVMet!="CV_LOFO"){	
	
		for(nTrt in 1:nTraits){
		  ME_Out_CV <- ME_Out_CV_Trt[[nTrt]]
		  nReps <- length(ME_Out_CV[[3]])
		
		  for(nrep in 1:nReps){
			
			  fit_Tab <- ME_Out_CV[[3]][[nrep]]
			  nModels <- length(ME_Out_CV[[3]][[nrep]][[1]])
			  
			  corOut <- rep(0,nModels)
			  for(nModel in 1:nModels){ 	  
			   Out_Tab_Model <- do.call(rbind,lapply(fit_Tab,function(x) x[[nModel]]))
			   corOut[nModel] <- cor(Out_Tab_Model[,"Obs"],Out_Tab_Model[,"Pred"],use="pairwise.complete.obs")
			  }
			   names(corOut) <- c("MM","MDs","MDe")
			  
			  if(nrep==1){ 
				corOutReps <- corOut
			  }else if(nrep >1){ 
				corOutReps <- rbind(corOutReps,corOut)
			  }
		  } 
		
		if(nReps >1){
		  corOutTab <- apply(corOutReps,2,function(x) round(summary(x),digits=3))
		  colnames(corOutTab) <- paste(Traits[nTrt],c("MM","MDs","MDe"),sep="-")
		 }else if(nReps <=1){
		  corOutTab <- round(corOutReps,digits=3)
		  names(corOutTab) <- paste(Traits[nTrt],c("MM","MDs","MDe"),sep="-")
		 }
	
	    if(nTrt==1){
      	 Cor_CV_Out_Trt_Tab <- corOutTab
        }else if(nTrt >1){
		 
		 Cor_CV_Out_Trt_Tab <- rbind(Cor_CV_Out_Trt_Tab,corOutTab)
	    }
	  }
    }
  return(Cor_CV_Out_Trt_Tab)

}

###

fitMEModels_CV <- function(DT,genoDat,strainGeno,KG=NULL,KE=NULL,CVMet,k,nIter,method,fitEnvModels=FALSE,FixedTerm=Fixed,IDColsList=IDColsMEList){ 
  
### Prepare Data for CV
  
   
  DT_2A <- DT
  DT_2B <- DT
     
  dim(DT_2B)
  DT_2B <- droplevels(DT_2B)
  
  
## CV1, where novel genotypes in tested environments are predicted.
## CV2, where tested genotypes in tested environments are predicted.
## CV0, where tested genotypes in untested novel environments are predicted.
## CV00, where novel genotypes in novel environments are predicted.
## CV LOFO (Leave One Factor Out), eg: Leave One Test Out/ Leave One Line Out cross validation.
   
    
  
 # getTstIndices_CV_Data <- function(DT_2B,CVMet,nIter,k){
  
# # CV1
 
	# if(CVMet =="CV1"){
	
   # ## A fraction of the strains are removed from all locations, so n corresponds the total no of unique strains 
	
		  # n <- length(unique(DT_2B[,"gid"]))
		  
		  # trIndices_List_Rep <- list()
		  # tstIndices_List_Rep <- list()
		  # DT_2B_List_Rep <- list()
		 
		  # unqStrains <- unique(DT_2B[,"gid"])
		   
		   # for(nrep in 1:nIter){
			 
			
			 # k_List <- list()
			 # trIndices_List <- list()
			 # tstIndices_List <- list()
			 # DT_2B_List <- list()
			 
			 
			 # nK <- floor(n/k)
			 # set.seed(125+nrep) 
			 # tot <- c(1:n)
			
			 # Test_Pred <- list()
			 # Y_Tst <- list() 
			 
			 # trn_List <- list()
			 
			 
			 
			 # for(nF in 1:k){
			   # k_List[[nF]] <- sample(tot,nK)
			   # trn_List[[nF]] <- setdiff(tot,k_List[[nF]])
			 # }
			 
			 # for(nF in 1:k){ 
			   # trIndices_List[[nF]] <- unlist(trn_List[[nF]])
			   # tstIndices_List[[nF]] <- k_List[[nF]]
			   
			   # testIndices <- tstIndices_List[[nF]]
			   # testStrains <- unqStrains[testIndices]
			   # DT_2B_tst <- DT_2B
			   # tstInd_in_DT <-  which(DT_2B_tst$Strain %in% testStrains)
			   # DT_2B_tst[tstInd_in_DT,"value"] <- NA
			   # DT_2B_List[[nF]] <- DT_2B_tst
			   
			 # }	  
		   
		   
			 # trIndices_List_Rep[[nrep]] <- trIndices_List
			 # tstIndices_List_Rep[[nrep]] <- tstIndices_List
			 # DT_2B_List_Rep[[nrep]] <- DT_2B_List
			 
		   # }
	   
	    # outList <- list(DT_2B_List_Rep,trIndices_List_Rep,tstIndices_List_Rep)
		
		 
	  # }else if(CVMet=="CV2"){
	   
		   # n <- length(unique(DT_2B[,"uniqID"]))
		   # trIndices_List_Rep <- list()
		   # tstIndices_List_Rep <- list()
		   # DT_2B_List_Rep <- list()
			  
		   # for(nrep in 1:nIter){
			 
			 # nK <- floor(n/k)
			 # k_List <- list()
			 # tot <- c(1:n)
			 # set.seed(125+nrep) 
			 # Test_Pred <- list()
			 # Y_Tst <- list() 
			 
			 # DT_2B_List <- list()
			 # trIndices_List <- list()
			 # tstIndices_List <- list()
			 
			 # trn_List <- list()
			 
			 # for(nF in 1:k){
			   # k_List[[nF]] <- sample(tot,nK)
			   # trn_List[[nF]] <- setdiff(tot,k_List[[nF]])
			 # }
			
			 
			 # for(nF in 1:k){ 
			   # trIndices_List[[nF]] <- unlist(trn_List[[nF]])
			   # tstIndices_List[[nF]] <- k_List[[nF]]
			   
			   # tstIndices <- tstIndices_List[[nF]]
			  
			   # DT_2B_tst <- DT_2B
			  
			   # DT_2B_tst[tstIndices,"value"] <- NA
			   # DT_2B_List[[nF]] <- DT_2B_tst
			   
			 # }  
		   
		   
			 # trIndices_List_Rep[[nrep]] <- trIndices_List
			 # tstIndices_List_Rep[[nrep]] <- tstIndices_List
			 # DT_2B_List_Rep[[nrep]] <- DT_2B_List
			 
		   # }
		   
			# outList <- list(DT_2B_List_Rep,trIndices_List_Rep,tstIndices_List_Rep)
		
	  # }else if(CVMet=="CV0"){
	  
	  # #GID_Env_Tab <-  table(DT_1_Filt_List[[1]][,"env"],DT_1_Filt_List[[1]][,"gid"])
	   
		   # GID_Env_Tab <-  table(DT_2B[,"env"],DT_2B[,"gid"])
		   # Tot_Env_GId <- apply(GID_Env_Tab,2,sum)
		   
		   # fractEnv <- table(Tot_Env_GId)/sum(table(Tot_Env_GId))
		   # fractEnvSel <- fractEnv[which(fractEnv>=0.2)]
		
		   # nTotEnv <- as.numeric(names(fractEnvSel))
		   # nTotEnvSel <- nTotEnv[nTotEnv>=2]
		  
		   # selStrainIndices <- which(Tot_Env_GId %in% nTotEnvSel)
		   # selGID_Tab <- GID_Env_Tab[,selStrainIndices]
		 
		   # selEnvList <- lapply(c(1:ncol(selGID_Tab)),function(x) which(selGID_Tab[,x] ==1))
		   # selEnvTab <- do.call(rbind,lapply(selEnvList,function(x)names(x)))
		  
		   # LocCombns <- apply(selEnvTab,1,function(x) paste(x,sep="-",collapse="-"))
		   # LocCombsTab <- table(LocCombns)
		   # LocCombList <- lapply(names(LocCombsTab),function(x) strsplit(x,"-")[[1]])
		   
		   # nLoc_in_Comb <- lapply(LocCombList,length)
		   # names(nLoc_in_Comb) <- names(LocCombsTab)
		   
	# ### max no.of env levels where genotypes are present 
		  
		   # k <-  max(unlist(nLoc_in_Comb))
			  
		  
		   # trIndices_List_Rep <- list()
		   # tstIndices_List_Rep <- list()
		   # DT_2B_List_Rep <- list()

           # nrep <- 1			  
			  
		   # trIndices_List <- list()
		   # tstIndices_List <- list()
		   # DT_2B_List <- list()	   

		   # for(nF in 1:k){
			 
				# locSubS <- unlist(lapply(LocCombList,function(x) unlist(x)[nF]))
				# tstIndices <- which(DT_2B[,"env"] %in% locSubS)
				# trnIndices <- which(!DT_2B[,"env"] %in% locSubS)
					
				# tstIndices_List[[nF]] <- tstIndices
				# trIndices_List[[nF]] <- trnIndices
				
				# DT_2B_tst <- DT_2B
			    # DT_2B_tst[tstIndices,"value"] <- NA
				# DT_2B_List[[nF]] <- DT_2B_tst

			# }
			  
			# trIndices_List_Rep[[nrep]] <- trIndices_List
			# tstIndices_List_Rep[[nrep]] <- tstIndices_List
			# DT_2B_List_Rep[[nrep]] <- DT_2B_List
			
			# outList <- list(DT_2B_List_Rep,trIndices_List_Rep,tstIndices_List_Rep)
		  	  
	  # }else if(CVMet=="CV00"){
	  
	       # GID_Env_Tab <-  table(DT_2B[,"env"],DT_2B[,"gid"])
		   # Tot_Env_GId <- apply(GID_Env_Tab,2,sum)
		   
		   # fractEnv <- table(Tot_Env_GId)/sum(table(Tot_Env_GId))
		   # fractEnvSel <- fractEnv[which(fractEnv>=0.2)]
		
		   # nTotEnv <- as.numeric(names(fractEnvSel))
		   # nTotEnvSel <- nTotEnv[nTotEnv>=2]
		  
		   # selStrainIndices <- which(Tot_Env_GId %in% nTotEnvSel)
		   # selGID_Tab <- GID_Env_Tab[,selStrainIndices]
		 
		   # selEnvList <- lapply(c(1:ncol(selGID_Tab)),function(x) which(selGID_Tab[,x] ==1))
		   # selEnvTab <- do.call(rbind,lapply(selEnvList,function(x)names(x)))
		  
		   # LocCombns <- apply(selEnvTab,1,function(x) paste(x,sep="-",collapse="-"))
		   # LocCombsTab <- table(LocCombns)
		   # LocCombList <- lapply(names(LocCombsTab),function(x) strsplit(x,"-"))
		   
		   # nLoc_in_Comb <- lapply(LocCombList,length)
		   # names(nLoc_in_Comb) <- names(LocCombsTab)
		   
	# ### max no.of env levels where genotypes are present 
		  
		   # k <-  max(unlist(nLoc_in_Comb))  
			  
		  
		   # trIndices_List_Rep <- list()
		   # tstIndices_List_Rep <- list()
		   # DT_2B_List_Rep <- list()
        


           # for(nrep in 1:nIter){			 
			   
			   # set.seed(125+nrep)
			   
			   # trIndices_List <- list()
			   # tstIndices_List <- list()
			   # DT_2B_List <- list()	   

			   # for(nF in 1:k){
				 
				   
					# totRmLoc <- unlist(lapply(LocCombList,function(x) unlist(x)[nF]))
					# partRmLoc <- unlist(lapply(LocCombList,function(x) unlist(x)[-nF]))
										
					# testIndicesTot <- which(DT_2B[,"env"] %in% totRmLoc)
					# testIndicesPart0 <- which(DT_2B[,"env"] %in% partRmLoc)
					# testIndicesPart <- sample(testIndicesPart0,round(length(testIndicesPart0)/2,digits=0))
					
					# testIndices <- c(testIndicesTot,testIndicesPart)
					# trnIndices <- setdiff(c(1:nrow(DT_2B)),testIndices)
					
					# tstIndices_List[[nF]] <- testIndices
					# trIndices_List[[nF]] <- trnIndices
												
					# DT_2B_tst <- DT_2B
					  
					# DT_2B_tst[testIndices,"value"] <- NA
					# DT_2B_List[[nF]] <- DT_2B_tst

				# }
				  
				# trIndices_List_Rep[[nrep]] <- trIndices_List
				# tstIndices_List_Rep[[nrep]] <- tstIndices_List
				# DT_2B_List_Rep[[nrep]] <- DT_2B_List
			# }
			# outList <- list(DT_2B_List_Rep,trIndices_List_Rep,tstIndices_List_Rep)
	  # }
	  
   # return(outList)
 
  # }
  
 
 Dat_Out_List <- getTstIndices_CV_Data(DT_2B,CVMet,nIter,k)
  
##### Here IDCols is the vector with 'gid', 'env' and 'value'
 
  IDCols <- IDColsList$`IDColsMod`
  
 ### IDColsMod is the vector with the original IDs  for output
  IDColsMod <- IDColsList$`IDCols`
  
 ###
  
  if(!is.null(KG)){
    method <- NULL
  }
  
  Fixed <- FixedTerm
  
  
   cor_CV_List_Reps <- list() 
   var_CV_List_Reps <- list() 
   fit_Out_CV_List_Reps <- list() 
  
  nReps <- length(Dat_Out_List[[1]])
  
  for(nrep in 1:nReps){ 
  
  
	cor_CV_List_nF <- list()
	var_CV_List_nF <- list()
	fit_Out_CV_List_nF <- list()
	  
	k <- length(Dat_Out_List[[1]][[nrep]])
   
   for(nF in 1:k){ 
  
    DT_2B <- Dat_Out_List[[1]][[nrep]][[nF]]
	tstIndices2 <-  Dat_Out_List[[3]][[nrep]][[nF]]
    DT_tstIndices2 <- tstIndices2 
	
    dim(DT_2B)
    DT_2B <- droplevels(DT_2B)
  
  
    Y <- DT_2B[,c("env","gid","value")]
  
    y <- "value"
    gid <- "gid"
    env <- "env"
  
    X <- genoDat
	
	
	if(fitEnvModels==FALSE & is.null(KE) & !is.null(KG) & is.null(method)){
    
		## Creating kernel models with EnvRtype::get_kernel
		
		system.time({
		  MM = EnvRtype::get_kernel(K_G = KG, y=y, gid = gid, env = env, data = DT_2B, model = "MM")
		})
		
		system.time({
		  MDs = EnvRtype::get_kernel(K_G = KG, y=y, gid = gid, env = env, data = DT_2B, model = "MDs")
		})
		
		### Fit heterogeneous variance using BGGE    
		
		MDe <- get_kernel_MDe(Y,KG,KE,intercept.random=FALSE,dimension_KE=NULL)

		fixed= model.matrix(~0+env,DT_2B)
		
		system.time({
		  fit_MM= EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MM, fixed=fixed)
		})
		
		
		system.time({
		  fit_MDs= EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MDs, fixed=fixed)
		})
		
		
		y_MDe <- DT_2B[,"value"]
		NE <- table(DT_2B$env)
		
		system.time({
		  fit_MDe <- BGGE(y_MDe,K=MDe,XF=fixed,ne=NE)
		})
		
		digits <- 3
		VarComp = Vcomp.BGGE(model = fit_MDe, env = Y$env,gid = Y$gid, digits = digits)
		
		fit_MDe_Out = list(yHat = fit_MDe$yHat, varE = fit_MDe$varE, random = fit_MDe$K, 
						   BGGE = fit_MDe, VarComp = VarComp)
		
		corMM_CV <- cor(fit_MM$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
		corMDs_CV <- cor(fit_MDs$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
		corMDe_CV <- cor(fit_MDe_Out$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
		
		varMM_CV <- fit_MM$VarComp
		varMDs_CV <- fit_MDs$VarComp
		varMDe_CV <- fit_MDe_Out$VarComp
	   
	  }else if(fitEnvModels ==FALSE & is.null(KE) & is.null(KG) & !is.null(method)){
		if(method=="GB"){
		  ## Creating kernel models with EnvRtype::get_kernel
		  
		  system.time({
			MM_GB = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GB",dimension_KE=NULL)
		  })
		  
		  system.time({
			MDs_GB =get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GB",dimension_KE=NULL)
		  })
		  
		  
		  system.time({
			MDe_GB <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GB",dimension_KE=NULL)
			
		  })
		  
		  fixed=model.matrix(~0+env,DT_2B)
		  
		  system.time({
			fit_MM_GB=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MM_GB, fixed=fixed)
		  })
		  
		  
		  system.time({
			fit_MDs_GB=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MDs_GB, fixed=fixed)
		  })
		  
		  
		  ###Fit heterogeneous variance using BGGE    
		  
		  y_MDe <- DT_2B[,"value"]
		  NE <- table(DT_2B$env)
		  system.time({
			fit_MDe_GB <- BGGE::BGGE(y_MDe,K=MDe_GB,XF=fixed,ne=NE)
		  })
		  
		  digits <- 3
		  VarComp = Vcomp.BGGE(model = fit_MDe_GB, env = Y$env, 
							   gid = Y$gid, digits = digits)
		  
		  
		  fit_MDe_GB_Out = list(yHat = fit_MDe_GB$yHat, varE = fit_MDe_GB$varE, random = fit_MDe_GB$K, 
								BGGE = fit_MDe_GB, VarComp = VarComp)
		  
		  
		  corMM_CV <- cor(fit_MM_GB$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
		  corMDs_CV <- cor(fit_MDs_GB$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
		  corMDe_CV <- cor(fit_MDe_GB_Out$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
		  
		  varMM_CV <- fit_MM_GB$VarComp
		  varMDs_CV <- fit_MDs_GB$VarComp
		  varMDe_CV <- fit_MDe_GB_Out$VarComp
			
		  fit_MM_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_MM_GB$yHat[tstIndices2])
		  fit_MDs_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_MDs_GB$yHat[tstIndices2])
		  fit_MDe_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_MDe_GB_Out$yHat[tstIndices2])
	   
		  colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
		  colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
		  colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
   
    }
	if(method=="GK"){
      ## Creating kernel models with EnvRtype::get_kernel
      
		  system.time({
			MM_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GK",dimension_KE=NULL)
		  })
		  
		  system.time({
			MDs_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GK",dimension_KE=NULL)
		  })
		  
		  ### Fit heterogeneous variance using BGGE    
		  system.time({
			MDe_GK <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GK",dimension_KE=NULL)
			
		  })
		  
	####      
		  
		  fixed=model.matrix(~0+env,DT_2B)
		  
		  system.time({
			fit_MM_GK=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MM_GK, fixed=fixed)
		  })
		  
		  
		  system.time({
			fit_MDs_GK=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MDs_GK, fixed=fixed)
		  })
		  
		  ### MDe
		  
		  y_MDe <- DT_2B[,"value"]
		  NE <- table(DT_2B$env)
		  system.time({
			fit_MDe_GK <- BGGE::BGGE(y_MDe,K=MDe_GK,XF=fixed,ne=NE)
		  })
		  
		  digits <- 3
		  VarComp = Vcomp.BGGE(model = fit_MDe_GK, env = Y$env, 
							   gid = Y$gid, digits = digits)
		  
		  
		  fit_MDe_GK_Out = list(yHat = fit_MDe_GK$yHat, varE = fit_MDe_GK$varE, random = fit_MDe_GK$K, 
								BGGE = fit_MDe_GK, VarComp = VarComp)
		  
		  ###
		  
		  corMM_CV <- cor(fit_MM_GK$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
		  corMDs_CV <- cor(fit_MDs_GK$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
		  corMDe_CV <- cor(fit_MDe_GK_Out$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
		  
		  varMM_CV <- fit_MM_GK$VarComp
		  varMDs_CV <- fit_MDs_GK$VarComp
		  varMDe_CV <- fit_MDe_GK_Out$VarComp
		  
		  
			  
		  fit_MM_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_MM_GK$yHat[tstIndices2])
		  fit_MDs_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_MDs_GK$yHat[tstIndices2])
		  fit_MDe_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_MDe_GK_Out$yHat[tstIndices2])
	   
		  colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
		  colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
		  colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
		  
    }
  }else if(fitEnvModels ==TRUE & !is.null(KE) & !is.null(KG) & is.null(method)){
    
    EMM = EnvRtype::get_kernel(K_G = KG, K_E = KE, y= y, gid = gid, env = env, data = DT_2B,model = "EMM",ne=nrow(KE))
    
    EMDs = EnvRtype::get_kernel(K_G = KG, K_E = KE, y=y, gid = gid, env = env, data = DT_2B,model = "EMDs")
    
    EMDe <- get_kernel_MDe(Y,KG,KE,intercept.random=FALSE,dimension_KE=NULL)
    
    fixed=model.matrix(~0+env,DT_2B)
    
    system.time({
      fit_EMM =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMM, fixed=fixed)
    })
    
    system.time({
      fit_EMDs=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMDs, fixed=fixed)
    })
    
    y <- DT_2B[,"value"]
    NE <- table(DT_2B$env)
    
    system.time({
      fit_EMDe <- BGGE::BGGE(y,K=EMDe,XF=fixed,ne=NE)
    })
    
    digits <-3
    VarComp = Vcomp.BGGE(model = fit_EMDe, env = Y$env, 
                         gid = Y$gid, digits = digits)
    
    fit_EMDe_Out = list(yHat = fit_EMDe$yHat, varE = fit_EMDe$varE, random = fit_EMDe$K, 
                        BGGE = fit_EMDe, VarComp = VarComp)
    
    
    corMM_CV <- cor(fit_EMM$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
    corMDs_CV <- cor(fit_EMDs$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
    corMDe_CV <- cor(fit_EMDe$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
    
	fit_MM_Out <- fit_EMM
	fit_MDs_Out <- fit_EMDs
	fit_MDe_Out <- fit_EMDe_Out
	
    varMM_CV <- fit_EMM$VarComp
    varMDs_CV <- fit_EMDs$VarComp
    varMDe_CV <- fit_EMDe_Out$VarComp
	
	fit_MM_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_EMM$yHat[tstIndices2])
    fit_MDs_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_EMDs$yHat[tstIndices2])
    fit_MDe_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_EMDe_Out$yHat[tstIndices2])
   
    colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
    colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
    colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
	
  }else if(fitEnvModels ==TRUE & !is.null(KE) & is.null(KG) & !is.null(method)){
    
    if(method=="GK"){
      system.time({ 
        EMM_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GK",dimension_KE=NULL)
      }) 
      system.time({ 
        EMDs_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GK",dimension_KE=NULL)
      })
      system.time({ 
        EMDe_GK <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GK",dimension_KE=NULL)
      })
      
      fixed= model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_EMM_GK =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMM_GK, fixed=fixed)
      })
      
      system.time({
        fit_EMDs_GK =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMDs_GK, fixed=fixed)
      })
      
      y <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      
      system.time({
        fit_EMDe_GK <- BGGE::BGGE(y,K=EMDe_GK,XF=fixed,ne=NE)
      })
      
      digits <-3
      VarComp = Vcomp.BGGE(model = fit_EMDe_GK, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      fit_EMDe_GK_Out = list(yHat = fit_EMDe_GK$yHat, varE = fit_EMDe_GK$varE, random = fit_EMDe_GK$K, 
                             BGGE = fit_EMDe_GK, VarComp = VarComp)
      
      
      corMM_CV <- cor(fit_EMM$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
      corMDs_CV <- cor(fit_EMDs$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
      corMDe_CV <- cor(fit_EMDe$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
    
	  fit_MM_Out <- fit_EMM
	  fit_MDs_Out <- fit_EMDs
	  fit_MDe_Out <- fit_EMDe_Out
	
      varMM_CV <- fit_EMM$VarComp
      varMDs_CV <- fit_EMDs$VarComp
      varMDe_CV <- fit_EMDe_Out$VarComp
	
	  fit_MM_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_EMM$yHat[tstIndices2])
      fit_MDs_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_EMDs$yHat[tstIndices2])
      fit_MDe_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_EMDe_Out$yHat[tstIndices2])
   
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
	  
      
    } 
	if(method=="GB"){
      system.time({
        EMM_GB = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GB",dimension_KE=NULL)
      })
      
      system.time({
        EMDs_GB =get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GB",dimension_KE=NULL)
      })
      
      ### Fit heterogeneous variance using BGGE    
      system.time({
        EMDe_GB <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GB",dimension_KE=NULL)
        
      })
      
      
      fixed=model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_EMM_GB =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMM_GB, fixed=fixed)
      })
      
      system.time({
        fit_EMDs_GB =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMDs_GB, fixed=fixed)
      })
      
      y <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      
      system.time({
        fit_EMDe_GB <- BGGE::BGGE(y,K=EMDe_GB,XF=fixed,ne=NE)
      })
      
      digits <-3
      VarComp = Vcomp.BGGE(model = fit_EMDe_GB, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      fit_EMDe_GB_Out = list(yHat = fit_EMDe_GB$yHat, varE = fit_EMDe_GB$varE, random = fit_EMDe_GB$K, 
                             BGGE = fit_EMDe_GB, VarComp = VarComp)
      
      
       
      corMM_CV <- cor(fit_EMM$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
      corMDs_CV <- cor(fit_EMDs$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
      corMDe_CV <- cor(fit_EMDe$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"],use="pairwise.complete.obs")
    
	  fit_MM_Out <- fit_EMM
	  fit_MDs_Out <- fit_EMDs
	  fit_MDe_Out <- fit_EMDe_Out
	
      varMM_CV <- fit_EMM$VarComp
      varMDs_CV <- fit_EMDs$VarComp
      varMDe_CV <- fit_EMDe_Out$VarComp
	
	  fit_MM_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_EMM$yHat[tstIndices2])
      fit_MDs_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_EMDs$yHat[tstIndices2])
      fit_MDe_Out <- cbind.data.frame(DT_2A[DT_tstIndices2,IDCols],DT_2A[DT_tstIndices2,"value"],fit_EMDe_Out$yHat[tstIndices2])
   
      
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
    
   }
  }  
  
	  cor_CV_List <- list(corMM_CV,corMDs_CV,corMDe_CV)
	  var_CV_List <- list(varMM_CV,varMDs_CV,varMDe_CV)
	  fit_Out_CV_List <- list(fit_MM_Out,fit_MDs_Out,fit_MDe_Out)
  
     
	  cor_CV_List_nF[[nF]] <- cor_CV_List
	  var_CV_List_nF[[nF]] <- var_CV_List
	  fit_Out_CV_List_nF[[nF]] <- fit_Out_CV_List
  }
  
   cor_CV_List_Reps[[nrep]] <- cor_CV_List_nF 
   var_CV_List_Reps[[nrep]] <- var_CV_List_nF
   fit_Out_CV_List_Reps[[nrep]] <- fit_Out_CV_List_nF
  
  }
  
 
  return(list(cor_CV_List_Reps,var_CV_List_Reps,fit_Out_CV_List_Reps))
  
}


#### #foreach(nTst=1:nTsts,.packages=c("BGGE","EnvRtype")) %dopar%

fitMEModels_LOF_CV <- function(DT,genoDat,strainGeno,KG=NULL,KE=NULL,factVar,factr,method,fitEnvModels=FALSE,FixedTerm=Fixed,IDColsList=IDColsMEList){ 
  
### Prepare Data for CV
  
  DT_2A <- DT
  DT_2B <- DT
     
  dim(DT_2B)
  DT_2B <- droplevels(DT_2B)
  
  DT_factIndices2 <- which(DT_2A[,factVar] %in% factr)
  factIndices2 <- which(DT_2B[,factVar] %in% factr)
  
  
  DT_2B[factIndices2 ,"value"] <- NA
  dim(DT_2B)
  DT_2B <- droplevels(DT_2B)
  
  
  Y <- DT_2B[,c("env","gid","value")]
  
  y <- "value"
  gid <- "gid"
  env <- "env"
  
  X <- genoDat
  
 ### Here IDCols is the vector with 'gid', 'env' and 'value'
 
  IDCols <- IDColsList$`IDColsMod`
  
 ### IDColsMod is the vector with the original IDs  for output
  IDColsMod <- IDColsList$`IDCols`
  
 ###
  
  if(!is.null(KG)){
    method <- NULL
  }
  
  Fixed <- FixedTerm
  fixed= model.matrix(~ 0+env,DT_2B)
  
 
  
  if(fitEnvModels==FALSE & is.null(KE) & !is.null(KG) & is.null(method)){ 
    
    ## Creating kernel models with EnvRtype::get_kernel
    
    system.time({
      MM = EnvRtype::get_kernel(K_G = KG, y=y, gid = gid, env = env, data = DT_2B, model = "MM")
    })
    
    system.time({
      MDs = EnvRtype::get_kernel(K_G = KG, y=y, gid = gid, env = env, data = DT_2B, model = "MDs")
    })
    
    ### Fit heterogeneous variance using BGGE    
    
    MDe <- get_kernel_MDe(Y,KG,KE,intercept.random=FALSE,dimension_KE=NULL)

  

    fixed= model.matrix(~ 0+env,DT_2B)
    
    system.time({
      fit_MM= EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MM, fixed=fixed)
    })
    
    
    system.time({
      fit_MDs= EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MDs, fixed=fixed)
    })
    
    
    y_MDe <- DT_2B[,"value"]
    NE <- table(DT_2B$env)
    
    system.time({
      fit_MDe <- BGGE(y_MDe,K=MDe,XF=fixed,ne=NE)
    })
    
    digits <- 3
    VarComp = Vcomp.BGGE(model = fit_MDe, env = Y$env, 
                         gid = Y$gid, digits = digits)
    
    fit_MDe_Out = list(yHat = fit_MDe$yHat, varE = fit_MDe$varE, random = fit_MDe$K, 
                       BGGE = fit_MDe, VarComp = VarComp)
    
    corMM_LOT_CV <- cor(fit_MM$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"])
    corMDs_LOT_CV <- cor(fit_MDs$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"])
    corMDe_LOT_CV <- cor(fit_MDe_Out$yHat[tstIndices2],DT_2A[DT_tstIndices2,"value"])
    
    varMM_LOT_CV <- fit_MM$VarComp
    varMDs_LOT_CV <- fit_MDs$VarComp
    varMDe_LOT_CV <- fit_MDe_Out$VarComp
   
  }else if(fitEnvModels ==FALSE & is.null(KE) & is.null(KG) & !is.null(method)){
    if(method=="GB"){
      ## Creating kernel models with EnvRtype::get_kernel
      
      system.time({
        MM_GB = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GB",dimension_KE=NULL)
      })
      
      system.time({
        MDs_GB =get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GB",dimension_KE=NULL)
      })
      
      
      system.time({
        MDe_GB <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GB",dimension_KE=NULL)
        
      })
      
      fixed=model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_MM_GB=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MM_GB, fixed=fixed)
      })
      
      
      system.time({
        fit_MDs_GB=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MDs_GB, fixed=fixed)
      })
	  
      
      ###Fit heterogeneous variance using BGGE    
      
      y_MDe <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      system.time({
        fit_MDe_GB <- BGGE::BGGE(y_MDe,K=MDe_GB,XF=fixed,ne=NE)
      })
      
      digits <- 3
      VarComp = Vcomp.BGGE(model = fit_MDe_GB, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      
      fit_MDe_GB_Out = list(yHat = fit_MDe_GB$yHat, varE = fit_MDe_GB$varE, random = fit_MDe_GB$K, 
                            BGGE = fit_MDe_GB, VarComp = VarComp)
      
      
      corMM_LOT_CV <- cor(fit_MM_GB$yHat[factIndices2],DT_2A[DT_factIndices2,"value"],use="pairwise.complete.obs")
      corMDs_LOT_CV <- cor(fit_MDs_GB$yHat[factIndices2],DT_2A[DT_factIndices2,"value"],use="pairwise.complete.obs")
      corMDe_LOT_CV <- cor(fit_MDe_GB_Out$yHat[factIndices2],DT_2A[DT_factIndices2,"value"],use="pairwise.complete.obs")
      
      varMM_LOT_CV <- fit_MM_GB$VarComp
      varMDs_LOT_CV <- fit_MDs_GB$VarComp
      varMDe_LOT_CV <- fit_MDe_GB_Out$VarComp
          
   
   
      fit_MM_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_MM_GB$yHat[factIndices2])
      fit_MDs_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_MDs_GB$yHat[factIndices2])
      fit_MDe_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_MDe_GB_Out$yHat[factIndices2])
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
   
    
    } 
	if(method=="GK"){
      ## Creating kernel models with EnvRtype::get_kernel
      
      system.time({
        MM_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GK",dimension_KE=NULL)
      })
      
      system.time({
        MDs_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GK",dimension_KE=NULL)
      })
      
      ### Fit heterogeneous variance using BGGE    
      system.time({
        MDe_GK <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GK",dimension_KE=NULL)
        
      })
      
####      
      
      fixed=model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_MM_GK=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MM_GK, fixed=fixed)
      })
      
      
      system.time({
        fit_MDs_GK=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MDs_GK, fixed=fixed)
      })
      
      ### MDe
      
      y_MDe <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      system.time({
        fit_MDe_GK <- BGGE::BGGE(y_MDe,K=MDe_GK,XF=fixed,ne=NE)
      })
      
      digits <- 3
      VarComp = Vcomp.BGGE(model = fit_MDe_GK, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      
      fit_MDe_GK_Out = list(yHat = fit_MDe_GK$yHat, varE = fit_MDe_GK$varE, random = fit_MDe_GK$K, 
                            BGGE = fit_MDe_GK, VarComp = VarComp)
      
      ###
      
      corMM_LOT_CV <- cor(fit_MM_GK$yHat[factIndices2],DT_2A[DT_factIndices2,"value"],use="pairwise.complete.obs")
      corMDs_LOT_CV <- cor(fit_MDs_GK$yHat[factIndices2],DT_2A[DT_factIndices2,"value"],use="pairwise.complete.obs")
      corMDe_LOT_CV <- cor(fit_MDe_GK_Out$yHat[factIndices2],DT_2A[DT_factIndices2,"value"],use="pairwise.complete.obs")
      
      varMM_LOT_CV <- fit_MM_GK$VarComp
      varMDs_LOT_CV <- fit_MDs_GK$VarComp
      varMDe_LOT_CV <- fit_MDe_GK_Out$VarComp
      
	     	  
	  fit_MM_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_MM_GK$yHat[factIndices2])
      fit_MDs_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_MDs_GK$yHat[factIndices2])
      fit_MDe_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_MDe_GK_Out$yHat[factIndices2])
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
	  
    }
  }else if(fitEnvModels ==TRUE & !is.null(KE) & !is.null(KG) & is.null(method)){
    
    EMM = EnvRtype::get_kernel(K_G = KG, K_E = KE, y= y, gid = gid, env = env, data = DT_2B,model = "EMM",ne=nrow(KE))
    
    EMDs = EnvRtype::get_kernel(K_G = KG, K_E = KE, y=y, gid = gid, env = env, data = DT_2B,model = "EMDs")
    
    EMDe <- get_kernel_MDe(Y,KG,KE,intercept.random=FALSE,dimension_KE=NULL)
    
    fixed=model.matrix(~0+env,DT_2B)
    
    system.time({
      fit_EMM =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMM, fixed=fixed)
    })
    
    system.time({
      fit_EMDs=EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMDs, fixed=fixed)
    })
    
    y <- DT_2B[,"value"]
    NE <- table(DT_2B$env)
    
    system.time({
      fit_EMDe <- BGGE::BGGE(y,K=EMDe,XF=fixed,ne=NE)
    })
    
    digits <-3
    VarComp = Vcomp.BGGE(model = fit_EMDe, env = Y$env, 
                         gid = Y$gid, digits = digits)
    
    fit_EMDe_Out = list(yHat = fit_EMDe$yHat, varE = fit_EMDe$varE, random = fit_EMDe$K, 
                        BGGE = fit_EMDe, VarComp = VarComp)
    
    
    corMM_LOT_CV <- cor(fit_EMM$yHat[factIndices2],DT_2A[DT_factIndices2,"value"])
    corMDs_LOT_CV <- cor(fit_EMDs$yHat[factIndices2],DT_2A[DT_factIndices2,"value"])
    corMDe_LOT_CV <- cor(fit_EMDe$yHat[factIndices2],DT_2A[DT_factIndices2,"value"])
    
	fit_MM_Out <- fit_EMM
	fit_MDs_Out <- fit_EMDs
	fit_MDe_Out <- fit_EMDe_Out
	
    varMM_LOT_CV <- fit_EMM$VarComp
    varMDs_LOT_CV <- fit_EMDs$VarComp
    varMDe_LOT_CV <- fit_EMDe_Out$VarComp
	
	fit_MM_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_EMM$yHat[factIndices2])
    fit_MDs_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_EMDs$yHat[factIndices2])
    fit_MDe_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_EMDe_Out$yHat[factIndices2])
   
    colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
    colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
    colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
	
  }else if(fitEnvModels ==TRUE & !is.null(KE) & is.null(KG) & !is.null(method)){
    
    if(method=="GK"){
      system.time({ 
        EMM_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GK",dimension_KE=NULL)
      }) 
      system.time({ 
        EMDs_GK = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GK",dimension_KE=NULL)
      })
      system.time({ 
        EMDe_GK <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GK",dimension_KE=NULL)
      })
      
      fixed= model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_EMM_GK =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMM_GK, fixed=fixed)
      })
      
      system.time({
        fit_EMDs_GK =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMDs_GK, fixed=fixed)
      })
      
      y <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      
      system.time({
        fit_EMDe_GK <- BGGE::BGGE(y,K=EMDe_GK,XF=fixed,ne=NE)
      })
      
      digits <-3
      VarComp = Vcomp.BGGE(model = fit_EMDe_GK, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      fit_EMDe_GK_Out = list(yHat = fit_EMDe_GK$yHat, varE = fit_EMDe_GK$varE, random = fit_EMDe_GK$K, 
                             BGGE = fit_EMDe_GK, VarComp = VarComp)
      
      
      corMM_LOT_CV <- cor(fit_EMM$yHat[factIndices2],DT_2A[DT_factIndices2,"value"],use="pairwise.complete.obs")
      corMDs_LOT_CV <- cor(fit_EMDs$yHat[factIndices2],DT_2A[DT_factIndices2,"value"],use="pairwise.complete.obs")
      corMDe_LOT_CV <- cor(fit_EMDe$yHat[factIndices2],DT_2A[DT_factIndices2,"value"],use="pairwise.complete.obs")
    
	  fit_MM_Out <- fit_EMM
	  fit_MDs_Out <- fit_EMDs
	  fit_MDe_Out <- fit_EMDe_Out
	
      varMM_LOT_CV <- fit_EMM$VarComp
      varMDs_LOT_CV <- fit_EMDs$VarComp
      varMDe_LOT_CV <- fit_EMDe_Out$VarComp
	
	  fit_MM_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_EMM$yHat[factIndices2])
      fit_MDs_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_EMDs$yHat[factIndices2])
      fit_MDe_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_EMDe_Out$yHat[factIndices2])
   
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
	  
      
    } 
	if(method=="GB"){
      system.time({
        EMM_GB = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GB",dimension_KE=NULL)
      })
      
      system.time({
        EMDs_GB =get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GB",dimension_KE=NULL)
      })
      
      ### Fit heterogeneous variance using BGGE    
      system.time({
        EMDe_GB <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GB",dimension_KE=NULL)
        
      })
      
      
      fixed=model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_EMM_GB =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMM_GB, fixed=fixed)
      })
      
      system.time({
        fit_EMDs_GB =EnvRtype::kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=EMDs_GB, fixed=fixed)
      })
      
      y <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      
      system.time({
        fit_EMDe_GB <- BGGE::BGGE(y,K=EMDe_GB,XF=fixed,ne=NE)
      })
      
      digits <-3
      VarComp = Vcomp.BGGE(model = fit_EMDe_GB, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      fit_EMDe_GB_Out = list(yHat = fit_EMDe_GB$yHat, varE = fit_EMDe_GB$varE, random = fit_EMDe_GB$K, 
                             BGGE = fit_EMDe_GB, VarComp = VarComp)
      
      
       
      corMM_LOT_CV <- cor(fit_EMM$yHat[factIndices2],DT_2A[DT_factIndices2,"value"],use="pairwise.complete.obs")
      corMDs_LOT_CV <- cor(fit_EMDs$yHat[factIndices2],DT_2A[DT_factIndices2,"value"],use="pairwise.complete.obs")
      corMDe_LOT_CV <- cor(fit_EMDe$yHat[factIndices2],DT_2A[DT_factIndices2,"value"],use="pairwise.complete.obs")
    
	  fit_MM_Out <- fit_EMM
	  fit_MDs_Out <- fit_EMDs
	  fit_MDe_Out <- fit_EMDe_Out
	
      varMM_LOT_CV <- fit_EMM$VarComp
      varMDs_LOT_CV <- fit_EMDs$VarComp
      varMDe_LOT_CV <- fit_EMDe_Out$VarComp
	
	  fit_MM_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_EMM$yHat[factIndices2])
      fit_MDs_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_EMDs$yHat[factIndices2])
      fit_MDe_Out <- cbind.data.frame(DT_2A[DT_factIndices2,IDCols],DT_2A[DT_factIndices2,"value"],fit_EMDe_Out$yHat[factIndices2])
   
      
   
      colnames(fit_MM_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDs_Out) <- c(IDColsMod,"Obs","Pred")
      colnames(fit_MDe_Out) <- c(IDColsMod,"Obs","Pred")
    
   }
  }  
  
  cor_LOT_CV_List <- list(corMM_LOT_CV,corMDs_LOT_CV,corMDe_LOT_CV)
  var_LOT_CV_List <- list(varMM_LOT_CV,varMDs_LOT_CV,varMDe_LOT_CV)
  fit_Out_LOT_CV_List <- list(fit_MM_Out,fit_MDs_Out,fit_MDe_Out)
  
  return(list(cor_LOT_CV_List,var_LOT_CV_List,fit_Out_LOT_CV_List))
  
}


####### 
### Function to get kernel matrix for EMDe 

get_kernel_MDe <- function(Y,KG,KE,intercept.random=FALSE,dimension_KE=NULL){
  
  ne = length(unique(Y$env))
  Zg <- stats::model.matrix(~0 + gid, Y)
  colnames(Zg) = gsub(colnames(Zg), pattern = "gid", replacement = "")
  ng <- length(unique(Y$gid))
  
  K_G = KG 
  K_E = KE
  
  model_b <- "MDe"
  
 # Kde = getK(Y = Y, setKernel = K_G, model = model_b, intercept.random = intercept.random) 
  
  Kde = BGGE::getK(Y = Y, X= X,kernel = "GK", model = model_b, intercept.random = intercept.random) 
  
  
  names(Kde)[grep(names(Kde),pattern="^G$")] <- paste0("KG_", names(Kde)[grep("G",names(Kde))])
  names(Kde)[grep("KG_G$",names(Kde),invert = T)] <- paste0("KGE_", names(Kde)[grep("KG_G$",names(Kde),invert = T)])
  
  
  obs_GxE = paste0(Y$env, ":", Y$gid) 
  
  K <- Kde
  for (j in 1:length(K)) colnames(K[[j]]$Kernel) = rownames(K[[j]]$Kernel) = obs_GxE
  
  if(!is.null(KE)){
    if (is.null(dimension_KE))
      dimension_KE <- "q"
    
    if (dimension_KE == "q") {
      K_Em = list()
      Jg = matrix(1, ncol = ng, nrow = ng)
      colnames(Jg) = rownames(Jg) = levels(Y$gid)
      for (q in 1:length(K_E)) K_Em[[q]] = kronecker(K_E[[q]], 
                                                     Jg, make.dimnames = T)
      for (q in 1:length(K_Em)) K_Em[[q]] = K_Em[[q]][rownames(K_Em[[q]]) %in% 
                                                        obs_GxE, colnames(K_Em[[q]]) %in% obs_GxE]
    }
    
    if (dimension_KE == "n") {
      K_Em <- K_E
      for (j in 1:length(K_Em)) colnames(K_Em[[j]]) = rownames(K_Em[[j]]) = obs_GxE
      for (q in 1:length(K_Em)) K_Em[[q]] = K_Em[[q]][rownames(K_Em[[q]]) %in% 
                                                        obs_GxE, colnames(K_Em[[q]]) %in% obs_GxE]
    }
    
    
    h <- length(K_E)
    n <- length(K)
    K_e <- c()
    for (q in 1:h) K_e[[q]] = list(Kernel = K_Em[[q]], Type = "D")
    names(K_e) <- paste0("KE_", names(K_E))
    
    K_f <- Map(c, c(K, K_e)) 
    
  }else {K_f <- K } 
  
  return(K_f)
}


####

#MM_GB = get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GB",dimension_KE=NULL)

get_geno_kernel <- function(Y,X,KG,KE,intercept.random=FALSE,model,method,dimension_KE=NULL){
  
  ne = length(unique(Y$env))
  Zg <- stats::model.matrix(~0 + gid, Y)
  colnames(Zg) = gsub(colnames(Zg), pattern = "gid", replacement = "")
  ng <- length(unique(Y$gid))
  
  K_G = KG 
  K_E = KE
  
  model_b <- model
  
  if(is.null(KG)){
    if(method=="GB"){
      K= BGGE:getK(Y = Y,X=X, kernel = "GB", model = model_b, intercept.random = intercept.random) 
    }else if(method=="GK"){
      K = BGGE::getK(Y = Y, X= X,kernel = "GK", model = model_b, intercept.random = intercept.random) 
    }
  }else if(!is.null(KG)){
    
    K= BGGE::getK(Y = Y, setKernel = K_G, model = model_b, intercept.random = intercept.random) 
  }
  
  names(K)[grep(names(K),pattern="^G$")] <- paste0("KG_", names(K)[grep("^G$",names(K))])
  names(K)[grep("KG_G$",names(K),invert = T)] <- paste0("KGE_", names(K)[grep("KG_G$",names(K),invert = T)])
  
  obs_GxE = paste0(Y$env, ":", Y$gid) 
  
  for (j in 1:length(K)) colnames(K[[j]]$Kernel) = rownames(K[[j]]$Kernel) = obs_GxE
  
  if(!is.null(KE)){
    if (is.null(dimension_KE))
      dimension_KE <- "q"
    
    if (dimension_KE == "q") {
      K_Em = list()
      Jg = matrix(1, ncol = ng, nrow = ng)
      colnames(Jg) = rownames(Jg) = levels(Y$gid)
      for (q in 1:length(K_E)) K_Em[[q]] = kronecker(K_E[[q]], 
                                                     Jg, make.dimnames = T)
      for (q in 1:length(K_Em)) K_Em[[q]] = K_Em[[q]][rownames(K_Em[[q]]) %in% 
                                                        obs_GxE, colnames(K_Em[[q]]) %in% obs_GxE]
    }
    
    if (dimension_KE == "n") {
      K_Em <- K_E
      for (j in 1:length(K_Em)) colnames(K_Em[[j]]) = rownames(K_Em[[j]]) = obs_GxE
      for (q in 1:length(K_Em)) K_Em[[q]] = K_Em[[q]][rownames(K_Em[[q]]) %in% 
                                                        obs_GxE, colnames(K_Em[[q]]) %in% obs_GxE]
    }
    
    
    h <- length(K_E)
    n <- length(K)
    K_e <- c()
    for (q in 1:h) K_e[[q]] = list(Kernel = K_Em[[q]], Type = "D")
    names(K_e) <- paste0("KE_", names(K_E))
    
    K_f <- Map(c, c(K, K_e)) 
    
  }else {K_f <- K } 
  
  return(K_f)
}


#### Function to extract variance components and estimate CI..

# Vcomp.BGGE <- function(model, env, gid, digits = digits, 
                       # alfa = 0.1){
  # t = length(unique(gid))
  # e = length(unique(env))
  # n = t * e
  # K = model$K
  # size = length(K)
  # comps = data.frame(matrix(NA, ncol = 3, nrow = size))
  # VarE = data.frame(matrix(NA, ncol = 3, nrow = 1))
  # names(comps) = names(VarE) = c("K", "Var", "SD.var")
  # for (k in 1:size) {
    # comps[k, 1] = names(K)[k]
    # comps[k, 2] = round(K[[k]]$varu, digits)
    # comps[k, 3] = round(K[[k]]$varu.sd, digits)
  # }
  # VarE[1, 1] = "Residual"
  # VarE[1, 2] = round(model$varE, digits)
  # VarE[1, 3] = round(model$varE.sd, digits)
  # comps = rbind(comps, VarE)
  # comps$Type <- comps$K
  # comps$Type[grep(comps$K, pattern = "KGE_")] = "GxE"
  # comps$Type[grep(comps$K, pattern = "KG_")] = "Genotype (G)"
  # comps$Type[grep(comps$K, pattern = "^E$")] = "GxE"
  # comps$Type[grep(comps$K, pattern = "KE_")] = "Environment (E)"
  # comps$CI_upper = NA
  # comps$CI_lower = NA
  # ENV = which(comps$Type %in% "Environment (E)")
  # GID = which(comps$Type %in% "Genotype (G)")
  # GE = which(comps$Type %in% "GxE")
  # R = which(comps$Type %in% "Residual")
  
  # #### Upper CI
  # comps$CI_upper[ENV] = (n - e) * comps$Var[ENV]/qchisq((alfa/2), 
                                                        # n - e)
  # comps$CI_upper[GID] = (n - t) * comps$Var[GID]/qchisq((alfa/2), 
                                                        # n - t)
  # comps$CI_upper[GE] = (n - t - e) * comps$Var[GE]/qchisq((alfa/2), 
                                                          # n - t - e)
  # comps$CI_upper[R] = (n - t - e) * comps$Var[R]/qchisq((alfa/2), 
                                                        # n - t - e)
  
  # #### Lower CI
  # comps$CI_lower[ENV] = (n - e) * comps$Var[ENV]/qchisq((1 - 
                                                           # alfa/2), n - e)
  # comps$CI_lower[GID] = (n - t) * comps$Var[GID]/qchisq((1 - 
                                                           # alfa/2), n - t)
  # comps$CI_lower[GE] = (n - t - e) * comps$Var[GE]/qchisq((1 - 
                                                             # alfa/2), n - t - e)
  # comps$CI_lower[R] = (n - t - e) * comps$Var[R]/qchisq((1 - 
                                                           # alfa/2), n - t - e)
  
  
  # comps$CI_upper = round(comps$CI_upper, digits)
  # comps$CI_lower = round(comps$CI_lower, digits)
  # comps <- comps[, c(4, 1:2, 6, 5, 3)]
  
  # p = c("KG_", "KE_", "KGE_")
  # for (i in 1:3) comps$K = gsub(x = comps$K, pattern = p[i], 
                                # replacement = "")
  # return(comps)
# }



maskTargetSet <- function(DT_List,maskVar,maskVarLev,maskProp,LocME,YrME){

  nTrt <- 1
  DT_1_Filt_List <- DT_List
  DT_1 <- DT_1_Filt_List[[nTrt]]
  genoDat <- genoDat_List[[nTrt]]
  trait <- traits[nTrt]
  DT_Msk_List <- list()
 
  if(LocME == "All"){
		DT_1A <- DT_1
  }else if(LocME != "All"){
	    locInd <- which(DT_1$Loc %in% LocME)
		DT_1A <- DT_1[locInd,]
  } 
 
  if(YrME =="All"){ 
		DT_1B <- DT_1A
  }else if(YrME != "All"){ 
		yrInd <- which(DT_1A$Year %in% YrME)
		DT_1B <- DT_1A[yrInd,] 
	 }

  
  DT_2 <- DT_1B
  dim(DT_2)
  
   
  nanInd <-   which(is.nan(DT_2[,trait]))
  if(length(nanInd)>0){DT_2 <- DT_2[-nanInd,]}
  
  DT_2 <- droplevels(DT_2)
  
  maskFactCol <- which(colnames(DT_2) %in% maskFact)
  maskFactInd <- which(DT_2[,maskFactCol] %in% maskFactLev)
  nMaskFact <- length(maskFactInd)
  maskInd <- sample(c(1:nMaskFact),nMaskFact*maskProp,replace=FALSE)
  
  DT_2[maskInd,Trait] <- NA

  DT_Msk_List[[nTrt]] <- DT_2

  return(DT_Msk_List) 
}




# ================================================================
# get_kinship_kernel
# Standardized kernel construction for multi-environment GP
# ================================================================
# Y: data.frame with columns "env", "gid" (and optional response)
# X: optional marker matrix (rownames = gid); used when K_G is NULL
# K_G: optional named list of genotype kernels (gid x gid)
# K_E: optional named list of environment kernels:
#      - if dimension_KE = "q": env x env
#      - if dimension_KE = "n": obs x obs (rownames/colnames = paste0(env, ":", gid))
# model: one of c("SM","MM","MDs","MDe","EMM","EMDs","EMDe","RNMM","RNMDs","RNMDe")
# method: "GB" or "GK" (only used when K_G is NULL and X is provided)
# dimension_KE: "q" or "n" (default "q" if K_E given)
# bandwidth: numeric or vector (for GK)
# quantil: numeric in (0,1) (for GK distance scale)
# reaction: optional logical override; if NULL it is inferred from 'model'
# intercept.random: add KG_Gi random intercept (Type="D")
#
# Returns: a flat named list of kernel entries:
#   Each entry: list(Kernel = <n x n matrix>, Type = "D" or "BD")
#

get_kinship_kernels <- function(
  Y,
  X = NULL,
  K_G = NULL,
  K_E = NULL,
  intercept.random = FALSE,
  model = "MM",
  method = c("GB","GK"),
  dimension_KE = NULL,
  bandwidth = 1,
  quantil = 0.5,
  reaction = NULL
) {

  # ------------------------- checks & setup -------------------------
  stopifnot(all(c("env","gid") %in% names(Y)))
  Y <- as.data.frame(Y)
  Y$env <- factor(Y$env)
  Y$gid <- factor(Y$gid)

  n  <- nrow(Y)
  env_lv <- levels(Y$env)
  gid_lv <- levels(Y$gid)
  nEnv   <- length(env_lv)
  nGid   <- length(gid_lv)

  # Design matrices (observation order!)
  Ze <- stats::model.matrix(~ 0 + Y$env)  ; colnames(Ze) <- env_lv   # n x nEnv
  Zg <- stats::model.matrix(~ 0 + Y$gid)  ; colnames(Zg) <- gid_lv   # n x nGid
  obs <- paste0(Y$env, ":", Y$gid)

  # Warn if repeated (gid, env) cells
  if (any(table(Y$env, Y$gid) > 1)) {
    warning("There are replicated (env, gid) cells; kernels are built on the row-level observation index.")
  }

  # Parse model -> base and reaction
  .parse_model <- function(m, rxn) {
    m <- match.arg(m, c("SM","MM","MDs","MDe","EMM","EMDs","EMDe","RNMM","RNMDs","RNMDe"))
    if (grepl("^RN", m)) {
      base <- sub("^RN", "", m); rn <- TRUE
    } else if (grepl("^EM", m)) {
      base <- sub("^E", "", m); rn <- FALSE
    } else {
      base <- m; rn <- isTRUE(rxn)  # allow manual override only for bare models
    }
    list(base = base, rn = rn)
  }
  
  pm <- .parse_model(model, reaction)
  base_model <- pm$base   # "SM"|"MM"|"MDs"|"MDe"
  do_rn      <- pm$rn

  method <- match.arg(method)

  # Helper: align matrix to obs order using dimnames (for KE "n")
  .align_to_obs <- function(M, obs_names) {
    if (is.null(rownames(M)) || is.null(colnames(M))) {
      stop("Alignment requires row/col names on the matrix.")
    }
    ix <- match(obs_names, rownames(M))
    iy <- match(obs_names, colnames(M))
    if (anyNA(ix) || anyNA(iy)) stop("Obs names of KE (dimension_KE='n') do not match Y order.")
    M[ix, iy, drop = FALSE]
  }

  # ------------------------- build genetic side (G) -------------------------
  G_list <- list()

  if (!is.null(K_G)) {
    if (is.matrix(K_G)) K_G <- list(G = K_G)
    if (is.null(names(K_G))) names(K_G) <- paste0("G", seq_along(K_G))

    for (g in seq_along(K_G)) {
      Kg <- K_G[[g]]
      if (is.null(rownames(Kg)) || is.null(colnames(Kg))) {
        stop("Each K_G matrix must have gid row/col names.")
      }
      
	  Kg <- Kg[gid_lv, gid_lv, drop = FALSE]                       # reorder by subjects
      ## Kernel for user provided G
	  Gobs <- Zg %*% Kg %*% t(Zg)                                  # n x n
      rownames(Gobs) <- colnames(Gobs) <- obs
      nm <- if (length(K_G) == 1) "KG_G" else paste0("KG_G_", names(K_G)[g])
      G_list[[nm]] <- list(Kernel = Gobs, Type = "D")
    }

  } else if (is.null(K_G) & !is.null(X)) {
    if (is.null(rownames(X))) stop("X must have rownames equal to gid.")
    if (!all(gid_lv %in% rownames(X))) {
      miss <- setdiff(gid_lv, rownames(X)); stop("Genotypes missing in X: ", paste(miss, collapse=", "))
    }
    X <- X[gid_lv, , drop = FALSE]

    if (method == "GB") {
	## Kernel for GB method
      Kg <- tcrossprod(X) / ncol(X)                                # gid x gid
      Gobs <- Zg %*% Kg %*% t(Zg)
      rownames(Gobs) <- colnames(Gobs) <- obs
      G_list[["KG_G"]] <- list(Kernel = Gobs, Type = "D")
    } else {  
	 ## Gaussian Kernel 
      D <- as.matrix(stats::dist(X))^2
      if (length(bandwidth) < 1) bandwidth <- 1
      for (i in seq_along(bandwidth)) {
        Kg <- exp(-bandwidth[i] * D / stats::quantile(D, probs = quantil))
        Gobs <- Zg %*% Kg %*% t(Zg)
        rownames(Gobs) <- colnames(Gobs) <- obs
        nm <- if (length(bandwidth) == 1) "KG_G" else paste0("KG_G_bw", i)
        G_list[[nm]] <- list(Kernel = Gobs, Type = "D")
      }
    }

  } else {
    # default Ig
    Gobs <- Zg %*% diag(nGid) %*% t(Zg)                            # same-gid across envs
    rownames(Gobs) <- colnames(Gobs) <- obs
    G_list[["KG_G"]] <- list(Kernel = Gobs, Type = "D")
    message("K_G and X were NULL; using identity in gid space (KG_G).")
  }

  # ------------------------- base MDs / MDe GE -------------------------
  OUT <- G_list

  if (base_model == "MDs") {
  ## 
    E_all <- Ze %*% t(Ze)  # == tcrossprod(Ze)
    for (nm in names(G_list)) {
      OUT[[paste0("KG_GE", sub("^KG_G_?", "", nm))]] <-
        list(Kernel = G_list[[nm]]$Kernel * E_all, Type = "BD")
    }
  } else if (base_model == "MDe") {
    for (nm in names(G_list)) {
      Gobs <- G_list[[nm]]$Kernel
	  ## Block-wise (BD) kernel for each of the envs
      for (i in seq_len(nEnv)) {
        Bi <- Ze[, i, drop = FALSE] %*% t(Ze[, i, drop = FALSE])   # per-env block
        OUT[[paste0("KG_GE_", env_lv[i], sub("^KG_G_?", "", nm))]] <-
          list(Kernel = Gobs * Bi, Type = "BD")
      }
    }
  } else if (base_model %in% c("MM","SM")) {
    # nothing extra; keep G only
  } else {
    stop("Unknown base model: ", base_model)
  }

  # ------------------------- environment side (KE) -------------------------
  E_obs <- list()
  if (!is.null(K_E)) {
    if (is.null(dimension_KE)) dimension_KE <- "q"
    if (is.matrix(K_E)) K_E <- list(E = K_E)
    if (is.null(names(K_E))) names(K_E) <- paste0("E", seq_along(K_E))

    if (dimension_KE == "q") {
      for (e in seq_along(K_E)) {
	  
        KEe <- K_E[[e]]
        if (is.null(rownames(KEe)) || is.null(colnames(KEe))) {
          stop("K_E[['", names(K_E)[e], "']] must have env row/col names when dimension_KE='q'.")
        }
		### Env Kernel for enviromics enriched models 
        KEe <- KEe[env_lv, env_lv, drop = FALSE]
        Eo  <- Ze %*% KEe %*% t(Ze)
        rownames(Eo) <- colnames(Eo) <- obs
        E_obs[[names(K_E)[e]]] <- Eo
        OUT[[paste0("KE_", names(K_E)[e])]] <- list(Kernel = Eo, Type = "D")
      }
    } else if (dimension_KE == "n") {
      for (e in seq_along(K_E)) {
        Eo <- .align_to_obs(K_E[[e]], obs)
        rownames(Eo) <- colnames(Eo) <- obs
        E_obs[[names(K_E)[e]]] <- Eo
        OUT[[paste0("KE_", names(K_E)[e])]] <- list(Kernel = Eo, Type = "D")
      }
    } else {
      stop("dimension_KE must be 'q' or 'n'.")
    }
  }

  # ------------------------- reaction-norm terms (RN*) -------------------------
  if (do_rn && length(E_obs) > 0) {
    # RNMM/RNMDs: dense across envs (Type = "D")
    if (base_model %in% c("MM","MDs")) {
      for (g in names(G_list)) {
        Gobs <- G_list[[g]]$Kernel
        gkey <- sub("^KG_G_?", "", g)
		
        for (e in names(E_obs)) {
          GE <- Gobs * E_obs[[e]]
		  
          OUT[[paste0("KGE", gkey, "_G", e)]] <- list(Kernel = GE, Type = "D")
        }
      }
    }
    # RNMDe: per-environment blocks (Type = "BD")
    if (base_model == "MDe") {
      for (g in names(G_list)) {
        Gobs <- G_list[[g]]$Kernel
        gkey <- sub("^KG_G_?", "", g)
        for (e in names(E_obs)) {
		### Reaction norm kernel 
          GE_full <- Gobs * E_obs[[e]]
		## BD kernels for RN 
          for (i in seq_len(nEnv)) {
            Bi <- Ze[, i, drop = FALSE] %*% t(Ze[, i, drop = FALSE])
            OUT[[paste0("KGE", gkey, "_G", e, "_", env_lv[i])]] <-
              list(Kernel = GE_full * Bi, Type = "BD")
          }
        }
      }
    }
  } else if (do_rn && length(E_obs) == 0) {
    message("Reaction-norm requested but K_E is NULL; no RN terms were added.")
  }

  # ------------------------- random intercept (optional) -------------------------
  if (isTRUE(intercept.random)) {
    Gi <- Zg %*% diag(nGid) %*% t(Zg)
    rownames(Gi) <- colnames(Gi) <- obs
    OUT[["KG_Gi"]] <- list(Kernel = Gi, Type = "D")
  }

  OUT
}
  
  


  
# ================================================================
# fit_kernel_models
#   Unified wrapper to fit multi-kernel, multi-environment models
#   using either BGGE (internal Gibbs sampler) or BGLR (RKHS).
#
# Inputs
#   y            : response column name (character) OR numeric vector
#   data         : data.frame with at least columns env, gid, and y (if y is a name)
#   random       : list of kernels from get_geno_kernel_v3()
#                  each element: list(Kernel=<n x n>, Type="D"|"BD")
#   fixed        : optional design matrix (n x p) of fixed effects (e.g. ~0+env)
#   env, gid     : column names in 'data' for environment and genotype
#   engine       : "BGGE" or "BGLR"
#   iterations   : MCMC total iterations
#   burnin       : burn-in iterations
#   thining      : thinning interval
#   tol, R2      : BGGE internals (spectral threshold; prior R2 split)
#   digits       : rounding for variance components table
#   verbose      : logical or integer for print cadence
#
# Returns
#   list(yHat, varE, random, fit, VarComp, engine)
#     - 'random' mirrors BGGE style:
#         $<kernel>$u     : fitted random effect per observation (n)
#         $<kernel>$varu  : variance component estimate (if available)
#         $<kernel>$u.sd  : (BGGE) posterior sd of u; (BGLR) NA if not available
#         $<kernel>$varu.sd : (BGGE) posterior sd; (BGLR) NA if not available
# ================================================================

fit_kernel_models <- function(
  y,
  env,
  gid,
  uniqID,
  Data = NULL,
  random = NULL,
  fixed = NULL,
  engine = c("BGGE","BGLR"),
  addCol = NULL,
  verbose = FALSE,
  iterations = 1000,
  burnin = 200,
  thining = 10,
  tol = 1e-10,
  R2 = 0.5,
  digits = 4
){

  engine <- match.arg(engine)
  if (is.null(random) || !length(random)) stop("Missing 'random' kernels (from get_geno_kernel_v3).")

  Obs <- "Obs"
  isTest <- "isTest"
  
  print(addCol)


  # ----- Build Y (env, gid, y) in observation order -----
  if (is.character(y)) {
    if (is.null(Data)) stop("When 'y' is a column name, 'Data' must be provided.")
	
    if (!all(c(env, gid, y) %in% names(Data))) stop("env/gid/y not found in 'Data'.")
	
	if(!is.null(addCol) & any(colnames(Data) %in% addCol)){
			Y <- data.frame(env = Data[[env]], gid = Data[[gid]], y = Data[[y]], Obs=Data[[Obs]], uniqID=Data[[uniqID]], isTest=Data[[isTest]], addCol = Data[[addCol]], stringsAsFactors = FALSE)
	}else if(is.null(addCol)){ 
			Y <- data.frame(env = Data[[env]], gid = Data[[gid]], y = Data[[y]], Obs=Data[[Obs]], uniqID=Data[[uniqID]],isTest=Data[[isTest]], stringsAsFactors = FALSE)
	}
  }else {
    if (is.null(Data) || !all(c(env, gid) %in% names(Data))) {
      stop("When 'y' is a numeric vector, provide 'Data' with env and gid columns.")
    }
    if (length(y) != nrow(Data)) stop("Length of 'y' must match nrow(Data).")
    if(!is.null(addCol) & any(colnames(Data) %in% addCol)){   
      Y <- data.frame(env = Data[[env]], gid = Data[[gid]], y = as.numeric(y), Obs=Data[[Obs]], uniqID=Data[[uniqID]], isTest=Data[[isTest]],addCol= Data[[addCol]],stringsAsFactors = FALSE)
	}else{
	  Y <- data.frame(env = Data[[env]], gid = Data[[gid]], y = as.numeric(y), Obs=Data[[Obs]], uniqID=Data[[uniqID]], isTest=Data[[isTest]], stringsAsFactors = FALSE)
	}
  }
  
  
  Y$env <- factor(Y$env); Y$gid <- factor(Y$gid)
  n  <- nrow(Y)
  obs <- paste0(Y$env, ":", Y$gid)

  # ----- Align every kernel to current obs order (safeguard) -----
  align_to_obs <- function(M, obs_names) {
    if (is.null(rownames(M)) || is.null(colnames(M)))
      stop("All kernels must have row/col names matching 'paste(env,\":\",gid)'.")
    ix <- match(obs_names, rownames(M)); iy <- match(obs_names, colnames(M))
    if (anyNA(ix) || anyNA(iy)) stop("Kernel names do not match current obs order.")
    M[ix, iy, drop = FALSE]
  }
  
### Align kernel to observations 
  
  K_aligned <- lapply(random, function(k) {
    K <- align_to_obs(k$Kernel, obs)
    list(Kernel = K, Type = k$Type)
  })
  names(K_aligned) <- names(random)

# ----- Fixed effects matrix (optional) -----

  XF <- NULL
  if (!is.null(fixed)) {
    if (!is.matrix(fixed)) fixed <- as.matrix(fixed)
    if (nrow(fixed) != n) stop("fixed must have nrow equal to number of observations.")
    XF <- fixed
  }

  # ======================================================================
  # BGGE BACKEND (internal Gibbs; groups rows by environment for BD)
  # ======================================================================
  if (engine == "BGGE"){

    # ---- Reorder to make BD blocks contiguous by environment ----
    ord <- order(Y$env, Y$gid)
    Y_ord <- Y[ord, , drop = FALSE]
    y_ord <- Y_ord$y
    
	if (!is.null(XF)) XF_ord <- XF[ord, , drop = FALSE] else XF_ord <- NULL
    ne_vec <- as.vector(table(Y_ord$env))

    K_ord <- lapply(K_aligned, function(k) {
      Ko <- k$Kernel[ord, ord, drop = FALSE]
      list(Kernel = Ko, Type = k$Type)
    })
	
 ### BGGE Function (from the original package)

    BGGE <- function(y, K, XF = NULL, ne, ite = 1000, burn = 200, 
        thin = 3, verbose = FALSE, tol = 1e-10, R2 = 0.5) {
        
		dcondb <- function(n, media, vari) {
            sd <- sqrt(vari)
            return(rnorm(n, media, sd))
        }
        dcondsigb <- function(b, deltav, n, nu, Sc) {
            z <- sum(b^2 * deltav)
            return(1/rgamma(1, (n + nu)/2, (z + nu * Sc)/2))
        }
		
        dcondsigsq <- function(Aux, n, nu, Sce) {
            return(1/rgamma(1, (n + nu)/2, crossprod(Aux)/2 + 
                Sce/2))
        }
		
        rmvnor <- function(n, media, sigma) {
            z <- rnorm(n)
            return(media + crossprod(chol(sigma), z))
        }
		
        eig <- function(K, tol) {
            ei <- eigen(K)
            fil <- which(ei$values > tol)
            return(list(ei$values[fil], ei$vectors[, fil]))
        }
		
        setDEC <- function(K, tol, ne) {
            sK <- vector("list", length = length(K))
            typeM <- sapply(K, function(x) x$Type)
            if (!all(typeM %in% c("BD", "D"))) 
                stop("Matrix should be of types BD or D")
            if (missing(ne)) {
                if (any(typeM == "BD")) 
                  stop("For type BD, number of subjects in each sub matrices should be provided")
            }
            else {
                if (length(ne) <= 1 & any(typeM == "BD")) 
                  stop("ne invalid. For type BD, number of subjects in each sub matrices should be provided")
                nsubK <- length(ne)
                if (nsubK > 1) {
                  posf <- cumsum(ne)
                  posi <- cumsum(c(1, ne[-length(ne)]))
                }
            }
            for (i in 1:length(K)){
                if (K[[i]]$Type == "D") {
                  tmp <- list()
                  ei <- eig(K[[i]]$Kernel, tol)
                  tmp$s <- ei[[1]]
                  tmp$U <- ei[[2]]
                  tmp$tU <- t(ei[[2]])
                  tmp$nr <- length(ei[[1]])
                  tmp$type <- "D"
                  tmp$pos <- NA
                  sK[[i]] <- list(tmp)
                }
		        if (K[[i]]$Type == "BD") {
                  cont <- 0
                  tmp <- list()
                  for (j in 1:nsubK) {
                    Ktemp <- K[[i]]$Kernel[(posi[j]:posf[j]), 
                      (posi[j]:posf[j])]
                    ei <- eig(Ktemp, tol)
                    if (length(ei[[1]]) != 0) {
                      cont <- cont + 1
                      tmp[[cont]] <- list()
                      tmp[[cont]]$s <- ei[[1]]
                      tmp[[cont]]$U <- ei[[2]]
                      tmp[[cont]]$tU <- t(ei[[2]])
                      tmp[[cont]]$nr <- length(ei[[1]])
                      tmp[[cont]]$type <- "BD"
                      tmp[[cont]]$pos <- c(posi[j], posf[j])
                    }
                  }
                  if (length(tmp) > 1) {
                    sK[[i]] <- tmp
                  }
                  else {
                    sK[[i]] <- list(tmp[[1]])
                  }
                }
            }
            return(sK)
        }
        if (as.numeric(verbose) != 0) {
            cat("Setting parameters...", "\n", "\n")
        }
		
        y <- as.numeric(y)
        yNA <- is.na(y)
        whichNa <- which(yNA)
        nNa <- length(whichNa)
        mu <- mean(y, na.rm = TRUE)
        n <- length(y)
        if (nNa > 0) {
            y[whichNa] <- mu
        }
		
        if (is.null(names(K))) {
            names(K) <- paste("K", seq(length(K)), sep = "")
        }
		
        if (!is.null(XF)){
            Bet <- solve(crossprod(XF), crossprod(XF, y))
            nBet <- length(Bet)
            tXX <- solve(crossprod(XF))
        }
		
        nk <- length(K)
        nr <- numeric(length(K))
        typeM <- sapply(K, function(x) x$Type)
        if (!all(typeM %in% c("BD", "D"))) 
            stop("Matrix should be of types BD or D")
        if (length(ne) == 1 & any(typeM == "BD")) 
            stop("Type BD should be used only for block diagonal matrices")
			
        Ei <- setDEC(K = K, ne = ne, tol = tol)
        nCum <- sum(seq(1, ite)%%thin == 0)
        chain <- vector("list", length = 3)
        names(chain) <- c("mu", "varE", "K")
        chain$varE <- numeric(nCum)
        chain$mu <- numeric(nCum)
        chain$K <- vector("list", length = nk)
        names(chain$K) <- names(K)
        chain$K[seq(nk)] <- list(list(varU = numeric(nCum)))
        cpred <- vector("list", length = nk)
        names(cpred) <- names(K)
        cpred[seq(nk)] <- list(U = matrix(NA_integer_, nrow = nCum, 
            ncol = n))
			
	    
        nu <- 3
        Sce <- (nu + 2) * (1 - R2) * var(y, na.rm = TRUE)
        Sc <- numeric(length(K))
        for (i in 1:length(K)) {
            Sc[i] <- (nu + 2) * R2 * var(y, na.rm = T)/mean(diag(K[[i]]$Kernel))
        }
        tau <- 0.01
        u <- list()
        for (j in 1:nk) {
            u[[j]] <- rnorm(n, 0, 1/(2 * n))
        }
        sigsq <- var(y)
        sigb <- rep(0.2, nk)
        temp <- y - mu
        if (!is.null(XF)) {
            B.mcmc <- matrix(0, nrow = nCum, ncol = nBet)
            temp <- temp - XF %*% Bet
        }
        temp <- temp - Reduce("+", u)
        nSel <- 0
        i <- 1
		
        while (i <= ite) {
            time.init <- proc.time()[3]
            temp <- temp + mu
            mu <- rnorm(1, mean(temp), sqrt(sigsq/n))
            temp <- temp - mu
            if (!is.null(XF)) {
                temp <- temp + XF %*% Bet
                vari <- sigsq * tXX
                media <- tXX %*% crossprod(XF, temp)
                Bet <- rmvnor(nBet, media, vari)
                temp <- temp - XF %*% Bet
            }
            for (j in 1:nk) {
                if (typeM[j] == "D") {
                  temp <- temp + u[[j]]
                  d <- crossprod(Ei[[j]][[1]]$U, temp)
                  s <- Ei[[j]][[1]]$s
                  deltav <- 1/s
                  lambda <- sigb[j]
                  vari <- s * lambda/(1 + s * lambda * tau)
                  media <- tau * vari * d
                  nr <- Ei[[j]][[1]]$nr
                  b <- dcondb(nr, media, vari)
                  u[[j]] <- crossprod(Ei[[j]][[1]]$tU, b)
                  temp <- temp - u[[j]]
                }
                if (typeM[j] == "BD") {
                  nsk <- length(Ei[[j]])
                  if (length(nsk > 1)) {
                    temp <- temp + u[[j]]
                    d <- NULL
                    s <- NULL
                    neiv <- numeric(nsk)
                    pos <- matrix(NA, ncol = 2, nrow = nsk)
                    for (k in 1:nsk) {
                      pos[k, ] <- Ei[[j]][[k]]$pos
                      d <- c(d, crossprod(Ei[[j]][[k]]$U, temp[pos[k, 
                        1]:pos[k, 2]]))
                      neiv[k] <- length(Ei[[j]][[k]]$s)
                      s <- c(s, Ei[[j]][[k]]$s)
                    }
                    deltav <- 1/s
                    lambda <- sigb[j]
                    vari <- s * lambda/(1 + s * lambda * tau)
                    media <- tau * vari * d
                    nr <- length(s)
                    b <- dcondb(nr, media, vari)
                    posf <- cumsum(neiv)
                    posi <- cumsum(c(1, neiv[-length(neiv)]))
                    utmp <- numeric(n)
                    for (k in 1:nsk) {
                      utmp[pos[k, 1]:pos[k, 2]] <- crossprod(Ei[[j]][[k]]$tU,b[posi[k]:posf[k]])
                    }
                    u[[j]] <- utmp
                    temp <- temp - u[[j]]
                  }
                  else {
                    temp <- temp + u[[j]]
                    pos <- Ei[[j]]$pos
                    d <- crossprod(Ei[[j]][[1]]$U, temp[pos[1]:pos[2]])
                    s <- Ei[[j]][[1]]$s
                    deltav <- 1/s
                    lambda <- sigb[j]
                    vari <- s * lambda/(1 + s * lambda * tau)
                    media <- tau * vari * d
                    nr <- Ei[[j]][[1]]$nr
                    b <- dcondb(nr, media, vari)
                    utmp <- numeric(n)
                    utmp[pos[1]:pos[2]] <- crossprod(Ei[[j]][[1]]$tU, 
                      b)
                    u[[j]] <- utmp
                    temp <- temp - u[[j]]
                  }
                }
                sigb[j] <- dcondsigb(b, deltav, nr, nu, Sc[j])
            }
            res <- temp
            sigsq <- dcondsigsq(res, n, nu, Sce)
            tau <- 1/sigsq
            if (nNa > 0){
                uhat <- Reduce("+", u)
                if (!is.null(XF)) {
                  aux <- XF[yNA, ] %*% Bet
                }
                else {
                  aux <- 0
                }
                y[whichNa] <- aux + mu + uhat[whichNa] + rnorm(n = nNa, 
                  sd = sqrt(sigsq))
                temp[whichNa] <- y[whichNa] - uhat[whichNa] - 
                  aux - mu
            }
            if (i%%thin == 0) {
                nSel <- nSel + 1
                chain$varE[nSel] <- sigsq
                chain$mu[nSel] <- mu
                if (!is.null(XF)) {
                  B.mcmc[nSel, ] <- Bet
                }
                for (j in 1:nk) {
                  cpred[[j]][nSel, ] <- u[[j]]
                  chain$K[[j]]$varU[nSel] <- sigb[j]
                }
            }
            if (as.numeric(verbose) != 0 & i%%as.numeric(verbose) == 
                0) {
                time.end <- proc.time()[3]
                cat("Iter: ", i, "time: ", round(time.end - time.init, 
                  3), "\n")
            }
            i <- i + 1
        }
        
		draw <- seq(ite)[seq(ite)%%thin == 0] > burn
        mu.est <- mean(chain$mu[draw])
        yHat <- mu.est
        
		if (!is.null(XF)) {
            B <- colMeans(B.mcmc[draw, ])
            yHat <- yHat + XF %*% B
        }
        u.est <- sapply(cpred, FUN = function(x) colMeans(x[draw, 
            ]))
        yHat <- yHat + rowSums(u.est)
        out <- list()
        out$yHat <- yHat
        out$varE <- mean(chain$varE[draw])
        out$varE.sd <- sd(chain$varE[draw])
        out$K <- vector("list", length = nk)
        names(out$K) <- names(cpred)
        for (i in 1:nk) {
            out$K[[i]]$u <- colMeans(cpred[[i]][draw, ])
            out$K[[i]]$u.sd <- apply(cpred[[i]][draw, ], MARGIN = 2, 
                sd)
            out$K[[i]]$varu <- mean(chain$K[[i]]$varU[draw])
            out$K[[i]]$varu.sd <- sd(chain$K[[i]]$varU[draw])
        }
        out$chain <- chain
        out$ite <- ite
        out$burn <- burn
        out$thin <- thin
        out$model <- K$model
        out$kernel <- K$kernel
        out$y <- y
        class(out) <- "BGGE"
        return(out)
    }
   
    
   Vcomp.BGGE <- function(model, env, gid, digits = digits,alfa = 0.1){
        t = length(unique(gid))
        e = length(unique(env))
        n = t * e
        K = model$K
        size = length(K)
        comps = data.frame(matrix(NA, ncol = 3, nrow = size))
        VarE = data.frame(matrix(NA, ncol = 3, nrow = 1))
        names(comps) = names(VarE) = c("K", "Var", "SD.var")
        for (k in 1:size) {
            comps[k, 1] = names(K)[k]
            comps[k, 2] = round(K[[k]]$varu, digits)
            comps[k, 3] = round(K[[k]]$varu.sd, digits)
        }
        VarE[1, 1] = "Residual"
        VarE[1, 2] = round(model$varE, digits)
        VarE[1, 3] = round(model$varE.sd, digits)
        comps = rbind(comps, VarE)
        comps$Type <- comps$K
        comps$Type[grep(comps$K, pattern = "KGE_")] = "GxE"
        comps$Type[grep(comps$K, pattern = "KG_")] = "Genotype (G)"
        comps$Type[grep(comps$K, pattern = "^E$")] = "GxE"
        comps$Type[grep(comps$K, pattern = "KE_")] = "Environment (E)"
        comps$CI_upper = NA
        comps$CI_lower = NA
        ENV = which(comps$Type %in% "Environment (E)")
        GID = which(comps$Type %in% "Genotype (G)")
        GE = which(comps$Type %in% "GxE")
        R = which(comps$Type %in% "Residual")
		
		#### Upper CI
        comps$CI_upper[ENV] = (n - e) * comps$Var[ENV]/qchisq((alfa/2), 
            n - e)
        comps$CI_upper[GID] = (n - t) * comps$Var[GID]/qchisq((alfa/2), 
            n - t)
        comps$CI_upper[GE] = (n - t - e) * comps$Var[GE]/qchisq((alfa/2), 
            n - t - e)
        comps$CI_upper[R] = (n - t - e) * comps$Var[R]/qchisq((alfa/2), 
            n - t - e)
		
		#### Lower CI
        comps$CI_lower[ENV] = (n - e) * comps$Var[ENV]/qchisq((1 - 
            alfa/2), n - e)
        comps$CI_lower[GID] = (n - t) * comps$Var[GID]/qchisq((1 - 
            alfa/2), n - t)
        comps$CI_lower[GE] = (n - t - e) * comps$Var[GE]/qchisq((1 - 
            alfa/2), n - t - e)
        comps$CI_lower[R] = (n - t - e) * comps$Var[R]/qchisq((1 - 
            alfa/2), n - t - e)
			
		
        comps$CI_upper = round(comps$CI_upper, digits)
        comps$CI_lower = round(comps$CI_lower, digits)
        comps <- comps[, c(4, 1:2, 6, 5, 3)]
        
		p = c("KG_", "KE_", "KGE_")
        for (i in 1:3) comps$K = gsub(x = comps$K, pattern = p[i], 
            replacement = "")
        return(comps)
    }
  
  
    # ---- Fit BGGE on env-ordered data ----
    start <- Sys.time()
    fit_bgge <- BGGE(y = y_ord, K = K_ord, XF = XF_ord, ne = ne_vec,
                     ite = iterations, burn = burnin, thin = thining,
                     verbose = verbose, tol = tol, R2 = R2)
    end <- Sys.time()
    cat("--------------------------------------------------------\n")
    cat("Running BGGE (Bayesian Genotype + GxE)\n")
    cat("More Detail in Granato et al. (2018) G3\n")
    cat("--------------------------------------------------------\n")
    cat(paste0("Start at: ", start, " | Ended at: ", end, "\n"))

    # Re-map predictions to original order
    #yHat <- numeric(n); #yHat[ord] <- fit_bgge$yHat
	
	vComp <- Vcomp.BGGE(model = fit_bgge, env = Y$env, gid = Y$gid, digits = digits)

    ret <- list(
      yHat   = fit_bgge$yHat,
      varE   = fit_bgge$varE,
      random = fit_bgge$K,      # already contains u, u.sd, varu, varu.sd
      fit    = fit_bgge,
      VarComp= vComp, 
	  dat = Y_ord,	  
      engine = "BGGE"
    )
    return(ret)
  }

  # ======================================================================
  # BGLR BACKEND (RKHS using provided kernels)
  # ======================================================================
  if (engine == "BGLR") {
    if (!requireNamespace("BGLR", quietly = TRUE)) {
      stop("Package 'BGLR' is required for engine='BGLR'. Please install.packages('BGLR').")
    }

    # Build ETA: one RKHS term per kernel; add fixed as model='FIXED' if provided
    ETA <- list()
    if (!is.null(XF)) {
      ETA[["FIXED"]] <- list(X = XF, model = "FIXED")
    }
    for (nm in names(K_aligned)) {
      ETA[[nm]] <- list(K = K_aligned[[nm]]$Kernel, model = "RKHS")
    }

    start <- Sys.time()
    fit_bglr <- BGLR::BGLR(
      y       = Y$y,
      ETA     = ETA,
      nIter   = iterations,
      burnIn  = burnin,
      thin    = thining,
      verbose = verbose
    )
    end <- Sys.time()
    cat("--------------------------------------------------------\n")
    cat("Running BGLR (multi-kernel RKHS)\n")
    cat("--------------------------------------------------------\n")
    cat(paste0("Start at: ", start, " | Ended at: ", end, "\n"))

    # Compose per-kernel outputs similar to BGGE
    random_out <- list()
    for (nm in names(K_aligned)) {
      u_vec <- fit_bglr$ETA[[nm]]$u
      # varU may be a scalar or vector depending on BGLR settings; guard
      varu  <- tryCatch(fit_bglr$ETA[[nm]]$varU, error = function(e) NA_real_)
      random_out[[nm]] <- list(
        u        = as.numeric(u_vec),
        u.sd     = rep(NA_real_, length(u_vec)),
        varu     = if (length(varu)) as.numeric(varu[length(varu)]) else NA_real_,
        varu.sd  = NA_real_
      )
    }

    # yHat: if BGLR supplies fitted values use that; else reconstruct
    yHat <- fit_bglr$yHat
    if (is.null(yHat) || anyNA(yHat)) {
      mu  <- if (!is.null(fit_bglr$mu)) mean(fit_bglr$mu) else 0
      yHat <- rep(mu, n)
      if (!is.null(XF)) {
        # BGLR does not always store beta for FIXED; if absent, add the fitted contribution from X %*% b
        if (!is.null(fit_bglr$ETA$FIXED$beta)) {
          yHat <- yHat + as.numeric(XF %*% fit_bglr$ETA$FIXED$beta)
        }
      }
      for (nm in names(K_aligned)) yHat <- yHat + as.numeric(fit_bglr$ETA[[nm]]$u)
    }

    # Residual variance (if available)
    varE <- tryCatch({
      ve <- fit_bglr$varE
      if (length(ve)) as.numeric(ve[length(ve)]) else NA_real_
    }, error = function(e) NA_real_)

    # Simple VarComp table (no CIs from BGLR without extra bookkeeping)
    VarComp <- data.frame(
      Type    = ifelse(grepl("^KE_", names(K_aligned)), "Environment (E)",
                       ifelse(grepl("^KG_", names(K_aligned)), "Genotype (G)", "GxE")),
      K       = names(K_aligned),
      Var     = sapply(names(K_aligned), function(nm) {
        v <- tryCatch(fit_bglr$ETA[[nm]]$varU, error=function(e) NA_real_)
        if (length(v)) as.numeric(v[length(v)]) else NA_real_
      }),
      CI_upper= NA_real_,
      CI_lower= NA_real_,
      SD.var  = NA_real_,
      row.names = NULL
    )
    VarComp <- rbind(VarComp, data.frame(
      Type="Residual", K="Residual", Var=varE, CI_upper=NA, CI_lower=NA, SD.var=NA
    ))

    ret <- list(
      yHat   = as.numeric(yHat),
      varE   = varE,
      random = random_out,
      fit    = fit_bglr,
      VarComp= VarComp,
      engine = "BGLR"
    )
    return(ret)
  }

}





 
#### 
 
get_weather_terra <- function (env.id = NULL, lat = NULL, lon = NULL, start.day = NULL, 
    end.day = NULL, variables.names = NULL, dir.path = NULL, 
    save = FALSE, temporal.scale = "daily", country = NULL, parallel = TRUE, 
    workers = NULL, chunk_size = 29, sleep = 60) 
{
    if (!requireNamespace("doParallel", quietly = TRUE)) {
        utils::install.packages("doParallel")
    }
    if (!requireNamespace("parallel", quietly = TRUE)) {
        utils::install.packages("doParallel")
    }
    if (!requireNamespace("foreach", quietly = TRUE)) {
        utils::install.packages("foreach")
    }
    get_helper <- function(lon, lat, variables.names, start.day, 
        end.day, env.id, save) {
        CL = data.frame(nasapower::get_power(community = "ag", 
            lonlat = c(lon, lat), pars = variables.names, dates = c(start.day, 
                end.day), temporal_api = "daily"))
        cor_rain_name = which(names(CL) %in% "PRECTOTCORR")
        names(CL)[cor_rain_name] = "PRECTOT"
        CL$daysFromStart = 1:nrow(CL)
        CL$env <- env.id
        CL <- CL[, c(which(colnames(CL) == "env"), which(colnames(CL) != 
            "env"))]
        if (isTRUE(save)) {
            utils::write.csv(file = paste(env.id, ".csv", sep = ""), 
                row.names = F, x = CL)
        }
        return(CL)
    }
   
   # sec_to_hms <- function(t) {
        # paste(formatC(t%/%(60 * 60)%%24, width = 2, format = "d", 
            # flag = "0"), formatC(t%/%60%%60, width = 2, format = "d", 
            # flag = "0"), formatC(t%%60, width = 2, format = "d", 
            # flag = "0"), sep = ":")
    # }
    # progress <- function(min = 0, max = 100, leftd = "|", rightd = "|", 
        # char = "=", style = 2, width = getOption("width"), time = Sys.time()) {
        # return(list(min = min, max = max, leftd = leftd, rightd = rightd, 
            # char = char, style = style, width = width, time = time))
    # }
    # run_progress <- function(pb, actual, text = "", digits = 0, 
        # sleep = 0) {
        # Sys.sleep(sleep)
        # elapsed <- sec_to_hms(as.numeric(difftime(Sys.time(), 
            # pb$time, units = "secs")))
        # temp <- switch(pb$style, list(extra = nchar(text) + nchar(pb$leftd) + 
            # nchar(pb$rightd), text = paste(text, paste(pb$leftd, 
            # "%s%s", pb$right, sep = ""))), list(extra = nchar(text) + 
            # nchar(pb$leftd) + nchar(pb$rightd) + 6, text = paste(text, 
            # paste(pb$leftd, "%s%s", pb$right, sep = ""), "% s%%")), 
            # list(extra = nchar(text) + nchar(pb$leftd) + nchar(pb$rightd) + 
                # 9, text = paste(text, paste(pb$leftd, "%s%s", 
                # pb$rightd, sep = ""), elapsed)), list(extra = nchar(text) + 
                # nchar(pb$leftd) + nchar(pb$rightd) + 15, text = paste(text, 
                # paste(pb$leftd, "%s%s", pb$rightd, sep = ""), 
                # "% s%%", elapsed)))
        # step <- round(actual/pb$max * (pb$width - temp$extra))
	    # # Check if step and the width calculation are valid
        # if (step < 0) step <- 0
        # if (pb$width - step - temp$extra < 0) {
           # warning("Progress bar width is too small to display properly")
           # pb$width <- step + temp$extra + 1
         # }
        # cat(sprintf(temp$text, strrep(pb$char, step), strrep(" ", 
            # pb$width - step - temp$extra), round(actual/pb$max * 
            # 100, digits = digits)), "\r")
        # if (actual >= pb$max) {
            # cat("\n")
        # }
    # }
	
	# Function to initialize progress bar settings
	progress <- function(min = 0, max = 100, leftd = "|", rightd = "|", 
						 char = "=", style = 2, width = getOption("width"), time = Sys.time()) {
	  if (max <= 0) {
		stop("max must be a positive number")
	  }
	  if (width <= 0) {
		stop("width must be a positive number")
	  }
	  return(list(min = min, max = max, leftd = leftd, rightd = rightd, 
				  char = char, style = style, width = width, time = time))
	}

	# Function to run and update the progress bar
	run_progress <- function(pb, actual, text = "", digits = 0, sleep = 0){
	  Sys.sleep(sleep)
	  elapsed <- sec_to_hms(as.numeric(difftime(Sys.time(), pb$time, units = "secs")))
	  
	  temp <- switch(pb$style,
					 list(extra = nchar(text) + nchar(pb$leftd) + nchar(pb$rightd),
						  text = paste(text, paste(pb$leftd, "%s%s", pb$rightd, sep = ""))),
					 list(extra = nchar(text) + nchar(pb$leftd) + nchar(pb$rightd) + 6,
						  text = paste(text, paste(pb$leftd, "%s%s", pb$rightd, sep = ""), "%s%%")),
					 list(extra = nchar(text) + nchar(pb$leftd) + nchar(pb$rightd) + 9,
						  text = paste(text, paste(pb$leftd, "%s%s", pb$rightd, sep = ""), elapsed)),
					 list(extra = nchar(text) + nchar(pb$leftd) + nchar(pb$rightd) + 15,
						  text = paste(text, paste(pb$leftd, "%s%s", pb$rightd, sep = ""), "%s%%", elapsed))
	  )
	  
	  step <- round(actual / pb$max * (pb$width - temp$extra))
	  
	  # Ensure step and width calculation are valid
	  if (step < 0) step <- 0
	  if (pb$width - step - temp$extra < 0) {
		# Adjust pb$width to a minimum valid size
		pb$width <- step + temp$extra + 1
	  }
	  
	  # Print the progress bar
	  cat(sprintf(temp$text, strrep(pb$char, step), strrep(" ", pb$width - step - temp$extra),
				  round(actual / pb$max * 100, digits = digits)), "\r")
	  
	  if (actual >= pb$max) {
		cat("\n")
	  }
	}

	# Helper function to convert seconds to HH:MM:SS format
	sec_to_hms <- function(seconds) {
	  h <- floor(seconds / 3600)
	  m <- floor((seconds %% 3600) / 60)
	  s <- seconds %% 60
	  sprintf("%02f:%02f:%02f", h, m, s)
	}


	
	
    split_chunk <- function(vec, length) {
        split(vec, ceiling(seq_along(vec)/length))
    }
    cat("------------------------------------------------ \n")
    cat("ATTENTION: This function requires internet access \n")
    cat("------------------------------------------------  \n")
    cat("Connecting to the NASA POWER API Client, Sparks et al 2018 \n")
    cat("https://docs.ropensci.org/nasapower \n")
    cat("------------------------------------------------  \n")
    if (is.null(env.id)) {
        env.id <- paste0("env", seq_along(lat))
    }
    if (!(is.character(env.id) || is.factor(env.id))) {
        stop("env.id should be a vector of characters (e.g. 'env1') or factors")
    }
    if (!requireNamespace("nasapower", quietly = TRUE)) {
        utils::install.packages("nasapower")
    }
    if (!requireNamespace("plyr", quietly = TRUE)) {
        utils::install.packages("plyr")
    }
    if (is.null(dir.path)) {
        dir.path = getwd()
    }
    if (is.null(start.day)) {
        start.day <- Sys.Date() - 1000
        cat(paste0("start.day is NULL", "\n"))
        cat(paste0("matched as ", start.day, "\n"))
    }
    if (is.null(end.day)) {
        end.day <- start.day + 30
        cat(paste0("end.day is NULL", "\n"))
        cat(paste0("matched as ", end.day, "\n"))
    }
    if (is.null(variables.names)) {
        variables.names = c("T2M", "T2M_MAX", "T2M_MIN", "PRECTOTCORR", 
            "WS2M", "RH2M", "T2MDEW", "ALLSKY_SFC_LW_DWN", "ALLSKY_SFC_SW_DWN")
    }
    variables.names[grepl(variables.names, pattern = "PRECTOT")] = "PRECTOTCORR"
    env.id = as.factor(env.id)
    if (parallel == FALSE) {
        results <- list()
        pb <- progress(max = length(env.id), style = 4)
        init_time <- Sys.time()
        iter <- 0
        for (i in 1:length(env.id)) {
            iter <- iter + 1
            query_issue <- as.numeric(difftime(Sys.time(), init_time, 
                units = "secs")) > 60
            if (iter >= 30 & query_issue) {
                message("Waiting ", sleep, "s for a new query to the API.")
                Sys.sleep(sleep)
                iter <- 0
                init_time <- Sys.time()
            }
            results[[i]] <- get_helper(lon = lon[i], lat = lat[i], 
                variables.names = variables.names, start.day = start.day[i], 
                end.day = end.day[i], env.id = env.id[i], save = save)
            msg <- paste0("Env ", env.id[i], " (", i, "/", length(env.id), 
                ") ", "downloaded")
            run_progress(pb, actual = i, text = msg)
        }
		cat("\nNASA POWER: Done!")
    }
    if (parallel == TRUE) {
        env.id_par = split_chunk(env.id, length = chunk_size)
        lat_par = split_chunk(lat, length = chunk_size)
        lon_par = split_chunk(lon, length = chunk_size)
        start.day_par = split_chunk(start.day, length = chunk_size)
        end.day_par = split_chunk(end.day, length = chunk_size)
        nworkers <- ifelse(is.null(workers), trunc(parallel::detectCores() * 
            0.9), workers)
        clust <- parallel::makeCluster(nworkers)
        on.exit(parallel::stopCluster(clust))
        results <- list()
        pb <- progress(max = length(env.id_par), style = 4)
        for (i in 1:length(env.id_par)) {
            env.id_par_tmp <- env.id_par[[i]]
            lat_par_tmp <- lat_par[[i]]
            lon_par_tmp <- lon_par[[i]]
            start.day_par_tmp <- start.day_par[[i]]
            end.day_par_tmp <- end.day_par[[i]]
            parallel::clusterExport(clust, varlist = c("get_helper", 
                "lat_par_tmp", "lon_par_tmp", "variables.names", 
                "start.day_par_tmp", "end.day_par_tmp", "env.id_par_tmp"), 
                envir = environment())
            length_chunk <- length(env.id_par[[i]])
            temp <- parallel::parLapply(clust, 1:length_chunk, 
                function(j) {
                  get_helper(lon = lon_par_tmp[j], lat = lat_par_tmp[j], 
                    variables.names = variables.names, start.day = start.day_par_tmp[j], 
                    end.day = end.day_par_tmp[j], env.id = env.id_par_tmp[j], 
                    save = save)
                })
            results[[i]] <- plyr::ldply(temp)
            if (i < length(env.id_par)) {
                message("Waiting ", sleep, "s for a new query to the API.")
                msg <- paste0("Chunk ", i, "/", length(env.id_par), 
                  " (", length_chunk, " points) downloaded")
                run_progress(pb, actual = i, text = msg)
                Sys.sleep(sleep)
            }
        }
        cat("\nNASA POWER: Done!")
    }
   
    df <- plyr::ldply(results)
    if (is.null(country)) {
        cat("\n")
        cat("country = NULL ; Not possible to download ALT data. Please provide a country ID (e.g., USA1, BRA, FRA)")
        variables.names[grepl(variables.names, pattern = "PRECTOTCORR")] = "PRECTOT"
        ids = which(names(df) %in% variables.names)
        df[, ids][df[, ids] == -999] = NA
        return(df)
    }
    if (!is.null(country)) {
        if (!requireNamespace("geodata")) 
            utils::install.packages("geodata")
        suppressMessages("geodata")
        suppressWarnings("geodata")
        cat("\n")
        cat("Connecting to https://geodata.ucdavis.edu/ using Hijmans 2021")
        cat("------------------------------------------------  \n")
        unique_country <- unique(country)
        geodata_alt <- vector(mode = "list", length = length(unique_country))
        names(geodata_alt) = unique_country
        for (n in 1:length(unique_country)) {
            if (isTRUE(grepl(x = unique_country[n], pattern = "USA"))) {
                id_region = as.numeric(gsub(x = unique_country[n], 
                  pattern = "USA", replacement = ""))
				geodata_alt[[n]] <- suppressMessages(geodata::elevation_30s("USA",getwd(),mask=TRUE)[[id_region]])
            }
            else {
                geodata_alt[[n]] <- suppressMessages(geodata::elevation_30s(country = unique_country[n], getwd(),mask = TRUE))
            }
        }
        df_no_alt <- df
        df <- c()
        for (i in 1:length(env.id)) {
		
            country_raster <- geodata_alt[[which(names(geodata_alt) %in% 
                country[i])]]
            id <- which(df_no_alt$env %in% env.id[i])
            df <- rbind(df, extract_GIS_terra(covraster = country_raster, 
                env.data = df_no_alt[id, ], name.out = "ALT"))
			
        }
		colnames(df) <- gsub("ALT.*","ALT",colnames(df))
        variables.names <- c(variables.names, "ALT")
        cat("\nSRTM: Done!")
        variables.names[grepl(variables.names, pattern = "PRECTOTCORR")] = "PRECTOT"
        ids = which(names(df) %in% variables.names)
        df[, ids][df[, ids] == -999] = NA
        return(df)
    }
}

####

extract_GIS_terra <- function(covraster = NULL, Latitude = NULL, Longitude = NULL, 
                              env.data = NULL, env.id = NULL, name.out = NULL) 
{
    # Setting default names if not provided
    if (is.null(name.out)) 
        name.out = "ALT"
    if (is.null(Latitude)) 
        Latitude <- "LAT"
    if (is.null(Longitude)) 
        Longitude <- "LON"
    if (is.null(env.id)) 
        env.id <- "env"
    
    # Creating a vector data frame from the environmental data for latitude and longitude
    loc <- data.frame(x = env.data[, Longitude], y = env.data[, Latitude], id = env.data[, env.id])
    points <- terra::vect(loc, geom=c("x", "y"), crs="+proj=longlat +datum=WGS84")
    
    # Extracting data from each raster in the list
    extracted_data <- lapply(covraster, function(rast) terra::extract(rast,points, fun=mean, na.rm=TRUE, df=TRUE))
    extracted_data_df <- do.call(rbind, extracted_data)
    names(extracted_data_df)[-1] <- sapply(names(covraster), function(nm) paste(name.out, nm, sep="_"))

    # Ensuring the ID column from points is included for merging
    extracted_data_df$id <- points$id
    
    # Merging extracted data with the environmental data using the unique identifier
    final_data <- merge(env.data, extracted_data_df, by.x = env.id, by.y = "id")
	
	idCol <- which(colnames(final_data) %in% "ID")
	if(length(idCol)>0) { final_data_V2 <- final_data[,-idCol]}else{final_data_V2 <- final_data} 
    
    return(final_data_V2)
}


getFreq_Alleles <- function(GenoTable){


	nMarkers <- dim(GenoTable)[1]
	nIndividuals <- dim(GenoTable)[2]
	n_alleles <- 2*nIndividuals

	FreqList <- lapply(1:ncol(GenoTable),function(j){ 
		p_2_P <- length(which(GenoTable[,j]==2))
		p_1_H <- length(which(GenoTable[,j]==1))
		p_0_Q <- length(which(GenoTable[,j]==0))

		count_1 <- ((2*p_2_P)+p_1_H )
		count_0 <- ((2*p_0_Q)+p_1_H )

		Freq_1 <- count_1/n_alleles
		Freq_0 <- count_0/n_alleles
		
		return(list(Freq_1,Freq_0))
	})
     
	 Freq_1_Vec <- unlist(lapply(FreqList,function(x) x[[1]]))
     Freq_0_Vec <- unlist(lapply(FreqList,function(x) x[[2]]))
	 Freq_Tab <- rbind.data.frame(Freq_1_Vec,Freq_0_Vec)
	
	return(Freq_Tab)

}



numMAF <- function(Geno,MAFTh){ 
   
   AF_Tab <- getFreq_Alleles(Geno)
   MAFVec <-  apply(AF_Tab,2,function(x) min(as.numeric(x)))
   numMAF_LT <- length(which(MAFVec <= MAFTh))
   return(numMAF_LT)
}

numMissSites <- function(GenoT,missSitesTH){ 

     Geno <- GenoT[,-c(1:5)]
     nInd <- ncol(Geno)
	 nSites <- nrow(Geno)
	 
	 NALen <- apply(Geno,1,function(x) length(which(is.na(x))))
	 numMissingSites <- length(which(NALen >= (missSitesTH*nInd)))
	 
	 return(numMissingSites)
 
 }
 
 
 
numMissInd <- function(Geno,missIndTH){ 

  nInd <- ncol(Geno)
  nSites <- nrow(Geno)
 
  NALen <- as.vector(apply(Geno,2,function(x) length(which(is.na(x)))))
  numMissingInd <- length(which(NALen >= missIndTH*nSites))
 
 return(numMissingInd)
 
} 

getGenoDiff <- function(Geno1,Geno2){ 

  DiffInd <- abs(ncol(Geno1)-ncol(Geno2)) 
  DiffSites <- abs(nrow(Geno1)-nrow(Geno2))
  
  return(list(DiffSites,DiffInd))
  
 }


getGenoQCStats <- function(GenoT){ 
 
  Geno <- GenoT[,-c(1:5)]
  nInd <- ncol(Geno)
  nSites <- nrow(Geno)
  
  missNum <- sum(as.vector(apply(Geno,2,function(x) length(which(is.na(x))))))
  missFrac <- round(missNum/(nInd*nSites),digits=3)
  #missFrac <- (length(which(is.na(as.vector(Geno))))) / (length(as.vector(Geno)))
  
  code <- paste(names(table(apply(Geno,2,as.numeric))),sep="-",collapse="")
  
  genoLine <- paste("The genotype table has genotype scores for ", nInd," genotypes and ", nSites, " markers. \n",sep="")
  genoCodingLine <- paste("The genotype scores are coded in ",code," format. \n",sep="")
  missScoresLines <- paste(missFrac*100," % of the genotype scores in the table have missing values. \n",sep="") 
  outMsg <- paste(genoLine,genoCodingLine,missScoresLines,sep="")
  
  return(outMsg)
}
  
 
    
getGenoQCStatsFilt1 <- function(GenoT,GenoFilt1T,missSitesTH,MAFTH){ 

  Geno <- GenoT[,-c(1:5)]
  GenoFilt1 <- GenoFilt1T[,-c(1:5)]



  # missSitesGTH <- numMissSites(Geno,missSitesTH)
  # mafLTH <- numMAF(Geno,MAFTH)
  
  nInd <- ncol(GenoFilt1)
  nSites <- nrow(GenoFilt1)
  code <- paste(names(table(apply(GenoFilt1,2,as.numeric))),sep="-",collapse="")
  
  diffStats <- getGenoDiff(Geno,GenoFilt1)
  
  genoLine <- paste("The genotype table has genotype scores for ", nInd," genotypes and ", nSites, " markers. \n",sep="")
  genoCodingLine <- paste("The genotype scores are coded in ",code, " format. \n",sep="")
  # MAFLine <- paste(mafLTH," markers have MAF less than ",MAFTH, " threshold. \n",sep="\t")
  # missSiteLine <- paste(missSitesGTH," markers have missing values in more than ",missSitesTH*100," % of the genotypes. \n",sep="")
  filtLine <- paste(diffStats[[2]]," genotypes and ",diffStats[[1]]," markers have been removed in the filtered table. \n")
  #MAFLine,missSiteLine,
  outMsg <- paste(genoLine,genoCodingLine,filtLine,sep="")
  
  return(outMsg)
}
 


getGenoQCStatsFilt2 <- function(GenoFilt1T,GenoFilt2T,missIndTH){ 

  GenoFilt1 <- GenoFilt1T[,-c(1:5)]
  GenoFilt2 <- GenoFilt2T[,-c(1:5)]
  
  nInd <- ncol(GenoFilt2)
  nSites <- nrow(GenoFilt2)
  diffStats <- getGenoDiff(GenoFilt1,GenoFilt2)
  code <- paste(names(table(apply(GenoFilt2,2,as.numeric))),sep="-",collapse="")
  
 # missIndGTH <- numMissInd(GenoFilt1,missIndTH)
  
  
  genoLine <- paste("The genotype table has genotype scores for ", nInd," genotypes and ", nSites, " markers. \n",sep="")
  genoCodingLine <- paste("The genotype scores are coded in ",code, " format. \n",sep="")
 # missIndLine <- paste(missIndGTH," genotypes had missing values in more than ",missIndTH*100," % of the markers. \n",sep="")
  filtLine <- paste(diffStats[[2]]," genotypes and ",diffStats[[1]]," markers have been removed in the filtered table. \n")
  #missIndLine,
  outMsg <- paste(genoLine,genoCodingLine,filtLine,sep="")
  
  return(outMsg)
}


####

getGenoImp1Stats <- function(Geno_DF,GenoImp_DF1){ 
   
  Geno <- Geno_DF[,-c(1:5)]
  nInd <- ncol(Geno)
  nSites <- nrow(Geno)
     
  GenoImp <- GenoImp_DF1[,-c(1:5)]
  nInd_I <- ncol(GenoImp)
  nSites_I <- nrow(GenoImp)
  
  missNum <- sum(as.vector(apply(Geno,2,function(x) length(which(is.na(x))))))
  missFrac <- round(missNum/(nInd*nSites),digits=3)
  code <- paste(names(table(apply(Geno,2,as.numeric))),sep="-",collapse="")

  
  
  missNumI <- sum(as.vector(apply(GenoImp,2,function(x) length(which(is.na(x))))))
  missFracI <- round(missNumI/(nInd_I*nSites_I),digits=3)
  codeI <- paste(names(table(apply(GenoImp,2,as.numeric))),sep="-",collapse="")

  diffStats <- getGenoDiff(Geno,GenoImp)
  
  breakLine0 <- "Input Genotype Table \n"
  genoLine <- paste("The input genotype table has genotype scores for ", nInd," genotypes and ", nSites, " markers. \n",sep="")
  genoCodingLine <- paste("The genotype scores are coded in ",code," format. \n",sep="")
  missScoresLines <- paste(missFrac*100," % of the genotype scores in the table have missing values. \n",sep="") 
  breakLine1 <- "\n"
  breakLine2 <- "Imputed Genotype Table \n"
  genoLineI <- paste("The imputed genotype table has genotype scores for ", nInd_I," genotypes and ", nSites_I, " markers. \n",sep="")
  genoCodingLineI <- paste("The genotype scores in the imputed table are coded in ",codeI," format. \n",sep="")
  missScoresLinesI <- paste(missFracI*100," % of the genotype scores in the table have missing values. \n",sep="") 
  
  filtLine <- paste(diffStats[[2]]," genotypes and ",diffStats[[1]]," markers have been removed in the imputed compared to the input table. \n")

  
  outMsg <- paste(breakLine0,genoLine,genoCodingLine,missScoresLines,breakLine1,breakLine2,genoLineI,genoCodingLineI,missScoresLinesI,filtLine,sep="")
 
}
   


summarize_ME_CV_fits <- function(
  fit_obj,          # output from fitMEModels_CV_fits()
  cvMet = CVMet
){
  # --- helpers ---
  safe_metrics <- function(pred, obs) {
    ok <- is.finite(pred) & is.finite(obs); n <- sum(ok)
    if (!n) return(list(cor = NA_real_, rmse = NA_real_, n_test = 0L))
    list(cor = if (n > 1) stats::cor(pred[ok], obs[ok]) else NA_real_,
         rmse = sqrt(mean((pred[ok] - obs[ok])^2)),
         n_test = n)
  }
  vc_df <- function(vc) {
    if (is.null(vc)) return(data.frame(component=character(0), value=numeric(0)))
    if (is.numeric(vc) && is.null(dim(vc))) {
      comps <- names(vc); if (is.null(comps)) comps <- paste0("VC", seq_along(vc))
      return(data.frame(component = comps, value = as.numeric(vc), check.names = FALSE))
    }
    if (is.data.frame(vc)) {
      nm <- tolower(names(vc))
      comp_col <- if ("component" %in% nm) names(vc)[match("component", nm)] else names(vc)[1]
      num_cols <- names(vc)[vapply(vc, is.numeric, logical(1))]; if (!length(num_cols)) return(data.frame(component=character(0), value=numeric(0)))
      return(data.frame(component = as.character(vc[[comp_col]]),
                        value = as.numeric(vc[[num_cols[1]]]), check.names = FALSE))
    }
    if (is.list(vc)) {
      v <- unlist(vc, use.names = TRUE); comps <- names(v); if (is.null(comps)) comps <- paste0("VC", seq_along(v))
      return(data.frame(component = comps, value = as.numeric(v), check.names = FALSE))
    }
    data.frame(component=character(0), value=numeric(0))
  }
 
  # --- accumulators ---
  metrics_all <- list(); var_all <- list(); fits_all <- list()

  nReps <- length(fit_obj$results)
  N     <- fit_obj$nrow
  IDCols <- c("gid","env")		

  for (irep in seq_len(nReps)){
    folds <- fit_obj$results[[irep]]$folds
    nFolds <- length(folds)
	met_dat_list_nF <- list()
	
    for (fold in seq_len(nFolds)) {
      item <- folds[[fold]]
      if (!length(item) || is.null(item$status) || item$status != "ok") next
      
	  tst_idx <- as.integer(item$tst_idx)
      
	  # clamp to valid DT rows
      tst_idx <- tst_idx[is.finite(tst_idx) & tst_idx >= 1L & tst_idx <= N]
      if (!length(tst_idx)) next
	  
	  met_dat_list <- list()

	    for (m in names(item$models)){

		 # VC
		 vc_long <- vc_df(item$models[[m]]$VarComp)
		  
		 if (nrow(vc_long)) {
			vc_long$replicate <- irep; vc_long$fold <- fold; vc_long$model <- m
			vc_long <- vc_long[, c("replicate","fold","model","component","value")]
			var_all[[length(var_all)+1L]] <- vc_long
		 }
		
		 ##
		
		  yHat <- item$models[[m]]$yHat
          DT <- item$models[[m]]$dat
		  
		  # Coerce to numeric vector and guard length
		  yHat <- as.numeric(yHat)
		  if (!length(yHat)) next
		  
		  ok_idx <- tst_idx[tst_idx <= length(yHat)]
		  if (!length(ok_idx)) next
		  ok_idx <- ok_idx[is.finite(yHat[ok_idx])]
		  if (!length(ok_idx)) next

		  # Predictions & obs aligned
		  pred <- yHat[ok_idx]
		  obs  <- DT$Obs[ok_idx]
		  
		  if (!length(pred) || !length(obs)) next
	
          met_dat <- cbind.data.frame(pred,obs)
		  met_dat_list[[m]] <- met_dat  
		}
		met_dat_list_nF[[fold]] <- met_dat_list
		  
	}


  if(cvMet != "CV_LOFO"){
    met_data_list <- list()
    for(m in names(item$models)){ 
		 
		   met_data <- do.call(rbind.data.frame,lapply(met_dat_list_nF, function(x) x[[m]]))
		   met_data_list[[m]] <- met_data
		 		   
           pred_dat <- met_data$pred
		   obs_dat <- met_data$obs
		   met  <- safe_metrics(pred_dat, obs_dat)

		   metrics_all[[length(metrics_all)+1L]] <-
			data.frame(replicate = irep, model = m,
					   cor = met$cor, rmse = met$rmse, n_test = met$n_test,
					   stringsAsFactors = FALSE)
 
		   # Obs/Pred table — all columns must have the same #rows
		   tab_core <- DT[ok_idx, IDCols, drop = FALSE]
		   if (nrow(tab_core)) {
			 tab <- cbind.data.frame(
			  tab_core,
			  Obs = obs,
			  Pred = pred,
			  model = rep(m, length(ok_idx)),
			  replicate = rep(irep, length(ok_idx)),
			  stringsAsFactors = FALSE
			 )
			 #if (length(IDCols)) names(tab)[seq_along(IDCols)] <- IDColsMod
			 fits_all[[length(fits_all)+1L]] <- tab
		   }
		   
		   
		   
	}
	
   }else if(cvMet == "CV_LOFO"){ 
   
    met_data_list <- list()
	
    for(m in names(item$models)){ 
		 
		 met_data <- lapply(met_dat_list_nF, function(x) x[[m]])
		 met_data_list[[m]] <- met_data
		 		   
	     met_list <- list()
		 for(nLev in seq_along(met_data)){	
		 
           pred_dat <- met_data[[nLev]]$pred
		   obs_dat <- met_data[[nLev]]$obs
		   met  <- safe_metrics(pred_dat, obs_dat)
		   
		   met_list[[nLev]] <- met
		  
		  if(nLev ==1){
		   met_comb <- data.frame(factorLevel = nLev, model = m,
					   cor = met$cor, rmse = met$rmse, n_test = met$n_test,
					   stringsAsFactors = FALSE)
		  }else if(nLev >1){
					   
		   met_comb <- rbind.data.frame(met_comb,data.frame(factorLevel = nLev, model = m,
					   cor = met$cor, rmse = met$rmse, n_test = met$n_test,
					   stringsAsFactors = FALSE))
		  }
		  
		 }
		 metrics_all[[length(metrics_all)+1L]] <- met_comb

         	
 
		# Obs/Pred table — all columns must have the same #rows
		   tab_core <- DT[ok_idx, IDCols, drop = FALSE]
		   if (nrow(tab_core)) {
			 tab <- cbind.data.frame(
			  tab_core,
			  Obs = obs,
			  Pred = pred,
			  model = rep(m, length(ok_idx)),
			  replicate = rep(irep, length(ok_idx)),
			  stringsAsFactors = FALSE
			 )
			 #if (length(IDCols)) names(tab)[seq_along(IDCols)] <- IDColsMod
			 fits_all[[length(fits_all)+1L]] <- tab
		   }
       }
    }

}	
	metrics_long <- if (length(metrics_all)) do.call(rbind, metrics_all) else data.frame()
	var_long     <- if (length(var_all))     do.call(rbind, var_all)     else data.frame()
	fits_long    <- if (length(fits_all))    do.call(rbind, fits_all)    else data.frame()

    metrics_summary <- if (nrow(metrics_long)) {
     aggregate(cbind(cor, rmse) ~ model, data = metrics_long, function(x)
      c(mean = mean(x, na.rm = TRUE), sd = stats::sd(x, na.rm = TRUE), n = sum(is.finite(x))))
    }else data.frame()

 
 level_mapping_mod <- setNames(c("G+E", "G+E+GxE", "G+E+GxEi", "G+E+W", "G+E+GxE+W", "G+E+GxEi+W","G+E+W+GxW","G+E+GxE+W+GxW","G+E+GxEi+W+GxW"),
                              c("MM", "MDs", "MDe", "E-MM", "E-MDs", "E-MDe","RN-MM","RN-MDs","RN-MDe"))
   
 metrics_long$model <- factor(level_mapping_mod[metrics_long$model]) 
 var_long$model <- factor(level_mapping_mod[var_long$model]) 
 fits_long$model <- factor(level_mapping_mod[fits_long$model])
 
 
# safe builder for metrics_summary from aggregate(cbind(cor, rmse) ~ model, ...)
  build_metrics_summary <- function(ms) {
   if (!nrow(ms)) return(data.frame())

   to_mat <- function(x) {
    if (is.matrix(x)) return(x)
    if (is.list(x))  return(do.call(rbind, x))
    # single named vector
    m <- matrix(as.numeric(x), nrow = 1)
    colnames(m) <- names(x)
    m
   }

  cor_mat  <- to_mat(ms$cor)
  rmse_mat <- to_mat(ms$rmse)

  # ensure expected colnames
  if (is.null(colnames(cor_mat)))  colnames(cor_mat)  <- c("mean","sd","n")[seq_len(ncol(cor_mat))]
  if (is.null(colnames(rmse_mat))) colnames(rmse_mat) <- c("mean","sd","n")[seq_len(ncol(rmse_mat))]

  data.frame(
    model      = ms$model,
    cor_mean   = cor_mat[,  "mean", drop = TRUE],
    cor_sd     = cor_mat[,  "sd",   drop = TRUE],
    cor_n      = cor_mat[,  "n",    drop = TRUE],
    rmse_mean  = rmse_mat[, "mean", drop = TRUE],
    rmse_sd    = rmse_mat[, "sd",   drop = TRUE],
    rmse_n     = rmse_mat[, "n",    drop = TRUE],
    row.names  = NULL
  )
}

# Build metrics summary
metrics_summary <- if (nrow(metrics_long)) {
  agg <- aggregate(cbind(cor, rmse) ~ model, data = metrics_long, function(x)
    c(mean = mean(x, na.rm = TRUE), sd = stats::sd(x, na.rm = TRUE), n = sum(is.finite(x))))
  build_metrics_summary(agg)
} else data.frame()


metrics_summary$model <- factor(level_mapping_mod[metrics_summary$model]) 

 print(metrics_summary)

  list(
    metrics_long    = metrics_long,
    var_long        = var_long,
    fits_long       = fits_long,
    metrics_summary = metrics_summary,
    cv              = fit_obj$cv
  )
 
}





summarize_ME_CV_fits_V0 <- function(
  fit_obj,          # output from fitMEModels_CV_fits()
  DT,               # original DT used in fitting (for Obs)
  IDColsList = IDColsMEList,
  cvMet = CVMet
){
  # --- helpers ---
  safe_metrics <- function(pred, obs) {
    ok <- is.finite(pred) & is.finite(obs); n <- sum(ok)
    if (!n) return(list(cor = NA_real_, rmse = NA_real_, n_test = 0L))
    list(cor = if (n > 1) stats::cor(pred[ok], obs[ok]) else NA_real_,
         rmse = sqrt(mean((pred[ok] - obs[ok])^2)),
         n_test = n)
  }
  vc_df <- function(vc) {
    if (is.null(vc)) return(data.frame(component=character(0), value=numeric(0)))
    if (is.numeric(vc) && is.null(dim(vc))) {
      comps <- names(vc); if (is.null(comps)) comps <- paste0("VC", seq_along(vc))
      return(data.frame(component = comps, value = as.numeric(vc), check.names = FALSE))
    }
    if (is.data.frame(vc)) {
      nm <- tolower(names(vc))
      comp_col <- if ("component" %in% nm) names(vc)[match("component", nm)] else names(vc)[1]
      num_cols <- names(vc)[vapply(vc, is.numeric, logical(1))]; if (!length(num_cols)) return(data.frame(component=character(0), value=numeric(0)))
      return(data.frame(component = as.character(vc[[comp_col]]),
                        value = as.numeric(vc[[num_cols[1]]]), check.names = FALSE))
    }
    if (is.list(vc)) {
      v <- unlist(vc, use.names = TRUE); comps <- names(v); if (is.null(comps)) comps <- paste0("VC", seq_along(v))
      return(data.frame(component = comps, value = as.numeric(v), check.names = FALSE))
    }
    data.frame(component=character(0), value=numeric(0))
  }
  # ID columns validate/align
  resolve_idcols <- function(DT, in_cols, out_cols) {
    if (is.null(in_cols) || !length(in_cols)) { in_cols <- c("gid","env"); out_cols <- c("gid","env") }
    if (is.null(out_cols)) out_cols <- in_cols
    if (length(out_cols) != length(in_cols)) {
      n <- min(length(in_cols), length(out_cols))
      in_cols  <- in_cols[seq_len(n)]
      out_cols <- out_cols[seq_len(n)]
    }
    df <- data.frame(col_in=in_cols, col_out=out_cols, stringsAsFactors=FALSE)
    keep <- df$col_in %in% names(DT)
    if (!all(keep)) message("[summarize_ME_CV_fits] Dropping missing ID columns: ",
                            paste(df$col_in[!keep], collapse=", "))
    df <- df[keep, , drop=FALSE]
    if (!nrow(df)) {
      fb <- c("gid","env"); fb <- fb[fb %in% names(DT)]
      df <- data.frame(col_in=fb, col_out=fb, stringsAsFactors=FALSE)
    }
    list(IDCols=df$col_in, IDColsMod=df$col_out)
  }

  ID_in  <- IDColsList$`IDCols`
  ID_out <- IDColsList$`IDColsMod`
  ids <- resolve_idcols(DT, ID_in, ID_out)
  IDCols <- ids$IDCols; IDColsMod <- ids$IDColsMod

  # --- accumulators ---
  metrics_all <- list(); var_all <- list(); fits_all <- list()

  nReps <- length(fit_obj$results)
  N     <- nrow(DT)
 

  for (irep in seq_len(nReps)) {
    folds <- fit_obj$results[[irep]]$folds
    nFolds <- length(folds)
	met_dat_list_nF <- list()
	
    for (fold in seq_len(nFolds)) {
      item <- folds[[fold]]
      if (!length(item) || is.null(item$status) || item$status != "ok") next
      tst_idx <- as.integer(item$tst_idx)
      # clamp to valid DT rows
      tst_idx <- tst_idx[is.finite(tst_idx) & tst_idx >= 1L & tst_idx <= N]
      if (!length(tst_idx)) next
	  
	  met_dat_list <- list()

	    for (m in names(item$models)){
		  # VC
		  vc_long <- vc_df(item$models[[m]]$VarComp)
		  
		  if (nrow(vc_long)) {
			vc_long$replicate <- irep; vc_long$fold <- fold; vc_long$model <- m
			vc_long <- vc_long[, c("replicate","fold","model","component","value")]
			var_all[[length(var_all)+1L]] <- vc_long
		  }
		
		 ##
		
		  yHat <- item$models[[m]]$yHat
          #DT <- item$models[[m]]$dat
		  # Coerce to numeric vector and guard length
		  yHat <- as.numeric(yHat)
		  if (!length(yHat)) next

		  # Build safe index:
		  #  - within DT
		  #  - within yHat length
		  #  - finite predictions
		  
		  ok_idx <- tst_idx[tst_idx <= length(yHat)]
		  if (!length(ok_idx)) next
		  ok_idx <- ok_idx[is.finite(yHat[ok_idx])]
		  if (!length(ok_idx)) next

		  # Predictions & obs aligned
		  pred <- yHat[ok_idx]
		  obs  <- DT$value[ok_idx]
		  
		  
		  
		  
		  if (!length(pred) || !length(obs)) next
	
          met_dat <- cbind.data.frame(pred,obs)
		  
		  met_dat_list[[m]] <- met_dat  
		}
		met_dat_list_nF[[fold]] <- met_dat_list
		  
	}


  if(cvMet != "CV_LOFO"){
    met_data_list <- list()
    for(m in names(item$models)){ 
		 
		   met_data <- do.call(rbind.data.frame,lapply(met_dat_list_nF, function(x) x[[m]]))
		   met_data_list[[m]] <- met_data
		 		   
           pred_dat <- met_data$pred
		   obs_dat <- met_data$obs
		   met  <- safe_metrics(pred_dat, obs_dat)

		   metrics_all[[length(metrics_all)+1L]] <-
			data.frame(replicate = irep, model = m,
					   cor = met$cor, rmse = met$rmse, n_test = met$n_test,
					   stringsAsFactors = FALSE)
 
		   # Obs/Pred table — all columns must have the same #rows
		   tab_core <- DT[ok_idx, IDCols, drop = FALSE]
		   if (nrow(tab_core)) {
			 tab <- cbind.data.frame(
			  tab_core,
			  Obs = obs,
			  Pred = pred,
			  model = rep(m, length(ok_idx)),
			  replicate = rep(irep, length(ok_idx)),
			  stringsAsFactors = FALSE
			 )
			 if (length(IDCols)) names(tab)[seq_along(IDCols)] <- IDColsMod
			 fits_all[[length(fits_all)+1L]] <- tab
		   }
	}
	
   }else if(cvMet == "CV_LOFO"){ 
   
    met_data_list <- list()
	
    for(m in names(item$models)){ 
		 
		 met_data <- lapply(met_dat_list_nF, function(x) x[[m]])
		 met_data_list[[m]] <- met_data
		 		   
	     met_list <- list()
		 for(nLev in seq_along(met_data)){	
		 
           pred_dat <- met_data[[nLev]]$pred
		   obs_dat <- met_data[[nLev]]$obs
		   met  <- safe_metrics(pred_dat, obs_dat)
		   
		   met_list[[nLev]] <- met
		  
		  if(nLev ==1){
		   met_comb <- data.frame(factorLevel = nLev, model = m,
					   cor = met$cor, rmse = met$rmse, n_test = met$n_test,
					   stringsAsFactors = FALSE)
		  }else if(nLev >1){
					   
		   met_comb <- rbind.data.frame(met_comb,data.frame(factorLevel = nLev, model = m,
					   cor = met$cor, rmse = met$rmse, n_test = met$n_test,
					   stringsAsFactors = FALSE))
		  }
		  
		 }
		 metrics_all[[length(metrics_all)+1L]] <- met_comb
			
 
		   # Obs/Pred table — all columns must have the same #rows
		   tab_core <- DT[ok_idx, IDCols, drop = FALSE]
		   if (nrow(tab_core)) {
			 tab <- cbind.data.frame(
			  tab_core,
			  Obs = obs,
			  Pred = pred,
			  model = rep(m, length(ok_idx)),
			  replicate = rep(irep, length(ok_idx)),
			  stringsAsFactors = FALSE
			 )
			 if (length(IDCols)) names(tab)[seq_along(IDCols)] <- IDColsMod
			 fits_all[[length(fits_all)+1L]] <- tab
		   }
       }
    }

}	
	metrics_long <- if (length(metrics_all)) do.call(rbind, metrics_all) else data.frame()
	var_long     <- if (length(var_all))     do.call(rbind, var_all)     else data.frame()
	fits_long    <- if (length(fits_all))    do.call(rbind, fits_all)    else data.frame()

    metrics_summary <- if (nrow(metrics_long)) {
     aggregate(cbind(cor, rmse) ~ model, data = metrics_long, function(x)
      c(mean = mean(x, na.rm = TRUE), sd = stats::sd(x, na.rm = TRUE), n = sum(is.finite(x))))
    }else data.frame()

 

# safe builder for metrics_summary from aggregate(cbind(cor, rmse) ~ model, ...)
  build_metrics_summary <- function(ms) {
   if (!nrow(ms)) return(data.frame())

   to_mat <- function(x) {
    if (is.matrix(x)) return(x)
    if (is.list(x))  return(do.call(rbind, x))
    # single named vector
    m <- matrix(as.numeric(x), nrow = 1)
    colnames(m) <- names(x)
    m
   }

  cor_mat  <- to_mat(ms$cor)
  rmse_mat <- to_mat(ms$rmse)

  # ensure expected colnames
  if (is.null(colnames(cor_mat)))  colnames(cor_mat)  <- c("mean","sd","n")[seq_len(ncol(cor_mat))]
  if (is.null(colnames(rmse_mat))) colnames(rmse_mat) <- c("mean","sd","n")[seq_len(ncol(rmse_mat))]

  data.frame(
    model      = ms$model,
    cor_mean   = cor_mat[,  "mean", drop = TRUE],
    cor_sd     = cor_mat[,  "sd",   drop = TRUE],
    cor_n      = cor_mat[,  "n",    drop = TRUE],
    rmse_mean  = rmse_mat[, "mean", drop = TRUE],
    rmse_sd    = rmse_mat[, "sd",   drop = TRUE],
    rmse_n     = rmse_mat[, "n",    drop = TRUE],
    row.names  = NULL
  )
}

# Build metrics summary
metrics_summary <- if (nrow(metrics_long)) {
  agg <- aggregate(cbind(cor, rmse) ~ model, data = metrics_long, function(x)
    c(mean = mean(x, na.rm = TRUE), sd = stats::sd(x, na.rm = TRUE), n = sum(is.finite(x))))
  build_metrics_summary(agg)
} else data.frame()


 print(metrics_summary)

  list(
    metrics_long    = metrics_long,
    var_long        = var_long,
    fits_long       = fits_long,
    metrics_summary = metrics_summary,
    cv              = fit_obj$cv
  )
 
}




### 

getME_CV <- function(DT_1_Filt_List,genoDat_List,traits,KG=NULL,KE=NULL,CVMet,factVar,K,NIter,KMethod="Linear",FitEnvModels=FALSE,Reaction=FALSE,dimension_KE=NULL,
  bandwidth = 1,quantil = 0.5,fixedME,envVar,IDColsME,IDColME,LocME,YrME,b_iter = 1000,b_burnin = 200,b_thin = 10,b_tol = 1e-10,b_R2 = 0.5, b_digits = 4){

 print("ME_CV_In")
 nTraits <- length(traits)
 UniqID <- IDColME
 EnvVar <- envVar
 LineID <- "Strain"
  
 ### 
 
 ME_Out_CV_Trt <- list()
 DT_2_List <- list() 
 IDColsMEList_Out <- list() 
 
 
 if(FitEnvModels){
    ke <- KE
 }else{
    ke <- NULL 
 }
 
 for(nTrt in 1:nTraits){
 
  DT_1 <- DT_1_Filt_List[[nTrt]]
  genoDat <- genoDat_List[[nTrt]]
  trait <- traits[nTrt]
 
  if(LocME == "All"){
		DT_1A <- DT_1
	 }else if(LocME != "All"){
	    locInd <- which(DT_1$Loc %in% LocME)
		DT_1A <- DT_1[locInd,]
  } 
 
  if(YrME =="All"){ 
		DT_1B <- DT_1A
  }else if(YrME != "All"){ 
		yrInd <- which(DT_1A$Year %in% YrME)
		DT_1B <- DT_1A[yrInd,] 
  }

#### 
  
  DT_2 <- DT_1B
  dim(DT_2)
  DT_2$Loc <- as.factor(DT_2$Loc) 
  Loc <- levels(factor(DT_2$Loc))
  
  #nanInd <-   which(is.nan(DT_2[,trait]))
  nanInd <- which(is.nan(suppressWarnings(as.numeric(DT_2[[trait]])))) 
  if(length(nanInd)>0){DT_2 <- DT_2[-nanInd,]}
  
  DT_2 <- droplevels(DT_2)
  Trait <- trait
  
#### 
### Set Env and Trait Value Columns   

  selColInd <- match(c(EnvVar,LineID,Trait,UniqID),colnames(DT_2))
  selIDColInd0 <- match(c(EnvVar,LineID,UniqID),IDColsME)
  if(anyNA(selIDColInd0)) selIDColInd <- selIDColInd0[!is.na(selIDColInd0)] else selIDColInd <- selIDColInd0
  
  colnames(DT_2)[selColInd] <- c("env","gid","value","uniqID") 
  loc <- levels(factor(DT_2$env))
  
  IDColsMEMod <- IDColsME
  IDColsMEMod[selIDColInd] <- c("env","gid","uniqID")
  
 ## Modify all modified vars
  
  factInd <- which(IDColsME %in% factVar)
  factVarMod <- factVar
  factVarMod <- IDColsMEMod[factInd]
  
##  
  fixInd <- which(IDColsME %in% fixedME)
  fixedMEMod <-  IDColsMEMod[fixInd] 

##  
  ke <- KE
  strainGeno <- rownames(genoDat)

##
  IDColsMEList <- list(IDColsME,IDColsMEMod)
  names(IDColsMEList) <- c("IDCols","IDColsMod")
  
### 
  DT_2$Obs <- DT_2$value
  ord <- order(DT_2$env, DT_2$gid)
  DT_2_ord <- DT_2[ord, , drop = FALSE]
  
  
  
### 
    
   if(CVMet=="CV_LOFO"){
	   print(paste("Running Leave One ",factVarMod," Out CV",sep=""))
	   factorsVar <- levels(factor(DT_2[,factVarMod]))
   }else if(CVMet!= "CV_LOFO"){
	   print(paste("Running ",CVMet,"cross validation",sep=""))
   }
 
###

  fitMEModels_CV_fits <- function(
	  DT, genoDat, strainGeno,
	  KG = NULL, KE = NULL,Fixed,
	  CVMet, k, nIter,FactVar,method,
	  Reaction = FALSE, dimension_KE=NULL,
	  bandwidth = 1,quantil = 0.5,  
	  trait = NULL,                # e.g., "Maturity.rating" to round predictions
	  store_full_fits = FALSE ,     # set TRUE only if you really need raw fit objects (memory-heavy)
      b_iter = 1000,b_burnin = 200,b_thin = 10,b_tol = 1e-10,b_R2 = 0.5, b_digits =4
  ){
  
  requireNamespace("foreach", quietly = TRUE)
  print("MECV Fit - in")

  DT_2A <- DT
  DT_2B <- droplevels(DT)

  
  getTstIndices_CV_Data <- function(DT_2B, CVMet, nIter = 5, k = 5,cvFactVar = NULL,
                                   id_col = "gid", env_col = "env", y_col = "value",
                                   base_seed = 125L,
                                   cv00_partial_prop = 0.2) {

 
   
## CV1, where novel genotypes in tested environments are predicted.
## CV2, where tested genotypes in tested environments are predicted.
## CV0, where tested genotypes in untested novel environments are predicted.
## CV00, where novel genotypes in novel environments are predicted.
## CV LOFO (Leave One Factor Out), eg: Leave One Test Out/ Leave One Line Out cross validation.
   
  print("TstInd_In")

  stopifnot(is.data.frame(DT_2B))
  stopifnot(all(c(id_col, env_col, y_col) %in% names(DT_2B)))
  if (k < 2 && CVMet %in% c("CV1","CV2","CV0","CV00")) {
    stop("k must be >= 2 for the requested CV method.")
  }

  N <- nrow(DT_2B)

  # ---- helpers ----
  # split a set of integer indices (1..n) into k disjoint, near-equal folds
  .split_kfold <- function(n, k) {
    perm <- sample.int(n)
    base <- n %/% k; r <- n %% k
    sizes <- rep(base, k); if (r > 0) sizes[seq_len(r)] <- sizes[seq_len(r)] + 1L
    split(perm, rep(seq_len(k), sizes))
  }
    

  split_kfold_indices <- function(items, k){
	  m <- length(items)
	  out <- vector("list", k)
	  if (m == 0L) return(out)

	  perm  <- sample(items, m)
	  base  <- m %/% k
	  r     <- m %% k

	  sizes <- rep.int(base, k)
	  if (r > 0L) {
		# Randomly choose which folds receive the r extra rows (spreads load across folds)
		extra <- sample.int(k, r)
		sizes[extra] <- sizes[extra] + 1L
	  }

	  idx <- rep.int(seq_len(k), sizes)
	  tmp <- split(perm, idx)

	  for (f in seq_len(k)) out[[f]] <- if (!is.null(tmp[[as.character(f)]])) as.integer(tmp[[as.character(f)]]) else integer(0L)
	  out
   }

 

  # Make containers (rep x fold)
  DT_masked_rep <- vector("list", nIter)
  train_idx_rep <- vector("list", nIter)
  test_idx_rep  <- vector("list", nIter)

  # ============================================================
  # CV1: leave-genotypes-out across ALL environments
  # Test = all rows of the held-out genotype set
  # ============================================================
  if (CVMet == "CV1") {
    unq_ids <- unique(DT_2B[[id_col]])
    n_ids   <- length(unq_ids)
    if (k > n_ids) stop("k cannot exceed the number of unique genotypes (CV1).")

    for (rep in seq_len(nIter)) {
      set.seed(base_seed + rep)

      # disjoint folds over genotypes
      idx_in_ids <- .split_kfold(n_ids, k)

      # per-fold results
      DT_list   <- vector("list", k)
      tr_list   <- vector("list", k)
      tst_list  <- vector("list", k)

      for (f in seq_len(k)) {
        test_ids_idx <- sort(idx_in_ids[[f]])
        test_ids     <- unq_ids[test_ids_idx]

        test_rows <- which(DT_2B[[id_col]] %in% test_ids)
        train_rows <- setdiff(seq_len(N), test_rows)

        DT_f <- DT_2B
        DT_f[[y_col]][test_rows] <- NA

        DT_list[[f]]  <- DT_f
        tr_list[[f]]  <- train_rows
        tst_list[[f]] <- test_rows
      }

      DT_masked_rep[[rep]] <- DT_list
      train_idx_rep[[rep]] <- tr_list
      test_idx_rep [[rep]] <- tst_list
    }

    return(list(DT_masked = DT_masked_rep,
                train_idx = train_idx_rep,
                test_idx  = test_idx_rep,
                cv = "CV1",
                id_lookup = unq_ids))
  }

  # ============================================================
  # CV2: predict missing G×E cells; each genotype remains observed somewhere
  # Test = a subset of rows per genotype; small m (<=1) never masked
  # Works for unbalanced data (different m per genotype)
  # ============================================================
  if (CVMet == "CV2") {
    # Pre-split rows by genotype
    rows_by_gid <- split(seq_len(N), DT_2B[[id_col]])

    for (rep in seq_len(nIter)) {
      set.seed(base_seed + rep)

      # fold assignment per row (0 = always train; 1..k = test fold)
      fold_assign <- integer(N)

      for (g in names(rows_by_gid)) {
        rows_g <- rows_by_gid[[g]]
        m <- length(rows_g)
        if (m <= 1L) {
          # not enough rows to mask -> keep in training for all folds
          fold_assign[rows_g] <- 0L
        } else {
          # distribute rows of this genotype over folds (disjoint)
          # perm <- sample(rows_g, m)
          # base <- m %/% k; r <- m %% k
          # sizes <- rep(base, k); if (r > 0) sizes[seq_len(r)] <- sizes[seq_len(r)] + 1L
          # splits <- split(perm, rep(seq_len(k), sizes))
		  
		  splits <- split_kfold_indices(rows_g, k)
 	  
		  
          for (f in seq_len(k)) {
            if (length(splits[[f]]) > 0L) fold_assign[splits[[f]]] <- f
          }
        }
      }

      DT_list   <- vector("list", k)
      tr_list   <- vector("list", k)
      tst_list  <- vector("list", k)

      for (f in seq_len(k)) {
        test_rows <- which(fold_assign == f)
        train_rows <- setdiff(seq_len(N), test_rows)

        DT_f <- DT_2B
        if (length(test_rows)) DT_f[[y_col]][test_rows] <- NA

        DT_list[[f]]  <- DT_f
        tr_list[[f]]  <- train_rows
        tst_list[[f]] <- test_rows
      }

      DT_masked_rep[[rep]] <- DT_list
      train_idx_rep[[rep]] <- tr_list
      test_idx_rep [[rep]] <- tst_list
    }

    return(list(DT_masked = DT_masked_rep,
                train_idx = train_idx_rep,
                test_idx  = test_idx_rep,
                cv = "CV2"))
  }

  # ============================================================
  # CV0: leave-environment-out
  # Test = ALL rows from a held-out environment fold
  # Handles unbalanced presence/absence of genotypes by construction
  # ============================================================
  if (CVMet == "CV0") {
    unq_env <- unique(DT_2B[[env_col]])
    n_env   <- length(unq_env)
    if (k > n_env) stop("k cannot exceed the number of unique environments (CV0).")

    for (rep in seq_len(nIter)) {
      set.seed(base_seed + rep)

      # disjoint folds over environments
      idx_in_env <- .split_kfold(n_env, k)

      DT_list   <- vector("list", k)
      tr_list   <- vector("list", k)
      tst_list  <- vector("list", k)

      for (f in seq_len(k)) {
        test_env_idx <- sort(idx_in_env[[f]])
        test_envs    <- unq_env[test_env_idx]

        test_rows <- which(DT_2B[[env_col]] %in% test_envs)
        train_rows <- setdiff(seq_len(N), test_rows)

        DT_f <- DT_2B
        if (length(test_rows)) DT_f[[y_col]][test_rows] <- NA

        DT_list[[f]]  <- DT_f
        tr_list[[f]]  <- train_rows
        tst_list[[f]] <- test_rows
      }

      DT_masked_rep[[rep]] <- DT_list
      train_idx_rep[[rep]] <- tr_list
      test_idx_rep [[rep]] <- tst_list
    }

    return(list(DT_masked = DT_masked_rep,
                train_idx = train_idx_rep,
                test_idx  = test_idx_rep,
                cv = "CV0",
                env_lookup = unq_env))
  }

  # ============================================================
  # CV00: “hard + partial” environment masking (variant you coded)
  # For each env fold f:
  #   - mask ALL rows from the envs in fold f (hard removal)
  #   - PLUS randomly mask a proportion (cv00_partial_prop) of genotypes 
  #     from the remaining envs (partial removal) to create novel geno x novel environment
  # Works for unbalanced data.
  # ============================================================
  if (CVMet == "CV00") {
	  if (!(cv00_partial_prop > 0 && cv00_partial_prop < 1)) {
		stop("cv00_partial_prop must be in (0,1).")
	  }
	  N <- nrow(DT_2B)
	  unq_env <- sort(unique(DT_2B[[env_col]]))
	  n_env   <- length(unq_env)
	  if (k > n_env) stop("k cannot exceed the number of unique environments (CV00).")

	  DT_masked_rep <- vector("list", nIter)
	  train_idx_rep <- vector("list", nIter)
	  test_idx_rep  <- vector("list", nIter)
	  novel_gid_rep <- vector("list", nIter)

	  for (rep in seq_len(nIter)) {
		set.seed(base_seed + rep)
		
		env_folds <- .split_kfold(n_env, k)

		DT_list <- vector("list", k)
		tr_list <- vector("list", k)
		tst_list <- vector("list", k)
		gid_list <- vector("list", k)

		for (f in seq_len(k)) {
		  hard_envs <- unq_env[ sort(env_folds[[f]]) ]
		  soft_envs <- setdiff(unq_env, hard_envs)

		  hard_rows <- which(DT_2B[[env_col]] %in% hard_envs)
		  soft_rows <- which(DT_2B[[env_col]] %in% soft_envs)
		  
		  ensure_overlap <- TRUE
		
		  # Candidate genotypes to potentially make novel
		  gids_soft <- unique(DT_2B[[id_col]][soft_rows])
		  if (ensure_overlap) {
			# keep only those that also occur in the hard envs so we can compute metrics
			gids_hard <- unique(DT_2B[[id_col]][hard_rows])
			gids_cand <- intersect(gids_soft, gids_hard)
		  } else {
			gids_cand <- gids_soft
		  }

          n_gids_hard <- length(gids_hard)

		  n_cand <- length(gids_cand)
		  n_mask <- max(0L, floor(n_cand * cv00_partial_prop))
		  masked_gids <- if (n_mask > 0) sample(gids_cand, n_mask, replace = FALSE) else character(0)

		  # Rows of masked genotypes across ALL envs → remove from training (keep them novel)
		  rm_rows_all <- if (length(masked_gids)) which(DT_2B[[id_col]] %in% masked_gids) else integer(0)

		  # Evaluation set = masked genotypes × HARD (left-out) envs
		  test_rows <- if (length(masked_gids)) {
			which(DT_2B[[env_col]] %in% hard_envs & DT_2B[[id_col]] %in% masked_gids)
		  } else integer(0)
		  
		  min_test_rows <- length(unique(DT_2B[[id_col]]))/(2*k)
		  

		  if (length(test_rows) < min_test_rows) {
			# not enough eval rows—skip masking in this fold
			masked_gids <- character(0)
			rm_rows_all <- integer(0)
			test_rows   <- integer(0)
		  }

		  # Mask values (training is the complement; models see NAs)
		  DT_f <- DT_2B
		  if (length(rm_rows_all)) DT_f[[y_col]][rm_rows_all] <- NA

		  train_rows <- setdiff(seq_len(N), rm_rows_all)

		  DT_list[[f]] <- DT_f
		  tr_list[[f]] <- train_rows
		  tst_list[[f]] <- sort(unique(test_rows))
		  gid_list[[f]] <- masked_gids
		}

		DT_masked_rep[[rep]] <- DT_list
		train_idx_rep[[rep]] <- tr_list
		test_idx_rep [[rep]] <- tst_list
		novel_gid_rep[[rep]] <- gid_list
	  }

	  return(list(
		DT_masked   = DT_masked_rep,
		train_idx   = train_idx_rep,
		test_idx    = test_idx_rep,
		novel_gids  = novel_gid_rep,
		cv          = "CV00",
		env_levels  = unq_env,
		partial_prop = cv00_partial_prop
	  ))
    }

####	
  if (CVMet == "CV_LOFO"){
	  fact_col <- which(colnames(DT_2B) %in% cvFactVar) 
	 
	  if (length(fact_col) ==0) {
		stop("Factor for leave-one-factor-level-out CV should be present in data table.")
	  }
	  
	  N <- nrow(DT_2B)
	  unq_env <- sort(unique(DT_2B[[env_col]]))
	  n_env   <- length(unq_env)
	  
	  unq_factrs <- levels(factor(DT_2B[[fact_col]]))
	  n_factrs   <- length(unq_factrs)
	  
	  nIter <- 1

	  DT_masked_rep <- vector("list", nIter)
	  train_idx_rep <- vector("list", nIter)
	  test_idx_rep  <- vector("list", nIter)
	  novel_gid_rep <- vector("list", nIter)
	  
	  for(rep in seq_len(nIter)){
	   set.seed(base_seed + rep)
     
       k <- n_factrs
	   fact_lev <- unq_factrs

       # per-fold results
       DT_list   <- vector("list", k)
       tr_list   <- vector("list", k)
       tst_list  <- vector("list", k)

       for (f in seq_len(k)) {
        
		test_rows <- which(DT_2B[[fact_col]] %in% fact_lev[f])
        train_rows <- setdiff(seq_len(N), test_rows)

        DT_f <- DT_2B
        DT_f[[y_col]][test_rows] <- NA

        DT_list[[f]]  <- DT_f
        tr_list[[f]]  <- train_rows
        tst_list[[f]] <- test_rows
      }

      DT_masked_rep[[rep]] <- DT_list
      train_idx_rep[[rep]] <- tr_list
      test_idx_rep [[rep]] <- tst_list
    }

    return(list(DT_masked = DT_masked_rep,
                train_idx = train_idx_rep,
                test_idx  = test_idx_rep,
                cv = "CV_LOFO",
                factor_levels = unq_factrs))

	}

  stop("Unknown CVMet. Use one of: 'CV1', 'CV2', 'CV0', 'CV00'.'CV_LOFO'")
} 

  # CV splits
  
  Dat_Out <- getTstIndices_CV_Data(DT_2B, CVMet, nIter, k,cvFactVar=FactVar)
  print(is.null(Dat_Out))
  
  nReps   <- length(Dat_Out$DT_masked)
  N       <- nrow(DT_2B)
  
 #If KG is provided, ignore GB/GK method
  
  if (!is.null(KG)) method <- NULL

# helper to fit one fold and return predictions + VC (not raw fits unless asked)
 
  
  fit_DTfold <- function(DT_fold,genoDat,trait, KG, KE,fixedCovar,cvFactVar=NULL,Reaction, method,intcpt.rand=FALSE,dimension_KE=NULL,bandwidth = 1,quantil = 0.5,b_iter = 1000,b_burnin = 200,b_thin = 10,b_tol = 1e-10,b_R2 = 0.5, b_digits = 4) {
    
	print("fit_fold_in")
	Y   <- DT_fold[, c("env","gid","value")]
    y   <- "value"; gid <- "gid"; env <- "env"
    
	ne  <- length(unique(Y$env))
    X   <- if (!is.null(rownames(genoDat))) genoDat[which(rownames(genoDat) %in% Y$gid), , drop = FALSE] else genoDat
    KMethod <- method 
	fitModels <- list(); raw_store <- list()
	addCol <- cvFactVar
	
    if(ne>1){

        # --- Build kernels ---
	
		MM <- get_kinship_kernels(Y,X,K_G = KG, K_E = KE,intercept.random=intcpt.rand,model="MM",method=KMethod,dimension_KE=dimension_KE,bandwidth = bandwidth,quantil = quantil,reaction=Reaction)
		MDs <- get_kinship_kernels(Y,X,K_G = KG,K_E = KE,intercept.random=intcpt.rand,model="MDs",method=KMethod,dimension_KE=dimension_KE,bandwidth = bandwidth,quantil = quantil,reaction=Reaction)
		MDe <- get_kinship_kernels(Y,X,K_G = KG,K_E= KE,intercept.random=intcpt.rand,model="MDe",method=KMethod,dimension_KE=dimension_KE,bandwidth = bandwidth,quantil = quantil,reaction=Reaction)
		
       	### Set fixed effect matrix         
        lev_env <- levels(DT_fold$env)
        #fixed = model.matrix(as.formula(paste(" ~ 0+", fixedCovar,sep="")),DT_fold)
		
		fixed = model.matrix(as.formula(paste("~ 0 +", paste(fixedCovar, collapse = " + "))), DT_fold)

        NE_tab  <- table(DT_fold$env)
        NE <- as.integer(NE_tab[lev_env])  # aligned to design
	    uniqid <- "uniqID"
		
	   # --- Fit kernel models ---
       fit_MM  <- fit_kernel_models(y = y, env = env, gid = gid, uniqID=uniqid, Data = DT_fold, random = MM,  fixed = fixed, engine="BGGE",addCol= addCol,verbose=TRUE,iterations = b_iter, burnin = b_burnin, thining = b_thin, tol = b_tol, R2 = b_R2,digits= b_digits)
       fit_MDs <- fit_kernel_models(y = y, env = env, gid = gid, uniqID=uniqid, Data = DT_fold, random = MDs, fixed = fixed, engine="BGGE",addCol= addCol,verbose=TRUE,iterations = b_iter, burnin = b_burnin, thining = b_thin, tol = b_tol, R2 = b_R2,digits= b_digits)
       fit_MDe <- fit_kernel_models(y = y, env = env, gid = gid, uniqID=uniqid, Data = DT_fold, random = MDe, fixed = fixed, engine="BGGE",addCol= addCol,verbose=TRUE,iterations = b_iter, burnin = b_burnin, thining = b_thin, tol = b_tol, R2 = b_R2,digits= b_digits)
       
	 
       fitModels$MM  <- list(yHat = fit_MM$yHat,dat=fit_MM$dat, VarComp = fit_MM$VarComp)
	   fitModels$MDs <- list(yHat = fit_MDs$yHat,dat=fit_MDs$dat, VarComp = fit_MDs$VarComp)
	   fitModels$MDe <- list(yHat = fit_MDe$yHat,dat=fit_MDe$dat, VarComp = fit_MDe$VarComp)

	  if (store_full_fits) raw_store <- list(MM = fit_MM, MDs = fit_MDs, MDe = fit_MDe)
 	   
	}else if(ne==1){
        SM <- get_kinship_kernels(Y,X,KG,KE,intercept.random=intcpt.rand,model="SM",method=KMethod,dimension_KE=dimension_KE,bandwidth = bandwidth,quantil = quantil,reaction=Reaction)
        fixed <- model.matrix(~1, DT_fold)
		uniqid <- "uniqID"
		fit_SM <- fit_kernel_models(y = y, env = env, gid = gid,uniqID = uniqid,Data = DT_fold, random = SM, fixed = fixed,engine="BGGE",addCol= addCol,verbose=TRUE,iterations = b_iter, burnin = b_burnin, thining = b_thin, tol = b_tol, R2 = b_R2,digits= b_digits)
        fitModels$SM <- list(yHat = fit_SM$yHat,dat=fit_SM$dat, VarComp = fit_SM$VarComp)
        if (store_full_fits) raw_store <- list(SM = fit_SM)
    }
	
	# Optional rounding for ordinal trait
    if (identical(trait, "Maturity.rating")) {
      for (m in names(fitModels)) fitModels[[m]]$yHat <- round(fitModels[[m]]$yHat)
	  
    }
  
   list(models = fitModels, raw = if (store_full_fits) raw_store else NULL)
  }
	
	
#### For loop version  
  # rep_results <- list() 
  # for(irep in seq_len(nReps)){
    # nFolds <- length(Dat_Out$DT_masked[[irep]])
    # fold_list <- vector("list", nFolds)

    # for (fold in seq_len(nFolds)){
      # res <- try({
        # DT_fold <- Dat_Out$DT_masked[[irep]][[fold]]
        # tst_idx <- Dat_Out$test_idx[[irep]][[fold]]
		# print(colnames(DT_fold))
        # # keep original test indices (for later scoring)
        # out_fit <- fit_DTfold(droplevels(DT_fold),genoDat,trait,KG,KE,Fixed,cvFactVar=FactVar,Reaction, method, dimension_KE=NULL, bandwidth = 1,quantil = 0.5,b_iter = b_iter,b_burnin = b_burnin,b_thin = b_thin,b_tol = b_tol,b_R2 = b_R2, b_digits = b_digits)
        # list(status = "ok", models = out_fit$models, raw = out_fit$raw, tst_idx = as.integer(tst_idx))
      # }, silent = TRUE)

      # if (inherits(res, "try-error")) {
        # fold_list[[fold]] <- list(status = "error", error = as.character(res), models = NULL, raw = NULL, tst_idx = integer(0))
      # } else {
        # fold_list[[fold]] <- res
      # }
    # }
    
	# rep_results[[irep]] <- list(list(folds = fold_list))
  # }
  
 ####  foreach version
library(doParallel)
library(foreach)

# backend
registerDoParallel(min(max(detectCores() - 1, 1), 10))

# figure out folds per replication (robust even if they vary)
nFolds_by_rep <- vapply(Dat_Out$DT_masked, length, integer(1))
stopifnot(length(nFolds_by_rep) == nReps)
maxFolds <- max(nFolds_by_rep)

# index all (irep, fold) pairs that exist
idx <- do.call(rbind, lapply(seq_len(nReps), function(r) {
  cbind(irep = r, fold = seq_len(nFolds_by_rep[r]))
}))
idx <- as.data.frame(idx)

# run all tasks in parallel
 task_results <- foreach(k = seq_len(nrow(idx)),
                        .packages=c("BGGE","BGLR"),
                        .export = c("fit_kernel_models","get_kinship_kernels")
                       
  ) %dopar% {
  
  irep <- idx$irep[k]
  fold <- idx$fold[k]

  # isolate data for this task
  DT_fold <- Dat_Out$DT_masked[[irep]][[fold]]
  tst_idx <- Dat_Out$test_idx[[irep]][[fold]]

  DT_fold$isTest <- 0
  DT_fold$isTest[tst_idx] <- 1

  # fit_DTfold <- function(DT_fold,genoDat,trait, KG, KE,fixedCovar,cvFactVar=NULL,Reaction, method,intcpt.rand=FALSE,dimension_KE=NULL,bandwidth = 1,quantil = 0.5,b_iter = 1000,b_burnin = 200,b_thin = 10,b_tol = 1e-10,b_R2 = 0.5, b_digits = 4) {

  # do NOT print from workers; capture if you need it
  # run safely
  res <- try({
    ofit <- fit_DTfold(
      droplevels(DT_fold), genoDat, trait, KG, KE, Fixed,
      cvFactVar = FactVar, Reaction, method, intcpt.rand=FALSE,
      dimension_KE = dimension_KE, bandwidth = bandwidth, quantil = quantil,
      b_iter = b_iter, b_burnin = b_burnin, b_thin = b_thin,
      b_tol = b_tol, b_R2 = b_R2, b_digits = b_digits
    )
    list(
      status = "ok",
      models = ofit$models,
      raw    = ofit$raw,
      tst_idx = as.integer(tst_idx)
    )
  }, silent = TRUE)

  # normalize output
  if (inherits(res, "try-error")) {
    out <- list(
      status = "error",
      error  = as.character(res),
      models = NULL, raw = NULL, tst_idx = integer(0)
    )
  } else {
    out <- res
  }

  # always include coordinates so we can rebuild structure
  out$irep <- irep
  out$fold <- fold
  out
}

# rebuild: rep_results[[irep]] -> list(folds = list( ... per fold ... ))
  rep_results <- vector("list", nReps)

  for (irep in seq_len(nReps)){
	  nFolds <- nFolds_by_rep[irep]
	  fold_list <- vector("list", nFolds)

	  # pick results for this irep
	  items <- Filter(function(x) x$irep==irep,task_results)

	  # place by fold index
	  for (it in items){
		fold_list[[it$fold]] <- list(
		  status = it$status,
		  models = it$models,
		  raw    = it$raw,
		  tst_idx = it$tst_idx
		)
	  }

	  rep_results[[irep]] <- list(folds = fold_list)
  }

  #rep_results_c <- lapply(rep_results,function(x) do.call(c,lapply(x,function(y) y)))
  
  # Shape:
  # results[[rep]]$folds[[fold]]$models[["MM"|"MDs"|"MDe"| "SM"]] = list(yHat=..., VarComp=...)
  # results[[rep]]$folds[[fold]]$tst_idx = integer vector (original row indices)
  # results[[rep]]$folds[[fold]]$status / $error
  return(list(
    cv      = Dat_Out$cv,
    results = rep_results,
    nrow    = N
  ))
}


	
	ME_CV <- fitMEModels_CV_fits(DT_2_ord,genoDat,strainGeno,KG=KG,KE=ke,Fixed=fixedMEMod,CVMet,K,NIter,FactVar=factVarMod,method=KMethod,Reaction= Reaction,dimension_KE,bandwidth = bandwidth,quantil = quantil,trait = NULL,store_full_fits = FALSE, b_iter = b_iter,b_burnin = b_burnin,b_thin = b_thin,b_tol = b_tol,b_R2 = b_R2, b_digits = b_digits)
	ME_Out_CV_Trt[[nTrt]] <- ME_CV
   
    DT_2_List[[nTrt]] <- DT_2_ord
	IDColsMEList_Out[[nTrt]] <- IDColsMEList
  }
  
  outList <- list(ME_Out_CV_Trt,DT_2_List,IDColsMEList_Out)
  names(outList) <- c("results","DT","IDColsME")
  return(outList)
}


#getMEPred <- function(DT_1_Filt_List,genoDat_List,traits,KG=NULL,KE=NULL,KMethod="Linear",FitEnvModels=FALSE,fixedME=fixME,envVar=varEnv,IDColsME,LocME=LocationME,YrME=YearME)

### 

fitMEModels_LOFO_Pred <- function(DT_1_Filt_List,genoDat_List,traits,KG = NULL,KE = NULL,factrVar, maskFactrLev, maskProp=1,nSampleReps=1,fixedME,envVar,IDColsME,IDColME,LocME,YrME,KMethod,FitEnvModels=FALSE,Reaction = FALSE,dimension_KE=NULL,bandwidth = 1,quantil = 0.5,b_iter = 1000,b_burnin = 200,b_thin = 10,b_tol = 1e-10,b_R2 = 0.5, b_digits = 4){


 print("ME_GP_In")
 nTraits <- length(traits)
 UniqID <- IDColME
 
 ME_Out_CV_Trt <- list()
 DT_2_List <- list() 
 IDColsMEList_Out <- list() 
  
 if(FitEnvModels){
    ke <- KE
 }else{
    ke <- NULL 
 }
  
 cor_LOT_CV_List_Trt <- list()
 var_LOT_CV_List_Trt <- list()
 fit_Out_LOT_CV_List_Trt <- list()
  
 
 for(nTrt in 1:nTraits){
 
  DT_1 <- DT_1_Filt_List[[nTrt]]
  genoDat <- genoDat_List[[nTrt]]
  trait <- traits[nTrt]
 
  if(LocME == "All"){
		DT_1A <- DT_1
  }else if(LocME != "All"){
	    locInd <- which(DT_1$Loc %in% LocME)
		DT_1A <- DT_1[locInd,]
  } 
 
  if(YrME =="All"){ 
		DT_1B <- DT_1A
  }else if(YrME != "All"){ 
		yrInd <- which(DT_1A$Year %in% YrME)
		DT_1B <- DT_1A[yrInd,] 
  }

  
  nanInd <-   which(is.nan(DT_1B[,trait]))
  if(length(nanInd)>0){DT_1C <- DT_1B[-nanInd,]}else{DT_1C <- DT_1B}
  
  DT_2 <- DT_1C 
  dim(DT_2)
 
  # DT_2$Loc <- as.factor(DT_2$Loc) 
  # DT_2$Location <- DT_2$Loc
  # Loc <- levels(factor(DT_2$Loc))
  
  DT_2 <- droplevels(DT_2)
  EnvVar <- envVar
  LineID <- "Strain"
  Trait <- trait
 
## 
  selColInd <- match(c(EnvVar,LineID,Trait,UniqID),colnames(DT_2))
  selIDColInd <- match(c(EnvVar,LineID,UniqID),IDColsME)
  
  colnames(DT_2)[selColInd] <- c("env","gid","value","uniqID") 
  loc <- levels(factor(DT_2$env))
  
  IDColsMEMod <- IDColsME
  IDColsMEMod[selIDColInd] <- c("env","gid","uniqID")
  
##  
## Set Env and Trait Value Columns   
## Modify all modified vars
  
  factInd <- which(IDColsME %in% factrVar)
  factVarMod <- factrVar
  factVarMod <- IDColsMEMod[factInd]
  
##  
  fixInd <- which(IDColsME %in% fixedME)
  fixedMEMod <-  IDColsMEMod[fixInd] 

##  
  ke <- KE
  strainGeno <- rownames(genoDat)

##
  IDColsMEList <- list(IDColsME,IDColsMEMod)
  names(IDColsMEList) <- c("IDCols","IDColsMod")
  
### 

  fact_col <- which(colnames(DT_2) %in% factVarMod) 
  id_col = "gid"
  env_col = "env"
  y_col = "value"
  	 
  if(length(fact_col) ==0){
	stop("Factor for leave-one-factor-level-out CV should be present in data table.")
  }

  DT_2$Obs <- DT_2$value
  N <- nrow(DT_2)
  unq_env <- sort(unique(DT_2[[env_col]]))
  n_env   <- length(unq_env)
	  
  unq_factrs <- levels(factor(DT_2[[fact_col]]))
  n_factrs   <- length(unq_factrs)
  
###
# --- Prepare sampling replicates  & masks ---
  
  if(maskProp ==1){
	   nSampleReps <- 1
  }
 
#### 

 
  DT_masked_rep <- vector("list", nSampleReps)
  train_idx_rep <- vector("list", nSampleReps)
  test_idx_rep  <- vector("list", nSampleReps)
  novel_gid_rep <- vector("list", nSampleReps)

  base_seed <- 125 
    
  cor_LOT_CV_List_reps <- list()
  var_LOT_CV_List_reps <- list()
  fit_Out_LOT_CV_List_reps <- list() 
  
  ord <- order(DT_2$env,DT_2$gid)
  DT_2_ord <- DT_2[ord,,drop=FALSE]
  
  
  factr_mask <- DT_2_ord[[fact_col]] == maskFactrLev
  factrIndices <- which(factr_mask) # same rows in 2B; we only NA-out the value col 
  DT_2_Factr <- DT_2_ord[factrIndices,]

  nMask <- round(length(factrIndices)*maskProp,digits=0)
  k <- round(1/maskProp,digits=0)
  
 # maskfactrIndices <- sample(factrIndices,nMask,replace=FALSE)

 # Within a factor level perform k-fold CV-1 like split, where  
 # CV1: leave-genotypes-out across ALL environments
 # Test = all rows of the held-out genotype set
 # ============================================================
  
  unq_ids <- unique(DT_2_Factr[[id_col]])
  n_ids   <- length(unq_ids) 
	
  if (k > n_ids) stop("'k' cannot exceed the number of unique genotypes. Adjust mask proportion. 
                       To decrease 'k' increase mask proportion and vice versa")

  .split_kfold <- function(n, k) {
    perm <- sample.int(n)
    base <- n %/% k; r <- n %% k
    sizes <- rep(base, k); if (r > 0) sizes[seq_len(r)] <- sizes[seq_len(r)] + 1L
    split(perm, rep(seq_len(k), sizes))
  }

  for (rep in seq_len(nSampleReps)){
     
	  set.seed(base_seed + rep)

      # disjoint folds over genotypes
      idx_in_ids <- .split_kfold(n_ids, k)
      
      # per-fold results
      DT_list   <- vector("list", k)
      tr_list   <- vector("list", k)
      tst_list  <- vector("list", k)

      for(f in seq_len(k)){

	    DT_2_ord$isTest <- 0
	   
        test_ids_idx <- sort(idx_in_ids[[f]])
        test_ids     <- unq_ids[test_ids_idx]

        DT_2_Factr <- DT_2_ord[DT_2_ord[[fact_col]]== maskFactrLev,]
		DT_2_NonFactr <- DT_2_ord[DT_2_ord[[fact_col]]!= maskFactrLev,]

###
        test_rows_factr <- which(DT_2_Factr[[id_col]] %in% test_ids)
        
        DT_2_Factr$isTest[test_rows_factr] <- 1	
		DT_2_Factr[[y_col]][test_rows_factr] <- NA 
		
		DT_f <- rbind.data.frame(DT_2_Factr,DT_2_NonFactr)
			
		ord <- order(DT_f$env, DT_f$gid)
        DT_f_ord <- DT_f[ord, , drop = FALSE]
		
		N <- nrow(DT_f_ord) 
		test_rows <- which(DT_f_ord$isTest == 1)
		train_rows <- setdiff(seq_len(N), test_rows)

        DT_list[[f]]  <- DT_f_ord
        tr_list[[f]]  <- train_rows
        tst_list[[f]] <- test_rows
      }

      DT_masked_rep[[rep]] <- DT_list
      train_idx_rep[[rep]] <- tr_list
      test_idx_rep [[rep]] <- tst_list
    }

    MaskedData <- list(DT_masked = DT_masked_rep,
                       train_idx = train_idx_rep,
					   test_idx  = test_idx_rep,
                       factor_levels = unq_factrs)
 
   # after building MaskedData {...}

	uniqid <- "uniqID"
	addColName <- factVarMod  # single column name string (character scalar)

	fit_MM_df_Out  <- NULL
	fit_MDs_df_Out <- NULL
	fit_MDe_df_Out <- NULL
	fit_SM_df_Out  <- NULL

	varMM_LOT_CV  <- varMDs_LOT_CV <- varMDe_LOT_CV <- NULL
	corSM_LOT_CV  <- varSM_LOT_CV  <- NULL

	for (sampRepNo in seq_len(nSampleReps)) {

	  DT_lists  <- MaskedData$DT_masked[[sampRepNo]]
	  tr_lists  <- MaskedData$train_idx[[sampRepNo]]
	  tst_lists <- MaskedData$test_idx [[sampRepNo]]

	  for (f in seq_along(DT_lists)) {

		DT_f   <- DT_lists[[f]]
		tr_idx <- tr_lists[[f]]
		ts_idx <- tst_lists[[f]]

		# Response and keys
		y <- "value"; gid <- "gid"; env <- "env"

		# Align X to DT_f$gid
		idx <- match(DT_f[[gid]], rownames(genoDat))
		if (anyNA(idx)) {
		  missing_g <- unique(DT_f[[gid]][is.na(idx)])
		  stop("These gids are missing in genoDat: ",
			   paste(head(missing_g, 10), collapse = ", "),
			   if (length(missing_g) > 10) " ...")
		}
		X <- genoDat[idx, , drop = FALSE]

		# Optional kernels method if KG missing
		KMethod2 <- if (!is.null(KG)) NULL else KMethod

		ne <- length(unique(DT_f[[env]]))

		# Build fixed-effects matrix
		fixedMEMod_terms <- paste(fixedMEMod, collapse = " + ")
		fixed <- model.matrix(as.formula(paste("~ 0 +", fixedMEMod_terms)), data = DT_f)

		if (ne > 1) {
		  MM  <- get_kinship_kernels(DT_f[, c(env, gid, y)], X,
				   K_G = KG, K_E = ke, intercept.random = FALSE,
				   model = "MM",  method = KMethod2,
				   dimension_KE = dimension_KE, bandwidth = bandwidth,
				   quantil = quantil, reaction = Reaction)

		  MDs <- get_kinship_kernels(DT_f[, c(env, gid, y)], X,
				   K_G = KG, K_E = ke, intercept.random = FALSE,
				   model = "MDs", method = KMethod2,
				   dimension_KE = dimension_KE, bandwidth = bandwidth,
				   quantil = quantil, reaction = Reaction)

		  MDe <- get_kinship_kernels(DT_f[, c(env, gid, y)], X,
				   K_G = KG, K_E = ke, intercept.random = FALSE,
				   model = "MDe", method = KMethod2,
				   dimension_KE = dimension_KE, bandwidth = bandwidth,
				   quantil = quantil, reaction = Reaction)

		  fit_MM  <- fit_kernel_models(y = y, env = env, gid = gid, uniqID = uniqid,
						Data = DT_f, random = MM,  fixed = fixed, engine = "BGGE",
						addCol = addColName, verbose = TRUE,
						iterations = b_iter, burnin = b_burnin,
						thining = b_thin, tol = b_tol, R2 = b_R2, digits = b_digits)

		  fit_MDs <- fit_kernel_models(y = y, env = env, gid = gid, uniqID = uniqid,
						Data = DT_f, random = MDs, fixed = fixed, engine = "BGGE",
						addCol = addColName, verbose = TRUE,
						iterations = b_iter, burnin = b_burnin,
						thining = b_thin, tol = b_tol, R2 = b_R2, digits = b_digits)

		  fit_MDe <- fit_kernel_models(y = y, env = env, gid = gid, uniqID = uniqid,
						Data = DT_f, random = MDe, fixed = fixed, engine = "BGGE",
						addCol = addColName, verbose = TRUE,
						iterations = b_iter, burnin = b_burnin,
						thining = b_thin, tol = b_tol, R2 = b_R2, digits = b_digits)

		  if (identical(trait, "Maturity.rating")) {
			fit_MM$yHat  <- round(fit_MM$yHat,  0)
			fit_MDs$yHat <- round(fit_MDs$yHat, 0)
			fit_MDe$yHat <- round(fit_MDe$yHat, 0)
		  }

		  DT_Out  <- fit_MM$dat
		  Test_Idx <- which(DT_Out$isTest == 1)

		  obs_factr      <- DT_Out$Obs[Test_Idx]
		  pred_MM_factr  <- fit_MM$yHat [Test_Idx]
		  pred_MDs_factr <- fit_MDs$yHat[Test_Idx]
		  pred_MDe_factr <- fit_MDe$yHat[Test_Idx]

		  varMM_LOT_CV  <- fit_MM$VarComp
		  varMDs_LOT_CV <- fit_MDs$VarComp
		  varMDe_LOT_CV <- fit_MDe$VarComp

		  mm_df <- data.frame(
			UniqID = DT_Out[[uniqid]][Test_Idx],
			Strain = DT_Out[[gid]][Test_Idx],
			Env    = DT_Out[[env]][Test_Idx],
			Obs    = obs_factr,
			Pred   = pred_MM_factr
		  )
		  mm_df[[factrVar]] <- DT_Out[[addColName]][Test_Idx]

		  mds_df <- data.frame(
			UniqID = DT_Out[[uniqid]][Test_Idx],
			Strain = DT_Out[[gid]][Test_Idx],
			Env    = DT_Out[[env]][Test_Idx],
			Obs    = obs_factr,
			Pred   = pred_MDs_factr
		  )
		  mds_df[[factrVar]] <- DT_Out[[addColName]][Test_Idx]

		  mde_df <- data.frame(
			UniqID = DT_Out[[uniqid]][Test_Idx],
			Strain = DT_Out[[gid]][Test_Idx],
			Env    = DT_Out[[env]][Test_Idx],
			Obs    = obs_factr,
			Pred   = pred_MDe_factr
		  )
		  mde_df[[factrVar]] <- DT_Out[[addColName]][Test_Idx]

		  fit_MM_df_Out  <- rbind(fit_MM_df_Out,  mm_df)
		  fit_MDs_df_Out <- rbind(fit_MDs_df_Out, mds_df)
		  fit_MDe_df_Out <- rbind(fit_MDe_df_Out, mde_df)

		} else {
		  # Single-env
		  SM <- get_kinship_kernels(DT_f[, c(env, gid, y)], X,
				   K_G = KG, K_E = NULL, intercept.random = FALSE,
				   model = "SM", method = KMethod2,
				   dimension_KE = dimension_KE, bandwidth = bandwidth,
				   quantil = quantil, reaction = Reaction)

		  fixed1 <- model.matrix(~ 1, data = DT_f)

		  fit_SM <- fit_kernel_models(y = y, env = env, gid = gid, uniqID = uniqid,
					   Data = DT_f, random = SM, fixed = fixed1, engine = "BGGE",
					   addCol = addColName, verbose = TRUE,
					   iterations = b_iter, burnin = b_burnin,
					   thining = b_thin, tol = b_tol, R2 = b_R2, digits = b_digits)

		  if (identical(trait, "Maturity.rating")) fit_SM$yHat <- round(fit_SM$yHat, 0)

		  DT_Out  <- fit_SM$dat
		  # test rows already marked via masking (isTest == 1)
		  Test_Idx <- which(DT_Out$isTest == 1)

		  obs_factr   <- DT_Out$Obs[Test_Idx]
		  pred_SM     <- fit_SM$yHat[Test_Idx]

		  corSM_LOT_CV <- cor(pred_SM, obs_factr, use = "pairwise.complete.obs")
		  varSM_LOT_CV <- fit_SM$VarComp

		  sm_df <- data.frame(
			UniqID = DT_Out[[uniqid]][Test_Idx],
			Strain = DT_Out[[gid]][Test_Idx],
			Env    = DT_Out[[env]][Test_Idx],
			Obs    = obs_factr,
			Pred   = pred_SM
		  )
		  sm_df[[factrVar]] <- DT_Out[[addColName]][Test_Idx]

		  fit_SM_df_Out <- rbind(fit_SM_df_Out, sm_df)
		}
	  } # folds
	} # reps

	# Aggregate correlations and pack return
	if (!is.null(fit_MM_df_Out)) {
	  corMM_LOT_CV  <- cor(fit_MM_df_Out$Pred,  fit_MM_df_Out$Obs,  use = "pairwise.complete.obs")
	  corMDs_LOT_CV <- cor(fit_MDs_df_Out$Pred, fit_MDs_df_Out$Obs, use = "pairwise.complete.obs")
	  corMDe_LOT_CV <- cor(fit_MDe_df_Out$Pred, fit_MDe_df_Out$Obs, use = "pairwise.complete.obs")

	  cor_LOT_CV_List  <- list(MM  = corMM_LOT_CV, MDs = corMDs_LOT_CV, MDe = corMDe_LOT_CV)
	  var_LOT_CV_List  <- list(MM  = varMM_LOT_CV, MDs = varMDs_LOT_CV, MDe = varMDe_LOT_CV)
	  fit_Out_LOT_CV_List <- list(MM = fit_MM_df_Out, MDs = fit_MDs_df_Out, MDe = fit_MDe_df_Out)
	} else {
	  cor_LOT_CV_List  <- list(SM = corSM_LOT_CV)
	  var_LOT_CV_List  <- list(SM = varSM_LOT_CV)
	  fit_Out_LOT_CV_List <- list(SM = fit_SM_df_Out)
	}

   
   cor_LOT_CV_List_Trt[[nTrt]] <- cor_LOT_CV_List
   var_LOT_CV_List_Trt[[nTrt]] <- var_LOT_CV_List
   fit_Out_LOT_CV_List_Trt[[nTrt]] <- fit_Out_LOT_CV_List
  
  }
    
  # Named return for clarity
  return(list(
    Cor = cor_LOT_CV_List_Trt,
    vcomp = var_LOT_CV_List_Trt,
    preds = fit_Out_LOT_CV_List_Trt
  ))
}


#############################################


 # for(sampRepNo in 1:nSampleReps){
  
	  # DT_2_msk <- MaskedData$DT_masked[[sampRepNo]]
	  # #Test_Idx <- MaskedData$test_idx[[sampRepNo]]
	  
	  # # --- Response and keys ---
	  # Y   <- DT_2_msk[, c("env", "gid", "value")]
	  # y   <- "value"
	  # gid <- "gid"
	  # env <- "env"

	  # # --- Genotype matrix: align EXACTLY to Y$gid (order & size), error if missing ---
	  # idx <- match(Y$gid, rownames(genoDat))
	  # if (anyNA(idx)) {
		# missing_g <- unique(Y$gid[is.na(idx)])
		# stop("These gids in DT_2B$gid are missing in genoDat: ",
			 # paste(head(missing_g, 10), collapse = ", "),
			 # if (length(missing_g) > 10) " ...")
	  # }
	  # X <- genoDat[idx, , drop = FALSE]

	  # # If a kernel is provided, ignore KMethod inside kernel builders
	  # KMethod2 <- if (!is.null(KG)) NULL else KMethod

	  # # Helper: safe pick column if present
	  # .pick <- function(D, nm_try, fallback = NA_character_) {
		# for (nm in nm_try) if (nm %in% names(D)) return(D[[nm]])
		# return(rep(fallback, nrow(D)))
	  # }

	# ne <- length(unique(Y$env))

    # if (ne > 1){
    # # --- Build kernels ---
    # MM  <- get_kinship_kernels(
      # Y, X, K_G = KG, K_E = KE, intercept.random = FALSE,
      # model = "MM", method = KMethod2, dimension_KE = NULL,
      # bandwidth = 1, quantil = 0.5, reaction = Reaction
    # )
    # MDs <- get_kinship_kernels(
      # Y, X, K_G = KG, K_E = KE, intercept.random = FALSE,
      # model = "MDs", method = KMethod2, dimension_KE = NULL,
      # bandwidth = 1, quantil = 0.5, reaction = Reaction
    # )
    # MDe <- get_kinship_kernels(
      # Y, X, K_G = KG, K_E = KE, intercept.random = FALSE,
      # model = "MDe", method = KMethod2, dimension_KE = NULL,
      # bandwidth = 1, quantil = 0.5, reaction = Reaction
    # )

    # # --- Fixed effects & NE aligned to design ---
    # # model.matrix(~0+env) creates columns in the order of levels(DT_2B$env)
    
	# lev_env <- levels(DT_2_msk$env)
    # print(colnames(DT_2_msk))
	# print(paste("fixMEMOd",fixedMEMod))
	# fixed   <- model.matrix(as.formula(paste("~ 0 + ",fixedMEMod,sep="")), DT_2_msk)
    # NE_tab  <- table(DT_2_msk$env)
    # NE      <- as.integer(NE_tab[lev_env])  # aligned to design
	
	# addCol <- factVarMod
	# uniqid <- "uniqID"
 
    # # --- Fit models ---
    # fit_MM  <- fit_kernel_models(y = y, env = env, gid = gid,uniqID=uniqid, Data = DT_2_msk, random = MM,  fixed = fixed, engine="BGGE",addCol= addCol,verbose=TRUE,iterations = b_iter, burnin = b_burnin, thining = b_thin, tol = b_tol, R2 = b_R2,digits= b_digits)
    # fit_MDs <- fit_kernel_models(y = y, env = env, gid = gid,uniqID=uniqid, Data = DT_2_msk, random = MDs, fixed = fixed, engine="BGGE",addCol= addCol,verbose=TRUE,iterations = b_iter, burnin = b_burnin, thining = b_thin, tol = b_tol, R2 = b_R2,digits= b_digits)
    # fit_MDe <- fit_kernel_models(y = y, env = env, gid = gid,uniqID=uniqid, Data = DT_2_msk, random = MDe, fixed = fixed, engine="BGGE",addCol= addCol,verbose=TRUE,iterations = b_iter, burnin = b_burnin, thining = b_thin, tol = b_tol, R2 = b_R2,digits= b_digits)
       

    # # Optional rounding for integer trait
    # if (identical(trait, "Maturity.rating")) {
      # fit_MM$yHat   <- round(fit_MM$yHat, 0)
      # fit_MDs$yHat  <- round(fit_MDs$yHat, 0)
      # fit_MDe$yHat  <- round(fit_MDe$yHat, 0)
    # }

   
    # # --- Correlations ---

    # DT_Out <- fit_MM$dat 	
    # Test_Idx <- which(DT_Out$isTest == 1)

	# # DT_Out_factrIndices2 <- which(as.character(DT_Out[,"addCol"]) %in% factrLev)
    # obs_factr <- DT_Out[Test_Idx, "Obs"]
	
	# # --- Predictions on test rows ---
    # pred_MM_factr  <- fit_MM$yHat[Test_Idx]
    # pred_MDs_factr <- fit_MDs$yHat[Test_Idx]
    # pred_MDe_factr <- fit_MDe$yHat[Test_Idx]

	# # --- Variance components ---
    # varMM_LOT_CV  <- fit_MM$VarComp
    # varMDs_LOT_CV <- fit_MDs$VarComp
    # varMDe_LOT_CV <- fit_MDe$VarComp

    # # --- Assemble outputs (consistent column names) ---
   
    # fit_MM_df  <- data.frame(
	                         # UniqID = DT_Out[Test_Idx, "uniqID"],
							 # Strain = DT_Out[Test_Idx, "gid"],
                             # Env    = DT_Out[Test_Idx, "env"],
                             # Obs    = obs_factr,
                             # Pred   = pred_MM_factr,  
							 # row.names = NULL)

    # fit_MM_df[[factrVar]] <- DT_Out[Test_Idx, "addCol"]							 
	
  							 
	# fit_MDs_df <- data.frame(
							# UniqID = DT_Out[Test_Idx, "uniqID"],
							# Strain = DT_Out[Test_Idx, "gid"],
							# Env    = DT_Out[Test_Idx, "env"],
							# Obs    = obs_factr,
							# Pred   = pred_MDs_factr,
							# row.names = NULL
				  # )
					
	# fit_MDs_df[[factrVar]] <- DT_Out[Test_Idx, "addCol"]
							 
							 
    # fit_MDe_df <- data.frame(
							 # UniqID = DT_Out[Test_Idx, "uniqID"],
							 # Strain = DT_Out[Test_Idx, "gid"],
                             # Env    = DT_Out[Test_Idx, "env"],
                             # Obs    = obs_factr,
                             # Pred   = pred_MDe_factr, row.names = NULL)
							 
    # fit_MDe_df[[factrVar]] <- DT_Out[Test_Idx, "addCol"]

   # if(sampRepNo ==1){
      # fit_MM_df_Out <- fit_MM_df
	  # fit_MDs_df_Out <- fit_MDs_df
	  # fit_MDe_df_Out <- fit_MDe_df
	  
   # }else if(sampRepNo>1){
      # fit_MM_df_Out <- rbind.data.frame(fit_MM_df_Out,fit_MM_df)
	  # fit_MDs_df_Out <- rbind.data.frame(fit_MDs_df_Out,fit_MDs_df)
	  # fit_MDe_df_Out <- rbind.data.frame(fit_MDe_df_Out,fit_MDe_df)
   # }

  # } else {
  
    # # --- Single environment branch ---
    # SM <- get_kinship_kernels(Y, X, K_G= KG, K_E=NULL, intercept.random = FALSE,
      # model = "SM", method = KMethod2, dimension_KE = NULL, bandwidth = 1, quantil = 0.5, reaction = Reaction)
   
    # fixed <- model.matrix(~ 1, DT_2)

    # fit_SM <- fit_kernel_models(y = y, env = env, gid = gid,uniqID=uniqid, data = DT_2, random = SM, fixed = fixed,engine="BGGE",addCol= addCol,verbose=TRUE,iterations = b_iter, burnin = b_burnin, thining = b_thin, tol = b_tol, R2 = b_R2,digits= b_digits)

    # if (identical(trait, "Maturity.rating")) {
      # fit_SM$yHat <- round(fit_SM$yHat, 0)
    # }
	
	# DT_Out <- fit_SM$dat 	
	
	# Test_Idx <- which(as.character(DT_Out[,"addCol"]) %in% factrLev)
    # obs_factr <- DT_Out[Test_Idx, "Obs"]

    # pred_SM_factr    <- fit_SM$yHat[Test_Idx]
    # obs_factr        <- DT_Out[Test_Idx, "Obs"]
    # corSM_LOT_CV   <- cor(pred_SM_factr, obs_factr, use = "pairwise.complete.obs")
    # varSM_LOT_CV   <- fit_SM$VarComp


    					
	# fit_SM_df  <- data.frame(Strain = DT_Out[Test_Idx, "gid"],
                             # Env    = DT_Out[Test_Idx, "env"],
                             # Obs    = obs_factr,
                             # Pred   = pred_SM_factr,  
							 # row.names = NULL)

    # fit_SM_df[[factrVar]] <- DT_Out[Test_Idx, "addCol"]	

    # if(sampRepNo ==1){
      # fit_SM_df_Out <- fit_SM_df
    # }else{ 
 	  # fit_SM_df_Out <- rbind.data.frame(fit_SM_df_Out,fit_SM_df)
    # }
  # }
 # }
  
  # if(ne >1){
  
     # corMM_LOT_CV  <- cor(fit_MM_df_Out$Pred,fit_MM_df_Out$Obs, use = "pairwise.complete.obs")
     # corMDs_LOT_CV <- cor(fit_MDs_df_Out$Pred,fit_MDs_df_Out$Obs, use = "pairwise.complete.obs")
	 # corMDe_LOT_CV <- cor(fit_MDe_df_Out$Pred,fit_MDe_df_Out$Obs, use = "pairwise.complete.obs")
   	   
     # cor_LOT_CV_List  <- list(MM = corMM_LOT_CV, MDs = corMDs_LOT_CV, MDe = corMDe_LOT_CV)
     # var_LOT_CV_List  <- list(MM = varMM_LOT_CV, MDs = varMDs_LOT_CV, MDe = varMDe_LOT_CV)
     # fit_Out_LOT_CV_List <- list(MM = fit_MM_df_Out, MDs = fit_MDs_df_Out, MDe = fit_MDe_df_Out)
  # }else if(ne==1){
  
    # cor_LOT_CV_List     <- list(SM = corSM_LOT_CV_Out)
    # var_LOT_CV_List     <- list(SM = varSM_LOT_CV_Out)
    # fit_Out_LOT_CV_List <- list(SM = fit_SM_df_Out)
  # }
 # for(rep in seq_len(nSampleReps)){
	
	 # set.seed(base_seed + rep)
     # k <- n_factrs
	 # fact_lev <- unq_factrs
     
	 # # factrVar
     # # per-fold results

     # DT_list   <- vector("list", k)
     # tr_list   <- vector("list", k)
     # tst_list  <- vector("list", k)

     # factr_mask <- DT_2_ord[[fact_col]] %in% maskFactrLev
     # factrIndices <- which(factr_mask) # same rows in 2B; we only NA-out the value col 

  	 # nMask <- round(length(factrIndices)*maskProp,digits=0)
	 # maskfactrIndices <- sample(factrIndices,nMask,replace=FALSE)
	
	
	# ###		
	 # test_rows <- maskfactrIndices
	 # train_rows <- setdiff(seq_len(N), test_rows)
     
	 # DT_f <- DT_2_ord
     # DT_f[[y_col]][test_rows] <- NA


     # DT_masked_rep[[rep]] <- DT_f
     # train_idx_rep[[rep]] <- train_rows
     # test_idx_rep [[rep]] <- test_rows
  
   # }
###############


####

fitMEModels_KFoldCV_V5 <- function(DT,genoDat,strainGeno,KG=NULL,KE=NULL,tstVar,tst,K,NRep,KMethod,Reaction=FALSE,trait){ 

### Creating kernel models with get_kernel
  if(ne>1){
      system.time({
        MM = get_kinship_kernels_v3(Y,X,K_G= KG, K_E = KE,intercept.random=FALSE,model="MM",method=KMethod,dimension_KE=NULL,bandwidth = 1,quantil = 0.5,reaction=Reaction)
      })
      
      system.time({
        MDs = get_kinship_kernels_v3(Y,X,K_G = KG,K_E = KE,intercept.random=FALSE,model="MDs",method=KMethod,dimension_KE=NULL,bandwidth = 1,quantil = 0.5,reaction=Reaction)
      })
      
      ### Fit heterogeneous variance using BGGE    
      system.time({
       MDe <- get_kinship_kernels_v3(Y,X,K_G = KG,K_E= KE,intercept.random=FALSE,model="MDe",method=KMethod,dimension_KE=NULL,bandwidth = 1,quantil = 0.5,reaction=Reaction)
        
      })
      
      fixed=model.matrix(~0+env,DT_2B)
      
      system.time({
        fit_MM=kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MM, fixed=fixed)
      })
      
      
      system.time({
        fit_MDs=kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=MDs, fixed=fixed)
      })
      
      ###
      
      y_MDe <- DT_2B[,"value"]
      NE <- table(DT_2B$env)
      system.time({
        fit_MDe <- BGGE(y_MDe,K=MDe,XF=fixed,ne=NE)
      })
      
      digits <- 3
      VarComp = Vcomp.BGGE(model = fit_MDe, env = Y$env, 
                           gid = Y$gid, digits = digits)
      
      
      fit_MDe_Out = list(yHat = fit_MDe$yHat, varE = fit_MDe$varE, random = fit_MDe$K, 
                            BGGE = fit_MDe, VarComp = VarComp)
							
	
       
	  if(trait=="Maturity.rating"){
	     fit_MM$yHat <- round(fit_MM$yHat,digits=0)
		 fit_MDs$yHat <- round(fit_MDs$yHat,digits=0)
		 fit_MDe_Out$yHat <- round(fit_MDe_Out$yHat,digits=0)
      }
	
 ####   
     
      
      varMM_LOT_CV <- fit_MM$VarComp
      varMDs_LOT_CV <- fit_MDs$VarComp
      varMDe_LOT_CV <- fit_MDe_Out$VarComp
      
      pred_MM_Tst <- fit_MM$yHat[tstIndices2]
	  pred_MDs_Tst <- fit_MDs$yHat[tstIndices2]
	  pred_MDe_Tst <- fit_MDe$yHat[tstIndices2]
	  
	  corMM_LOT_CV <- cor(pred_MM_Tst[rmInd],DT_2A[rmInd,"value"])
      corMDs_LOT_CV <- cor(pred_MDs_Tst[rmInd],DT_2A[rmInd,"value"])
      corMDe_LOT_CV <- cor(pred_MDe_Tst[rmInd],DT_2A[rmInd,"value"])
	  
	
      fit_MM_Out <- cbind.data.frame(DT_2A_Tst[rmInd,"gid"],DT_2A_Tst[rmInd,"env"],DT_2A_Tst[rmInd,"Test"],DT_2A_Tst[rmInd,"LocTest"],DT_2A_Tst[rmInd,"value"],pred_MM_Tst[rmInd])
      fit_MDs_Out <- cbind.data.frame(DT_2A_Tst[rmInd,"gid"],DT_2A_Tst[rmInd,"env"],DT_2A_Tst[rmInd,"Test"],DT_2A_Tst[rmInd,"LocTest"],DT_2A_Tst[rmInd,"value"],pred_MDs_Tst[rmInd])
      fit_MDe_Out <- cbind.data.frame(DT_2A_Tst[rmInd,"gid"],DT_2A_Tst[rmInd,"env"],DT_2A_Tst[rmInd,"Test"],DT_2A_Tst[rmInd,"LocTest"],DT_2A_Tst[rmInd,"value"],pred_MDe_Tst[rmInd])
   
      colnames(fit_MM_Out) <- c("Strain","Loc","Test","LocTest","Obs","Pred")
      colnames(fit_MDs_Out) <- c("Strain","Loc","Test","LocTest","Obs","Pred")
      colnames(fit_MDe_Out) <- c("Strain","Loc","Test","LocTest","Obs","Pred")
	  
	 }else if(ne==1){ 
	    K_E <- NULL
		Reaction <- NULL
	   
	   system.time({
        SM = get_geno_kernel_v2(Y,X,KG,KE,intercept.random=FALSE,model="SM",method=KMethod,dimension_KE=NULL,reaction=Reaction)
       })
	  
	   fixed=model.matrix(~1,DT_2B)
	
	   system.time({
			fit_SM=kernel_model(y=y, env=env, gid=gid, data=DT_2B, random=SM, fixed=fixed)
	   })
	   
	   if(trait=="Maturity.rating"){
	     fit_SM$yHat <- round(fit_SM$yHat,digits=0)
       }
	   
	   
	   varSM_LOT_CV <- fit_SM$VarComp
	   pred_SM_Tst <- fit_SM$yHat[tstIndices2]
	   corSM_LOT_CV <- cor(pred_SM_Tst,DT_2A[rmInd,"value"])
	   
	   fit_SM_Out <- cbind.data.frame(DT_2A_Tst[rmInd,"gid"],DT_2A_Tst[rmInd,"env"],DT_2A_Tst[rmInd,"Test"],DT_2A_Tst[rmInd,"Location"],DT_2A_Tst[rmInd,"value"],pred_SM_Tst[rmInd])        
	   colnames(fit_SM_Out) <- c("Strain","Loc","Test","Location","Obs","Pred")
  
	}
   
  if(ne>1){
		cor_LOT_CV_List[[nfold]] <- list(corMM_LOT_CV,corMDs_LOT_CV,corMDe_LOT_CV)
		var_LOT_CV_List[[nfold]] <- list(varMM_LOT_CV,varMDs_LOT_CV,varMDe_LOT_CV)
		fit_Out_LOT_CV_List[[nfold]] <- list(fit_MM_Out,fit_MDs_Out,fit_MDe_Out)
  }else if(ne==1){
		cor_LOT_CV_List[[nfold]] <- corSM_LOT_CV
		var_LOT_CV_List[[nfold]] <- varSM_LOT_CV
		fit_Out_LOT_CV_List[[nfold]] <- fit_SM_Out
  }
  
  
  }
  
   
####   
   
fit_DTfold_V0 <- function(DT_fold, KG, KE, method, fitEnvModels, genoDat, trait) {
    Y   <- DT_fold[, c("env","gid","value")]
    y   <- "value"; gid <- "gid"; env <- "env"
    ne  <- length(unique(Y$env))
    X   <- if (!is.null(rownames(genoDat))) genoDat[rownames(genoDat) %in% Y$gid, , drop = FALSE] else genoDat

    fitModels <- list(); raw_store <- list()

    if (!fitEnvModels && is.null(KE) && !is.null(KG) && is.null(method)) {
      if (ne > 1) {
        MM  <- get_kernel(K_G = KG, y = y, gid = gid, env = env, data = DT_fold, model = "MM")
        MDs <- get_kernel(K_G = KG, y = y, gid = gid, env = env, data = DT_fold, model = "MDs")
        fixed <- model.matrix(~0 + env, DT_fold)
        fit_MM  <- kernel_model(y = y, env = env, gid = gid, data = DT_fold, random = MM,  fixed = fixed)
        fit_MDs <- kernel_model(y = y, env = env, gid = gid, data = DT_fold, random = MDs, fixed = fixed)
        y_MDe <- DT_fold[["value"]]; NE <- table(DT_fold$env)
        MDe  <- get_kernel_MDe(Y, KG, KE, intercept.random = FALSE, dimension_KE = NULL)
        fit_MDe <- BGGE::BGGE(y_MDe, K = MDe, XF = fixed, ne = NE)
        VC_MDe  <- Vcomp.BGGE(model = fit_MDe, env = Y$env, gid = Y$gid, digits = 3)

        fitModels$MM  <- list(yHat = fit_MM$yHat,   VarComp = fit_MM$VarComp)
        fitModels$MDs <- list(yHat = fit_MDs$yHat,  VarComp = fit_MDs$VarComp)
        fitModels$MDe <- list(yHat = fit_MDe$yHat,  VarComp = VC_MDe)

        if (store_full_fits) raw_store <- list(MM = fit_MM, MDs = fit_MDs, MDe = fit_MDe)

      } else {
        SM    <- get_kernel(K_G = KG, y = y, gid = gid, env = env, data = DT_fold, model = "SM")
        fixed <- model.matrix(~1, DT_fold)
        fit_SM <- kernel_model(y = y, env = env, gid = gid, data = DT_fold, random = SM, fixed = fixed)
        fitModels$SM <- list(yHat = fit_SM$yHat, VarComp = fit_SM$VarComp)
        if (store_full_fits) raw_store <- list(SM = fit_SM)
      }

    } else if (!fitEnvModels && is.null(KE) && is.null(KG) && !is.null(method)){
      stopifnot(method %in% c("GB","GK"))
      if (ne > 1) {
	  print("FoldIn")
        MMg  <- get_geno_kernel(Y, X, KG, KE, intercept.random = FALSE, model = "MM",  method = method, dimension_KE = NULL)
        MDsg <- get_geno_kernel(Y, X, KG, KE, intercept.random = FALSE, model = "MDs", method = method, dimension_KE = NULL)
        MDeg <- get_geno_kernel(Y, X, KG, KE, intercept.random = FALSE, model = "MDe", method = method, dimension_KE = NULL)
        fixed <- model.matrix(~0 + env, DT_fold)
        fit_MM  <- kernel_model(y = y, env = env, gid = gid, data = DT_fold, random = MMg,  fixed = fixed)
        fit_MDs <- kernel_model(y = y, env = env, gid = gid, data = DT_fold, random = MDsg, fixed = fixed)
        y_MDe <- DT_fold[["value"]]; NE <- table(DT_fold$env)
        fit_MDe <- BGGE::BGGE(y_MDe, K = MDeg, XF = fixed, ne = NE)
        VC_MDe  <- Vcomp.BGGE(model = fit_MDe, env = Y$env, gid = Y$gid, digits = 3)

        fitModels$MM  <- list(yHat = fit_MM$yHat,   VarComp = fit_MM$VarComp)
        fitModels$MDs <- list(yHat = fit_MDs$yHat,  VarComp = fit_MDs$VarComp)
        fitModels$MDe <- list(yHat = fit_MDe$yHat,  VarComp = VC_MDe)

        if (store_full_fits) raw_store <- list(MM = fit_MM, MDs = fit_MDs, MDe = fit_MDe)

      } else {
        SMg   <- get_geno_kernel(Y, X, KG, KE, intercept.random = FALSE, model = "SM", method = method, dimension_KE = NULL)
        fixed <- model.matrix(~1, DT_fold)
        fit_SM <- kernel_model(y = y, env = env, gid = gid, data = DT_fold, random = SMg, fixed = fixed)
        fitModels$SM <- list(yHat = fit_SM$yHat, VarComp = fit_SM$VarComp)
        if (store_full_fits) raw_store <- list(SM = fit_SM)
      }

    } else if (fitEnvModels && !is.null(KE) && !is.null(KG) && is.null(method)) {
      if (ne > 1) {
	  EMM  <- get_kernel(K_G = KG, K_E = KE, y = y, gid = gid, env = env, data = DT_fold, model = "EMM",  ne = nrow(KE))
      EMDs <- get_kernel(K_G = KG, K_E = KE, y = y, gid = gid, env = env, data = DT_fold, model = "EMDs")
      EMDe <- get_kernel_MDe(Y, KG, KE, intercept.random = FALSE, dimension_KE = NULL)
      fixed <- if (ne > 1) model.matrix(~0 + env, DT_fold) else model.matrix(~1, DT_fold)
      fit_EMM  <- kernel_model(y = y, env = env, gid = gid, data = DT_fold, random = EMM,  fixed = fixed)
      fit_EMDs <- kernel_model(y = y, env = env, gid = gid, data = DT_fold, random = EMDs, fixed = fixed)
      yM <- DT_fold[["value"]]; NE <- table(DT_fold$env)
      fit_EMDe <- BGGE::BGGE(yM, K = EMDe, XF = fixed, ne = NE)
      VC_EMDe  <- Vcomp.BGGE(model = fit_EMDe, env = Y$env, gid = Y$gid, digits = 3)

      fitModels$MM  <- list(yHat = fit_EMM$yHat,   VarComp = fit_EMM$VarComp)
      fitModels$MDs <- list(yHat = fit_EMDs$yHat,  VarComp = fit_EMDs$VarComp)
      fitModels$MDe <- list(yHat = fit_EMDe$yHat,  VarComp = VC_EMDe)

      if (store_full_fits) raw_store <- list(MM = fit_EMM, MDs = fit_EMDs, MDe = fit_EMDe)
     } else {
        SMg   <- get_geno_kernel(Y, X, KG, KE, intercept.random = FALSE, model = "SM", method = method, dimension_KE = NULL)
        fixed <- model.matrix(~1, DT_fold)
        fit_SM <- kernel_model(y = y, env = env, gid = gid, data = DT_fold, random = SMg, fixed = fixed)
        fitModels$SM <- list(yHat = fit_SM$yHat, VarComp = fit_SM$VarComp)
        if (store_full_fits) raw_store <- list(SM = fit_SM)
     }
	}else if (fitEnvModels && !is.null(KE) && is.null(KG) && !is.null(method)) {
    stopifnot(method %in% c("GB","GK"))
	
	if (ne > 1) {
	 
	  EMM  <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MM",method="GK",dimension_KE=NULL)
      EMDs <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDs",method="GK",dimension_KE=NULL)
      EMDe <- get_geno_kernel(Y,X,KG,KE,intercept.random=FALSE,model="MDe",method="GK",dimension_KE=NULL)
      
	  fixed <- if (ne > 1) model.matrix(~0 + env, DT_fold) else model.matrix(~1, DT_fold)
      fit_EMM  <- kernel_model(y = y, env = env, gid = gid, data = DT_fold, random = EMM,  fixed = fixed)
      fit_EMDs <- kernel_model(y = y, env = env, gid = gid, data = DT_fold, random = EMDs, fixed = fixed)
      
	  yM <- DT_fold[["value"]]; NE <- table(DT_fold$env)
      fit_EMDe <- BGGE::BGGE(yM, K = EMDe, XF = fixed, ne = NE)
      VC_EMDe  <- Vcomp.BGGE(model = fit_EMDe, env = Y$env, gid = Y$gid, digits = 3)

      fitModels$MM  <- list(yHat = fit_EMM$yHat,   VarComp = fit_EMM$VarComp)
      fitModels$MDs <- list(yHat = fit_EMDs$yHat,  VarComp = fit_EMDs$VarComp)
      fitModels$MDe <- list(yHat = fit_EMDe$yHat,  VarComp = VC_EMDe)

      if (store_full_fits) raw_store <- list(MM = fit_EMM, MDs = fit_EMDs, MDe = fit_EMDe)
    } else {
        SMg   <- get_geno_kernel(Y, X, KG, KE, intercept.random = FALSE, model = "SM", method = method, dimension_KE = NULL)
        fixed <- model.matrix(~1, DT_fold)
        fit_SM <- kernel_model(y = y, env = env, gid = gid, data = DT_fold, random = SMg, fixed = fixed)
        fitModels$SM <- list(yHat = fit_SM$yHat, VarComp = fit_SM$VarComp)
        if (store_full_fits) raw_store <- list(SM = fit_SM)
    }
	}

    # Optional rounding for ordinal trait
    if (identical(trait, "Maturity.rating")) {
      for (m in names(fitModels)) fitModels[[m]]$yHat <- round(fitModels[[m]]$yHat)
    }
   list(models = fitModels, raw = if (store_full_fits) raw_store else NULL)
 }



