
#-------------------------------------------------------------------------------
# Nome do Script: Seleção de grupos usando mvpart]
# Descrição: Identificação de grupos florísticos desde uma matriz de prescencias
# e variaveis ambientales de cada plot
# Autora: Dra. Maribel Colmenares
# Data de criação: 20/2/2023
# Última modificação: 04/09/2024
# Versão do R: 
# Pacotes necessários: mvpart, vegan
#-------------------------------------------------------------------------------

library(mvpart)
library(vegan)

sp <- read.table("spp448.txt", header=T,sep="\t",row.names = 1)
env <- read.table("env.txt", header=T,sep="\t",row.names = 1)
spe.hel  <- decostand(sp, "hellinger")
##env <- decostand(env, "standardize")



doubs.mrt <- mvpart(as.matrix(spe.hel) ~ ., data = env,
                    xv = "pick", # interactively select best tree
                    xval = nrow(spe.hel), # number of cross-validations
                    xvmult = 100, # number of multiple cross-validations
                    which = 4, # plot both node labels
                    legend = FALSE, margin = 0.01, cp = 0)

# Select the solution we want
doubs.mrt1 <- mvpart(as.matrix(spe.hel) ~ ., data = env,
                    xv = "1se", # select smallest tree within 1 se
                    xval = nrow(spe.hel), # number of cross-validations
                    xvmult = 100, # number of multiple cross-validations
                    which = 4, # plot both node labels
                    legend = FALSE, margin = 0.01, cp = 0)
# selec2 gruposs
doubs.mrt2 <-mvpart(as.matrix(spe.hel) ~ ., data = env,
       xv = "none", # no cross-validation
       size = 2, # set tree size
       which = 4,
       legend = FALSE, margin = 0.01, cp = 0, prn = FALSE)

rpart.pca2<-rpart.pca(doubs.mrt2)

doubs.mrt2.where<-doubs.mrt2$where


write.csv(doubs.mrt2.where, file = "grupo2.where.csv")

# 
######4 grupos 
doubs.mrt4<-mvpart(as.matrix(spe.hel) ~ ., data = env,
                   xv = "none", # no cross-validation
                   size = 4, # set tree size
                   which = 4,
                   legend = FALSE, margin = 0.01, cp = 0, prn = FALSE)


rpart.pca4<-rpart.pca(doubs.mrt4)

doubs.mrt4.where<-doubs.mrt4$where


write.csv(doubs.mrt4.where, file = "grupo4.where.csv")




######Definitivo todas las variables 6 GRUPOS#####
doubs.mrt6<-mvpart(as.matrix(spe.hel) ~ ., data = env,
       xv = "none", # no cross-validation
       size = 6, # set tree size
       which = 4,
       legend = FALSE, margin = 0.01, cp = 0, prn = FALSE)

doubs.mrt6$cptable


summary(doubs.mrt6)

rpart.pca6<-rpart.pca(doubs.mrt6)

doubs.mrt6.where<-doubs.mrt6$where


write.csv(doubs.mrt6.where, file = "grupo6.where.csv")

#######Especies indicadoras
library(labdsv)

# Calculate indicator values (indval) for each species
doubs.mrt.indval6 <- indval(spe.hel, doubs.mrt6$where)

# Extract the significant indicator species (and which node
# they represent)
indval6 <-doubs.mrt.indval6$maxcls[which(doubs.mrt.indval6$pval <= 0.05)]
write.csv(indval6, file = "indival6.csv")

# Extract their indicator values
indval6Indicatorvalues <- doubs.mrt.indval6$indcls[which(doubs.mrt.indval6$pval <= 0.05)]

write.csv(indval6Indicatorvalues, file = "indval6Indicatorvalues.csv")
summary (doubs.mrt.indval6$maxcls)



#######Especies indicadoras para 4 grupos
library(labdsv)

# Calculate indicator values (indval) for each species
doubs.mrt.indval4 <- indval(spe.hel, doubs.mrt4$where)

# Extract the significant indicator species (and which node
# they represent)
indval4 <-doubs.mrt.indval4$maxcls[which(doubs.mrt.indval4$pval <= 0.05)]
write.csv(indval4, file = "indival4.csv")

# Extract their indicator values
indval4Indicatorvalues <- doubs.mrt.indval4$indcls[which(doubs.mrt.indval4$pval <= 0.05)]

write.csv(indval4Indicatorvalues, file = "indval4Indicatorvalues.csv")
summary (doubs.mrt.indval4$maxcls)


####SOLO CON SUELO######
sp <- read.table("spp448.txt", header=T,sep="\t",row.names = 1)
env_soil<- read.table("env448.txt", header=T,sep="\t",row.names = 1)
spe.hel  <- decostand(sp, "hellinger")
env.hel  <- decostand(env_soil, "hellinger")
###env <- decostand(env, "standardize")


# interactively select best tree

doubs.mrt.soil <- mvpart(as.matrix(spe.hel) ~ ., data = env_soil,
                    xv = "pick", # interactively select best tree
                    xval = nrow(spe.hel), # number of cross-validations
                    xvmult = 100, # number of multiple cross-validations
                    which = 4, # plot both node labels
                    legend = FALSE, margin = 0.01, cp = 0)

# Select the solution we want
doubs.mrt.soil1 <- mvpart(as.matrix(spe.hel) ~ ., data = env_soil,
                     xv = "1se", # select smallest tree within 1 se
                     xval = nrow(spe.hel), # number of cross-validations
                     xvmult = 100, # number of multiple cross-validations
                     which = 4, # plot both node labels
                     legend = FALSE, margin = 0.01, cp = 0)

rpart.pca.soil1<-rpart.pca(doubs.mrt.soil1)#no sale con dos grupos

doubs.mrt.soil1.where<-doubs.mrt.soil1$where

write.csv(doubs.mrt.soil1.where, file = "soil2grupos.where.csv")

# Trying fewer groups
doubs.mrt.soil6<-mvpart(as.matrix(spe.hel) ~ ., data = env_soil,
                   xv = "none", # no cross-validation
                   size = 6, # set tree size
                   which = 4,
                   legend = FALSE, margin = 0.01, cp = 0, prn = FALSE)



summary(doubs.mrt.soil6)

rpart.pca.soil<-rpart.pca(doubs.mrt.soil6)
rpart.pca(doubs.mrt.soil6,wgt.ave=TRUE,interact=FALSE)

doubs.mrt.soil6$frame
rpart.pca.soil.where<-doubs.mrt.soil6$where

write.csv(rpart.pca.soil.where, file = "soil.where.csv")

library(labdsv)

# Calculate indicator values (indval) for each species
doubs.mrt.indval.soil6 <- indval(spe.hel, doubs.mrt.soil6$where)

# Extract the significant indicator species (and which node
# they represent)
indval.soil6 <-doubs.mrt.soil6$maxcls[which(doubs.mrt.soil6$pval <= 0.05)]
write.csv(indval.soil6, file = "indval.soil6.csv")

# Extract their indicator values
indval.soil6.Indicatorvalues <- doubs.mrt.indval.soil6$indcls[which(doubs.mrt.indval.soil6$pval <= 0.05)]

write.csv(indval.soil6.Indicatorvalues, file = "indval.soil6.Indicatorvalues.csv")

############CLIMA#############


spe.hel <- read.table("spp449.txt", header=T,sep="\t",row.names = 1)
env_clima <- read.table("env449Clima.txt", header=T,sep="\t",row.names = 1)


# Select the solution we want 2 GRUPOS
doubs.mrt.clima1 <- mvpart(as.matrix(spe.hel) ~ ., data = env_clima,
                          xv = "1se", # select smallest tree within 1 se
                          xval = nrow(spe.hel), # number of cross-validations
                          xvmult = 100, # number of multiple cross-validations
                          which = 4, # plot both node labels
                          legend = FALSE, margin = 0.01, cp = 0)


clima2grupos.where<-doubs.mrt.clima1$where

write.csv(clima2grupos.where, file = "clima2grupos.where.csv")


# Trying 10 groups
doubs.mrt.clima10 <-mvpart(as.matrix(spe.hel) ~ ., data = env_clima,
                          xv = "none", # no cross-validation
                          size = 10, # set tree size
                          which = 4,
                          legend = FALSE, margin = 0.01, cp = 0, prn = FALSE)

# Trying fewer groups6 GRUPOS
doubs.mrt.clima6<-mvpart(as.matrix(spe.hel) ~ ., data = env_clima,
                        xv = "none", # no cross-validation
                        size = 6, # set tree size
                        which = 4,
                        legend = FALSE, margin = 0.01, cp = 0, prn = FALSE)


rpart.pca.soil<-rpart.pca(doubs.mrt.clima6)


doubs.mrt.clima6$where
clima6grupos.where<-doubs.mrt.clima6$where

write.csv(clima6grupos.where, file = "clima6grupos.where.csv")

#######Especies indicadoras
library(labdsv)

# Calculate indicator values (indval) for each species
doubs.mrt.indvalclima6 <- indval(spe.hel, doubs.mrt.clima6$where)

# Extract the significant indicator species (and which node
# they represent)
indvalclima6 <-doubs.mrt.indvalclima6$maxcls[which(doubs.mrt.indvalclima6$pval <= 0.05)]
write.csv(indvalclima6, file = "indivalclima6.csv")

# Extract their indicator values
indval6Indicatorvaluesclima6 <- doubs.mrt.indvalclima6$indcls[which(doubs.mrt.indvalclima6$pval <= 0.05)]

write.csv(indval6Indicatorvaluesclima6, file = "indval6Indicatorvaluesclima6.csv")
