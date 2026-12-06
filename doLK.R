##########################
# basic init code 

devtools::install_github('rjwatt42/BrawPackDevelopment')
# we use this package for
# making samples from worlds
# displaying likelihood functions and sampling distributions also from worlds

svgBox(height=350,aspect=1.5,fontScale=1.2,margin=10)
setBrawEnv("graphicsType","HTML")
setEvidence(shortHand = TRUE)
setBrawEnv("RZ","z")

##########################
#  main functions

# range of zvals for normal use
zvals<-function(n=1001,limit=2) 
  return(seq(-1,1,length.out=n)*limit)
# sampling distribution for one sample - uniform prior
zSamplingDist<-function(zs,n) {
  return(dnorm(zvals(),zs,1/sqrt(n-3)))
}
# pdf for world population effect sizes
zWorldDens<-function(world,z) {
  return(exp(-abs(z)/world$PDFk)*world$PDFk)
}
# sampling distribution for one sample with exponential prior
# method=1 needs some more work
# method=2 is longhand convolution and worls fine
zWorldSamplingDist<-function(world,n,method=2) {
  if (method==1) {
  sigma<-1/sqrt(n-3)
  lambda<-1/world$PDFk
  dens1<-lambda/2*exp(lambda/2*(lambda*sigma^2-2*abs(zvals())))*erfc((lambda*sigma^2-abs(zvals()))/sqrt(2)/sigma)
  dens2<-lambda/2*exp(lambda/2*(lambda*sigma^2+2*abs(zvals())))*erfc((lambda*sigma^2+abs(zvals()))/sqrt(2)/sigma)
  return((dens1+rev(dens1))/2)
  }
  
  zwvals<-seq(-1,1,length.out=1001)*10
  zpdens<-zWorldDens(world,zwvals)
  dens<-0
  for (i in 1:length(zwvals)) {
    dens<-dens+zSamplingDist(zwvals[i],n)*zpdens[i]
  }
  
  return(dens/sum(dens*diff(zvals()[1:2])))
}

############################
# show 4 sampling distributions for different values of k

setWorld(TRUE,"Exp","z",pRplus=1)
setDesign(50) # sample size

result<-doSingle()
result$rpIV<-0.35
result$rIV<-0.45
result$pIV<-rn2p(result$rIV,braw.def$design$sN)

showHTML(showInference(result,showType="rp",orientation="horz"))

setBrawEnv("constantArea",TRUE)
zk_use<-seq(0.1,1,length.out=4)
for (i in 1:length(zk_use)) {
  result$hypothesis$effect$world$PDFk<-zk_use[i]
  showHTML(showInference(result,showType="rs",orientation="horz"))
}
setBrawEnv("constantArea",FALSE)

#################################
# basic MLE of k
# for one sample or 100 (or whatever)

nsamples<-1 # or 1

if (nsamples==1) {
  zs<-0.45
} else {
  zk<-atanh(0.3)
  setWorld(TRUE,"Exp","z",zk)
  multiple<-doMultiple(nsamples,NULL)
  zs<-atanh(multiple$result$rIV)
}
setDesign(50)

kVals<-seq(0.1,0.9,length.out=101)
lk<-kVals*0
  for (i in 1:length(kVals)) {
    world$PDFk<-kVals[i]
    world$pRplus<-1
    zdens<-zWorldSamplingDist(world,design$sN)
    lk[i]<-sum(log(approx(zvals(),zdens,zs)$y),na.rm=TRUE)
  }

use<-order(kVals)
kVals<-kVals[use]
lk<-lk[use]
mle<-kVals[which.max(lk)]
  showHTML(dataGraph(data.frame(x=kVals,y=lk),
                     title=paste0("MLE = ",format(mle,digits=4)
                                  # ,"  |",format(zk,digits=4),"|"
                                  ),
                     xlabel="k",ylabel='log likelihood',fill=NA))


  
#################################
# density plot of zs vs zp by simulation
# only run if you really must

svgBox(height=350,aspect=1.5,fontScale=1.2,margin=10)
setBrawEnv("graphicsType","HTML")
doShortHand()

zk<-atanh(0.3)
setWorld(TRUE,"Exp","z",zk,pRplus=1)

results<-doMultiple(1000000)

zs<-atanh(results$result$rIV)
zp<-atanh(results$result$rpIV)

maxz<-1
use<-(abs(zs)<maxz) & (abs(zp)<maxz)
zs<-zs[use]
zp<-zp[use]

nbins<-49
ybreaks<-xbreaks<-seq(-1,1.001,length.out=nbins+1)

z<-matrix(0,nbins,nbins)
for (ix in 1:nbins)
  for (iy in 1:nbins) {
    z[iy,ix]<-sum( (zs>=xbreaks[ix] & zs<xbreaks[ix+1]) &
                     (zp>=ybreaks[iy] & zp<ybreaks[iy+1])  )
  }
zmax<-rep(0,nbins)
for (ix in 1:nbins) {
  zmax[ix]<-ybreaks[which.max(z[,ix])]
}
y<-x<-(xbreaks[1:nbins]+xbreaks[2:(nbins+1)])/2
g<-startPlot(c(-1,1),c(-1,1),
             xlabel="z[s]",xticks=seq(-1,1,0.25),
             ylabel="z[p]",yticks=seq(-1,1,0.25))
g<-addG(g,dataContour(list(x=x,y=y,z=z),
                      fill="red",linewidth=0.1)
        )
g<-addG(g,dataLine(data.frame(x=x,y=zmax),colour="red",linewidth=0.3))
g<-addG(g,dataLine(data.frame(x=c(-1,1),y=c(-1,1))))
showHTML(g)

use<-abs(zs-0.35)<0.05
hist(zp[use],51)

###############################
# same thing by formula

n<-50
zk<-0.3
nbins<-501
zs<-zp<-seq(-1,1,length.out=nbins)
z<-matrix(0,length(zs),length(zp))

# get the sampling distribution for each population
# multiplied by the pdf for that population
for (iy in 1:length(zp)) {
  z[iy,]<-exp(-(zs-zp[iy])^2*(n-3)/2)*exp(-abs(zp[iy]/zk))
}

zmax<-rep(0,nbins)
for (ix in 1:nbins) {
  zmax[ix]<-zp[which.max(z[,ix])]
}

g<-startPlot(c(-1,1),c(-1,1),
             xlabel="z[s]",xticks=seq(-1,1,0.25),
             ylabel="z[p]",yticks=seq(-1,1,0.25))
g<-addG(g,dataContour(list(x=zs,y=zp,z=z),
                      fill="red",linewidth=0.1)
)

g<-addG(g,dataLine(data.frame(x=zs,y=zmax),colour="red",linewidth=0.5))
g<-addG(g,dataLine(data.frame(x=c(-1,1),y=c(-1,1))))
showHTML(g)
