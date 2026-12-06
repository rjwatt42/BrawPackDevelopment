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
zvals<-function(n=5001,limit=10) 
  return(seq(-1,1,length.out=n)*limit)
# sampling distribution for one sample - uniform prior
zSamplingDist<-function(zs,n) {
  return(dnorm(zvals(),zs,1/sqrt(n-3)))
}
# pdf for world population effect sizes
zWorldDens<-function(world,z) {
  switch(world$PDF,
         "Exp"=  return(exp(-abs(z)/world$PDFk)*world$PDFk)
  )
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
# effect of number of studies

zk<-atanh(0.3)
setDesign(50)
nsamples<-10^seq(1,5)
sigOnly<-FALSE
setEvidence(sigOnly = sigOnly)

precision=0.001
nreps=10
if (!exists('mlen_pb'))
  mlen<-mlen_pb<-c()
for (m in 1:nreps) {
  mlerow<-nsamples*0
  for (n in 1:length(nsamples)) {
    setWorld(TRUE,"Exp","z",zk,pRplus=1)
    multiple<-doMultiple(nsamples[n],NULL)
    
    zs<-atanh(multiple$result$rIV)
    world<-multiple$result$hypothesis$effect$world
    design<-multiple$result$design
    zcrit<-wn2z(0.5,design$sN)
    
    # a fancy bit of code to zoom in on the MLE
    lk<-k<-c()
    k_use<-seq(0.1,0.9,length.out=11)
    lk_use<-k_use*0
    while ((max(k_use)-min(k_use))>precision) {
      for (i in 1:length(k_use)) {
        world$PDFk<-k_use[i]
        world$pRplus<-1
        zdens<-zWorldSamplingDist(world,design$sN)
        if (sigOnly) {
          g<-sum(zdens)
          zdens[abs(zvals())<zcrit]<-0
          zdens<-zdens/sum(zdens)*g
        }
        lk_use[i]<-sum(log(approx(zvals(),zdens,zs)$y),na.rm=TRUE)
      }
      k<-c(k,k_use)
      lk<-c(lk,lk_use)
      use<-which.max(lk_use)
      use1<-max(1,use-2)
      use2<-min(length(k_use),use+2)
      k_use<-seq(k_use[use1],k_use[use2],length.out=11)
    }
    
    use<-order(k)
    k<-k[use]
    lk<-lk[use]
    mlerow[n]<-k[which.max(lk)]
  }
  print(round(mlerow*1000)/1000)
  if (sigOnly) {
    mlen_pb<-rbind(mlen_pb,mlerow)
  } else {
    mlen<-rbind(mlen,mlerow)
  }
}

ksem<-kmn<-nsamples*0
if (sigOnly) {
  kmn<-colMeans(mlen_pb)
  for (i in 1:ncol(mlen_pb)) ksem[i]<-sd(mle_pb[,i])
} else {
  kmn<-colMeans(mlen)
  for (i in 1:ncol(mlen)) ksem[i]<-sd(mlen[,i])
}

g<-startPlot(xlabel="n[studies]",xticks=makeTicks(1:5,10^(1:5)), xlim=c(0.5,5.5),
             ylabel='k',ylim=c(0.15,0.45),yticks="auto")
g<-addG(g,dataLine(data.frame(x=log10(nsamples),y=rep(zk,length(nsamples))),colour="red",linewidth=2))
g<-addG(g,dataErrorBar(data.frame(x=log10(nsamples),ymin=kmn-ksem,ymax=kmn+ksem)))
g<-addG(g,dataPath(data.frame(x=log10(nsamples),y=kmn)))
g<-addG(g,dataPoint(data.frame(x=log10(nsamples),y=kmn)))
showHTML(g)

save(list=c("mlen","mlen_pb"),file="mlen.RDS")

############################
# effect of target k

zks<-seq(0.1,0.7,length.out=7)
setWorld(TRUE,"Exp","z",zk,pRplus=1)
setDesign(50)
nsamples<-1000
sigOnly<-FALSE
setEvidence(sigOnly = sigOnly)

precision=0.001
nreps=90
if (!exists('mlek_pb'))
  mlek<-mlek_pb<-c()
for (m in 1:nreps) {
  mlerow<-zks*0
  for (n in 1:length(zks)) {
    setWorld(TRUE,"Exp","z",zks[n],pRplus=1)
    multiple<-doMultiple(nsamples,NULL)
    
    zs<-atanh(multiple$result$rIV)
    world<-multiple$result$hypothesis$effect$world
    design<-multiple$result$design
    zcrit<-wn2z(0.5,design$sN)
    
    # a fancy bit of code to zoom in on the MLE
    lk<-k<-c()
    k_use<-seq(0.01,0.9,length.out=11)
    lk_use<-k_use*0
    while ((max(k_use)-min(k_use))>precision) {
      for (i in 1:length(k_use)) {
        world$PDF<-"Exp"
        world$PDFk<-k_use[i]
        world$pRplus<-1
        zdens<-zWorldSamplingDist(world,design$sN)
        if (sigOnly) {
          g<-sum(zdens)
          zdens[abs(zvals())<zcrit]<-0
          zdens<-zdens/sum(zdens)*g
        }
        lk_use[i]<-sum(log(approx(zvals(),zdens,zs)$y),na.rm=TRUE)
      }
      k<-c(k,k_use)
      lk<-c(lk,lk_use)
      use<-which.max(lk_use)
      use1<-max(1,use-2)
      use2<-min(length(k_use),use+2)
      k_use<-seq(k_use[use1],k_use[use2],length.out=11)
    }

    use<-order(k)
    k<-k[use]
    lk<-lk[use]
    mlerow[n]<-k[which.max(lk)]
  }
  print(round(mlerow*1000)/1000)
  if (sigOnly) {
    mlek_pb<-rbind(mlek_pb,mlerow)
  } else {
    mlek<-rbind(mlek,mlerow)
  }
}

ksem<-kmn<-zks*0
if (sigOnly) {
  kmn<-colMeans(mlek_pb)
  ksem<-kmn*0
  for (i in 1:ncol(mlek_pb)) ksem[i]<-sd(mlek_pb[,i])
} else {
  kmn<-colMeans(mlek)
  for (i in 1:ncol(mlek)) ksem[i]<-sd(mlek[,i])
}

g<-startPlot(xlabel="k[actual]", xlim=c(0,0.8), xticks="auto", 
             ylabel='k[est]', ylim=c(0,0.8), yticks="auto")
g<-addG(g,dataLine(data.frame(x=zks,y=zks),colour="red",linewidth=2))
g<-addG(g,dataErrorBar(data.frame(x=zks,ymin=kmn-ksem,ymax=kmn+ksem)))
g<-addG(g,dataPath(data.frame(x=zks,y=kmn)))
g<-addG(g,dataPoint(data.frame(x=zks,y=kmn)))
showHTML(g)

save(list=c("mlek","mlek_pb"),file="mlek.RDS")

############################
