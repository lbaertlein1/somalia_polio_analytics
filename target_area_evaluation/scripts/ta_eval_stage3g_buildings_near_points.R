source("scripts/ta_eval_helpers.R")
g <- load_vb(pieces=FALSE)$g; set.seed(1); g <- g[sample(nrow(g),600),c("x","y")]; gc()
l <- st_layers(TA_FOOTPRINTS); t0 <- Sys.time(); n <- rep(NA,600)
for(i in 1:600){ p <- st_sfc(st_point(c(g$x[i],g$y[i])),crs=TA_UTM)
 q <- st_as_text(st_transform(st_as_sfc(st_bbox(st_buffer(p,15))),l$crs[[1]])[[1]])
 f <- st_read(TA_FOOTPRINTS,layer=l$name[1],wkt_filter=q,quiet=TRUE)
 n[i] <- if(nrow(f)) sum(as.numeric(st_distance(st_transform(st_geometry(f),TA_UTM),p))<=10) else 0
 if(i==20) cat("20 took",format(Sys.time()-t0),"\n")
 if(as.numeric(difftime(Sys.time(),t0,units="secs"))>90) break }
n <- n[!is.na(n)]; cat("n",length(n),"median",median(n),"\n"); print(round(100*prop.table(table(pmin(n,6))),1)); cat("2+:",mean(n>=2)," 3+:",mean(n>=3),"\n")
