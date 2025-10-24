#Template
library(tidyverse)   
library(readxl)

tbl<-read.csv('NAME.csv',header=TRUE)                     #read comma delimited file
tbl<-read_excel('NAME.xlsx', sheet = "Sheet1", skip=0)            #read excel file 
tbl<-read.delim('NAME.txt', header=TRUE, sep = ",")       #read text file; if TAB delimited sep="\t"


themebox <- function(base_family = "sans", ...){
  theme_bw(base_family = base_family, ...) +
    theme( plot.title = element_text(size = 18,  face = "bold", hjust=0.5),
           #plot.background = element_rect(fill = '#D6D5C9')  #area not in the plot
           #panel.border = element_line(),
           panel.background = element_rect(fill="gray95", colour = "black"),
           panel.grid.major = element_line(size=0.95, linetype = 'solid',colour = "white"),
           panel.grid.minor = element_line(size=0.6, linetype = 'solid',colour = "white"),
           axis.ticks.length = unit(.15, "cm"), #spacing of axis text to plot panel; negative value closer to panel
           axis.ticks = element_line(colour = 'black',size=.60),
           axis.title = element_text(face="bold", size=18),
           axis.text.x=element_text(margin=unit(c(0.3,0.3,0.3,0.3), "cm"),colour="black", size = 12),
           axis.text.y=element_text(margin=unit(c(0.3,0.3,0.3,0.3), "cm"),colour="black", size = 18),
           axis.line = element_line(size=0.5, colour = "black"),
           #axis.ticks.x = element_blank(),
           legend.position="bottom",
           legend.box = "horizontal",
           #legend.background = element_blank(),
           #legend.margin=margin(0,0,0,0),
           #legend.title=element_blank()
           legend.box.margin=margin(-15,-10,-1,-10),
           legend.title=element_text(size=9),
           plot.margin = margin(0.25, 1, 0.01, 0.1, "cm") #(top,right,bottom,left),
           #aspect.ratio = .2,
           
    )
}

#ggplot(data=Houston, aes(Month, Pct))+
  #geom_raster(aes(fill = CBD), interpolate = F, hjust = 0.5, vjust = 0.5, stat = "identity") +
  # geom_contour(aes(z = PassByDeficit,color = ..level..))
  #geom_point(data = Houston, aes(Month, Pct), colour = 'white') +
  #  scale_x_datetime( limits = c(as.POSIXct("2000-01-01"),as.POSIXct("2000-12-31")))+
  #scale_x_continuous(expand =c(0,0), breaks=c(1,50,100,150,200,250,300,350))+
  #scale_y_reverse(expand = c(0, 0)) +
  #scale_fill_gradientn(colours = matlab.like2(7))+
  # labs(title=POI.SWEET[i],
  #     caption="(Lehigh River)") + 
  #subtitle="", tags="A", caption="()" 
  #xlab("Day of Year")+
  #ylab("Year")+
  #theme()

ggplot(data=Houston, aes(Month, Pct, color=Lease))+
  #geom_raster(aes(fill = CBD), interpolate = F, hjust = 0.5, vjust = 0.5, stat = "identity") +
  # geom_contour(aes(z = PassByDeficit,color = ..level..))
  geom_point() +
  #  scale_x_datetime( limits = c(as.POSIXct("2000-01-01"),as.POSIXct("2000-12-31")))+
  #scale_x_continuous(expand =c(0,0), breaks=c(1,50,100,150,200,250,300,350))+
  #scale_y_reverse(expand = c(0, 0)) +
  #scale_fill_gradientn(colours = matlab.like2(7))+
  # labs(title=POI.SWEET[i],
  #     caption="(Lehigh River)") + 
  #subtitle="", tags="A", caption="()" 
  xlab("Day of Year")+
  ylab("Year")+
  theme()



stat_smooth(mapping=aes(x = Year_Month, y = Pct, fill='Discharge')
            ggtitle(paste0("USGS ",Dashboard$site_no[i], " ",Dashboard$river_name[i], " AT ", Dashboard$site_name[i]))+
              themebox()+
              labs(color=paste0("(",mean(data_long$count_nu,na.rm=TRUE)," years)"))+
              scale_fill_manual("",values=c("#171A21"))+
              scale_linetype_manual(values=c("solid"))+
              scale_shape_manual(values = c(17, 17, 17, 17))+
              scale_color_manual(labels=c("P10","P25","P50","P75"),
                                 values=c("#FA2121","#FCD600","#01A558","#00AFEA"))+  ##FBB02D orange
              guides(fill = guide_legend(order = 1),
                     colour = guide_legend(title.position = "right"))
            print(All)