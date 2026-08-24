#This script aims at creating animations of UV dynamics in Germany

#Load necessary packages
{
  library(ggplot2)
  library(gganimate)
  
  #Monthly average
  library(dplyr)
  library(lubridate)
  
  #Load arial font into R
  library(showtext)
  font_add(family = "arial", regular = file.path('Fonts', 'arial.ttf'))
  showtext_auto()
  
}

#Declare necessary functions
{
  #Create a data frame, containing sample IDs,
    #Date, lon and lat,
    #and corresponding raw data paths
  seqYearlyDates <- function(timeRange,
                             coorInfo,
                             rawDataPath) {
    
    #Year sequence of the input time range
    yearSeq <- seq(from = min(as.numeric(format(timeRange, '%Y'))),
                   ,to = max(as.numeric(format(timeRange, '%Y'))), by = 1)
    
    #List for yearly separated dates and file path
    tempList <- vector(mode = 'list', length = length(yearSeq))
    tempListPath <- vector(mode = 'list', length = length(yearSeq))
    
    #Loop to fill in the list
    for (loopI in 1:length(tempList)) {
     
      if (loopI == 1) {
        
        tempList[[loopI]] <- seq(timeRange[1], as.Date(paste(yearSeq[loopI], '-12-31',
                                                             sep = '',
                                                             collapse = NULL)),
                                 by = 'days')
        
      }else if (loopI == length(tempList)) {
        
        tempList[[loopI]] <- seq(as.Date(paste(yearSeq[loopI], '-01-01',
                                               sep = '',
                                               collapse = NULL)), 
                                 timeRange[2],
                                 by = 'days')
        
      }else {
        
        tempList[[loopI]] <- seq(as.Date(paste(yearSeq[loopI], '-01-01',
                                               sep = '',
                                               collapse = NULL)), 
                                 as.Date(paste(yearSeq[loopI], '-12-31',
                                               sep = '',
                                               collapse = NULL)),
                                 by = 'days')
        
      }
      
      tempListPath[[loopI]] <- rep(rawDataPath[loopI], length( tempList[[loopI]]))
       
    }
    
    #Data frame containing information on UVB to be extracted
    tempDF <- data.frame(id = as.character(seq(1, length(unlist(tempList)), by = 1)),
                         date = as.Date(unlist(tempList)),
                         lon = coorInfo[2],
                         lat = coorInfo[1],
                         path = unlist(tempListPath)
                         )
    
    return(tempDF)
  }
  
}

#Daily vitamin D-effective UV-B from ESA (without cloud correction)
{
  #Read Dortmund station data
  rawDortmund <- read.table(file.path('RawData',
                                      'ESAUVB',
                                      "uv_msr_Dortmund_Germany.dat"), header = FALSE,
                            col.names = c('date',
                                          'UVIEF',
                                          'UVIEFerr',
                                          'UVDEF',
                                          'UVDEFerr',
                                          'UVDEC',
                                          'UVDECerr',
                                          'UVDVF',
                                          'UVDVFerr',
                                          'UVDVC',
                                          'UVDVCerr',
                                          'UVDDF',
                                          'UVDDFerr',
                                          'UVDDC',
                                          'UVDDCerr',
                                          'CMF',
                                          'ozone')
                            )
  
  #Set time range
  timeRange <- as.Date(c('2000-03-01', '2019-06-01'))
  
  #Extract the corresponding time period records
  uvbDortmund <- rawDortmund[, c(1,8,9)]
  uvbDortmund[uvbDortmund == -1] <- NA
  uvbDortmund[, 1] <- as.Date(as.character(uvbDortmund[, 1]), format = '%Y%m%d')
  uvbDortmund <- uvbDortmund[uvbDortmund[, 1] >= timeRange[1] &
                               uvbDortmund[, 1] <= timeRange[2],]
  
  monthly_summary <- uvbDortmund %>%
    mutate(date = floor_date(date, "month")) %>%
    group_by(date) %>%
    summarize(UVDVF = mean(UVDVF, na.rm = TRUE))
}

#Animation plot
{
  #Build the static line plot using ggplot2
  static_plot <- ggplot(monthly_summary, aes(x = date, y = UVDVF)) +
    geom_line(color = "blue", size = 1) +
    geom_point(color = "red", size = 2) +
    theme_minimal() +
    labs(title = "Dortmund, Germany", x = "Date", y = "Cloud-free vitamin-D UV dose [kJ/m2]" ) +
    geom_text(
      aes(
        x = as.Date('2019-06-01'),
        y = 9,
        label = date
      ),
      hjust = 1, vjust = 1,         
      size = 8, family = "arial"
    ) +
    theme_classic() + 
    theme(plot.title = element_text(size = 24, family = 'arial'),
          axis.title.y = element_text(size = 20, family = 'arial'),
          axis.text.y = element_text(size = 16, family = 'arial'),
          axis.title.x = element_text(size = 20, family = 'arial'),
          axis.text.x = element_text(size = 16, family = 'arial'),
          panel.border = element_rect(colour = "black", fill=NA, linewidth=1),
          plot.subtitle = element_text(size = 20, family = 'arial'),
          legend.position = 'none'
    )
  
  # 4. Render and view the animation
  animated_plot <- static_plot + 
    transition_reveal(date)
  
  #Size adjustion
  rendered_plot <- animate(
    animated_plot, 
    width = 1920,      
    height = 1080,       
    renderer = gifski_renderer(),
    nframes = nrow(monthly_summary)
  )
  
  
  # 5. Save the animation as a GIF file
  anim_save(file.path('Output', "UVDVF_Dym.gif"), animation = rendered_plot)
}