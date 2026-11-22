!

!                      COMMON block CPLOTB.INC

!     YX(n)       - values of data to be plotted (1 < n <6000)
!     BUFPOS(i,j) -  i = 1,2    j = 1,NVAR
!                   Start(i=1) and end(i=2) position of each variable
!                   in YX data array.
!                   (When bar chart, j is order number of bar within
!                   the cluster, i is the start and end of position
!                   for the value of the first and last cluster.)
!     FRPOS       - first free position in YX array to store values.

!                     COMMON block CPLOT.INC

!                         specs for variables
!     NVAR      - number of variables
!                 (For bar charts, number of clusters)
!     YMIN(j)   - j = 1,NVAR, minimum value for each variable
!     YMAX(j)   - j = 1,NVAR, maximum value for each variable
!     WHICH(j)  - which axis for each variable (j = 1,NVAR)
!                         1 - left y-axis
!                         2 - right y-axis
!                         3 - auxiliary
!                         4 - x-axis
!     LBV(i,j)  - label for j-th variable (or jth cluster if a
!                 bar chart), j = 1,NVAR, i = 1,20
!     TRANSF(j) - transformation type for each variable (j = 1,NVAR)
!                   0 = none
!                   1 = arithmetic (no transformation)
!                   2 = logarithmic
!                   3 = Normal distribution

!                          specs for curves
!     NCRV      - number of curves (or bars per cluster if bar chart)
!     WCHVR(i,k)- which variable for each curve, k = 1, NCRV
!                       i=1 - y-axis variable (left or right)
!                       i=2 - x-axis variable
!                       i=3 - variable for symbol size
!     CTYPE(k)  - type of curve  (k = 1,NCRV)
!                 1 = uniform time step with lines or symbols
!                     (main plot)
!                 2 = uniform time-step with bars (main plot)
!                 3 = uniform time-step with lines or symbols
!                     (auxiliary plot on top)
!                 4 = uniform time-step with bars (auxiliary plot)
!                 5 = non-uniform (date-tagged) time-series
!                 6 = x-y plot
!                 7 = X-Y plot with symbol sized on a third variable
!                 8 = bar chart
!     LBC(i,k)  - label for k-th curve (or kth bar in a cluster),
!                 k = 1,NCRV, i = 1,20
!     DTYPE(k)  - data type for time-series (k = 1,NCRV)
!                  1- mean or sum over time-step (plot as steps)
!                  2- instantaneous or point data (connects points)
!     TSTEP(k)  - time step for each curve in TUNITS units
!                 or 5760 for annual.
!     TUNITS(k) - time units for each curve (2=min,4=day,5=mo,6=yr)
!     SYMBL(k)  - for each curve, code for symbol type (k=1,NCRV)
!                      SYMBOL           GKS CODE
!                     --------          --------
!                       NONE               0
!                          .               1
!                          +               2
!                          *               3
!                          O               4
!                          X               5
!     SYMSIZ(k) - height of symbol for each curve in world coordinates
!                 (k=1,NCRV)
!     LNTYP(k)  - code for line type for each curve, (k=1,NCRV)
!                      SYMBOL           GKS CODE
!                     --------          --------
!                       NONE               0
!                      SOLID               1
!                       DASH               2
!                       DOT                3
!                    DOT-DASH              4
!     PATTRN(k) - code for pattern for each curve or each bar of a
!                 cluster (k = 1,NCRV)
!                 (note: only used for time-series plots or bar charts)
!                      SYMBOL           GKS CODE
!                     --------          --------
!                       NONE               0
!                      HOLLOW              1    (plots as a histogram)
!                      SOLID               2
!                      HORIZ               3
!                       VERT               4
!                    DIAGONAL              5
!     COLOR(k)  - code for color for each curve, (k=1,NCRV)
!                      SYMBOL           GKS CODE
!                     --------          --------
!                     background           0
!                       B/W                1
!                        RED               2
!                       GREEN              3
!                        BLUE              4
!                       CYAN               5
!                     MAGENTA              6
!                      YELLOW              7

!                             specs on axes
!     PLMX(1)   - maximum value for Y-axis.
!     PLMN(1)   - minimum value for Y-axis.
!     PLMN(2)   - maximum value for Y-axis on right side
!     PLMN(2)   - minimum value for Y-axis on right side
!     PLMX(3)   - maximum value for auxiliary axis
!     PLMN(3)   - minimum value for auxiliary axis
!     PLMN(4)   - maximum value for X-axis
!     PLMN(4)   - minimum value for X-axis
!     TICS(i)   - number of tics on axes (default = 10 for main axes,
!                 = 2 for auxiliary axis)
!                      i = 1 for Y-axis on left
!                      i = 2 for Y-axis on right
!                      i = 3 for auxiliary axis
!                      i = 4 for X-axis
!     XTYPE     - type of X-axis
!                 0 = time
!                 1 = arithmetic
!                 2 = logarithmic
!                 3 = probability percent (normal dist) 99 - 1
!                 4 = recurrence interval (normal dist)1 - 100
!                 5 = probability fraction (normal dist) .99 - .01
!                 6 = probability percent (normal dist) 1 - 99
!                 7 = recurrence interval (normal dist) 100 - 1
!                 8 = probability fraction (normal dist) 0.01 - .99
!                 9 = bar chart (side-by-side clusters)
!                 10 = bar chart (stacked clusters)
!     YTYPE(i)  - type of Y-axis         (i=1 for left axis)
!                                        (i=2 for right axis)
!                 0 = none  (applies only to right axis,
!                           left axis must be non-zero)
!                 1 = arithmetic
!                 2 = logarithmetic
!     YLABL(80) - label for the left y-axis
!     YXLABL(80)- label for right y-axis
!     XLABL(80) - label for x-axis (when not time)
!     YALABL(80)- label for auxiliary plot on top
!     SDATIM(6) - starting year, month, day, hour, min of current plot
!     EDATIM(6) - ending year, month, day, hour, min of current plot

!                                specs on layout
!     LBCOLR    - color for axes and labels (0-black, 1-white)
!     YLEN      - length of y-axis (inches) of both main and
!                 auxiliary axis plus small space between them.
!     XLEN      - length of x-axis (inches)
!     ALEN      - auxiliary plot axis length
!     YPAGE     - vertical page size in inches.
!     XPAGE     - horizontal page size in inches.
!     XPHYS     - physical origin in inches in horizontal
!     YPHYS     - physical origin in inches in vertical
!     SIZEL     - height of lettering (inches)
!     TITL(240) - title for the plot.
!     XWINLC(i) - location of upper left and lower right corners of the
!                 X-window for a plot as fractions of the size of the
!                  monitor.
!                 (needed only for screen output on systems under X11)
!                 Distance is measured from the upper left corner.
!                  i=1 fraction of horizontal distance for upper left
!                      corner
!                  i=2 fraction of vertical distance for upper left
!                      corner
!                  i=3 fraction of horizontal distance for lower right
!                      corner
!                  i=4 fraction of vertical distance for lower right
!                      corner
!     LOCLGD(i) - x,y = location of legend as fraction of XLEN and YLEN
!                 from origin. (values between 0.0 and 1.0), (i=1,2)
!                 -2.0 = no legend
!                 -1.0 = legend in upper left corner (default location)

!     BVALFG(i) - bad value flag for
!                 bottom(i=1),top(i=2),left(i=3),right(i=4)
!                   1 - clip, plot at point going off scale
!                   2 - skip, leave blank
!                   3 - plot arrow pointing off scale, don't connect
!                       lines
!                   4 - ignore, connect good points
!     BLNKIT(i) - min(i=1)-max(i=2) on y-axis and min(i=3)-max(i=4)
!                 on x-axis for box for no plotting (as fraction of
!                 XLEN and YLEN)
!     CTXT(i)   - text to be placed on the plot (max 120 characters)
!     NCHR      - number of characters to use (up to 120)
!     CPR       - characters per line
!     FYT       - fraction (0.0-1.0) of YLEN for upper left corner
!                 of text
!     FXT       - fraction (0.0-1.0) of XLEN for upper left corner
!                 of text
!     DEVCOD    - device code, GKS system dependent number for the four
!                 device categories, DEVTYP, from TERM.DAT
!     DEVTYP    - output device category
!                 1- screen,   2- printer(impact and laser),
!                 3- plotter,  4- meta file
!     FE        - Fortran unit number for GKS error file
