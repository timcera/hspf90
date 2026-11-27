!

SUBROUTINE gplbcv(Index, Clab)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   CHARACTER(20), INTENT(IN) :: Clab
   !
   ! Local variable declarations
   !
   INTEGER :: l20
   EXTERNAL cvarar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts a curve label in the CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - order number of curve
   !     CLAB   - curve label

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l20 = 20
   CALL cvarar(l20, Clab, l20, LBc(1, Index))

END SUBROUTINE gplbcv


SUBROUTINE gglbcv(Index, Clab)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   CHARACTER(20), INTENT(OUT) :: Clab
   !
   ! Local variable declarations
   !
   INTEGER :: l20
   EXTERNAL carvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets a curve label from the CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - order number of curve
   !     CLAB   - curve label

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l20 = 20
   CALL carvar(l20, LBc(1, Index), l20, Clab)

END SUBROUTINE gglbcv


SUBROUTINE gpctyp(Index, Numvar, Ctyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numvar
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(IN), DIMENSION(Numvar) :: Ctyp
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts values defining curve types in the CPLTV
   !     common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - starting position in CTYPE array where input values
   !              are to be stored
   !     NUMVAR - number of values to store in CTYPE array
   !     CTYP   - array defining type of curve
   !              1 - uniform time step with lines or symbols (main plot)
   !              2 - uniform time-step with bars (main plot)
   !              3 - uniform time-step with lines or symbols
   !                  (auxiliary plot on top)
   !              4 - uniform time-step with bars (auxiliary plot on top)
   !              5 - non-uniform (date-tagged) time-series
   !              6 - x-y plot
   !              7 - x-y plot with symbol sized on a third variable

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL copyi(Numvar, Ctyp, CType(Index))

END SUBROUTINE gpctyp


SUBROUTINE ggctyp(Index, Numvar, Ctyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numvar
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(OUT), DIMENSION(Numvar) :: Ctyp
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets values defining curve types from the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in CTYPE array of first value to be retrieved
   !     NUMVAR - number of values to retrieve from CTYPE array
   !     CTYP   - array defining type of curve
   !              1 - uniform time step with lines or symbols (main plot)
   !              2 - uniform time-step with bars (main plot)
   !              3 - uniform time-step with lines or symbols
   !                  (auxiliary plot on top)
   !              4 - uniform time-step with bars (auxiliary plot on top)
   !              5 - non-uniform (date-tagged) time-series
   !              6 - x-y plot
   !              7 - x-y plot with symbol sized on a third variable

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL copyi(Numvar, CType(Index), Ctyp)

END SUBROUTINE ggctyp


SUBROUTINE gpdtyp(Index, Numvar, Dtyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numvar
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(IN), DIMENSION(Numvar) :: Dtyp
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the data type for time-series curves in
   !     the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - starting position in DTYPE array where input values
   !              are to be stored
   !     NUMVAR - number of values to store in DTYPE array
   !     DTYP   - array defining data types for time-series curves
   !              1 - mean or sum over time step
   !              2 - instantaneous or point data

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL copyi(Numvar, Dtyp, DType(Index))

END SUBROUTINE gpdtyp


SUBROUTINE ggdtyp(Index, Numvar, Dtyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numvar
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(OUT), DIMENSION(Numvar) :: Dtyp
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the data type for time-series curves from
   !     the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in DTYPE array of first value to be retrieved
   !     NUMVAR - number of values to retrieve from DTYPE array
   !     DTYP   - array defining data types for time-series curves
   !              1 - mean or sum over time step
   !              2 - instantaneous or point data

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL copyi(Numvar, DType(Index), Dtyp)

END SUBROUTINE ggdtyp


SUBROUTINE gptmsu(Numvar, Index, Timstp, Timunt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numvar
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(IN), DIMENSION(Numvar) :: Timstp
   INTEGER, INTENT(IN), DIMENSION(Numvar) :: Timunt
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts values for curve time steps and time units
   !     in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - starting position in TSTEP and TUNITS arrays where
   !              input values are to be stored
   !     NUMVAR - number of values to store in YMIN and YMAX arrays
   !     TIMSTP - time step for each curve in TIMUNT units, or 5760 for annual
   !     TIMUNT - time units for each curve (2=min, 4=day, 5=mo, 6=yr)

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL copyi(Numvar, Timstp, TStep(Index))
   CALL copyi(Numvar, Timunt, TUnits(Index))

END SUBROUTINE gptmsu


SUBROUTINE ggtmsu(Numvar, Index, Timstp, Timunt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numvar
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(OUT), DIMENSION(Numvar) :: Timstp
   INTEGER, INTENT(OUT), DIMENSION(Numvar) :: Timunt
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets values for curve time steps and time units
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in TSTEP and TUNITS arrays of first value
   !              to be retrieved
   !     NUMVAR - number of values to retrieve from YMIN and YMAX arrays
   !     TIMSTP - time step for each curve in TIMUNT units, or 5760 for annual
   !     TIMUNT - time units for each curve (2=min, 4=day, 5=mo, 6=yr)

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL copyi(Numvar, TStep(Index), Timstp)
   CALL copyi(Numvar, TUnits(Index), Timunt)

END SUBROUTINE ggtmsu


SUBROUTINE gpedat(Edate)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(6) :: Edate
   !
   ! Local variable declarations
   !
   INTEGER :: l6
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the the ending date of the current plot
   !     in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     EDATE  - ending year, month, day, hour, minute of current plot

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l6 = 6
   CALL copyi(l6, Edate, EDatim)

END SUBROUTINE gpedat


SUBROUTINE ggedat(Edate)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT), DIMENSION(6) :: Edate
   !
   ! Local variable declarations
   !
   INTEGER :: l6
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the ending date of the current plot
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     EDATE  - ending year, month, day, hour, minute of current plot

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l6 = 6
   CALL copyi(l6, EDatim, Edate)

END SUBROUTINE ggedat


SUBROUTINE gpsdat(Sdate)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(6) :: Sdate
   !
   ! Local variable declarations
   !
   INTEGER :: l6
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the starting date of the current plot in the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SDATE  - starting year, month, day, hour, minute of current plot

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l6 = 6
   CALL copyi(l6, Sdate, SDatim)

END SUBROUTINE gpsdat


SUBROUTINE ggsdat(Sdate)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT), DIMENSION(6) :: Sdate
   !
   ! Local variable declarations
   !
   INTEGER :: l6
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the starting date for the current plot
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SDATE  - starting year, month, day, hour, minute of current plot

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l6 = 6
   CALL copyi(l6, SDatim, Sdate)

END SUBROUTINE ggsdat


SUBROUTINE gpsymb(Index, Symbol)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(IN) :: Symbol
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the code for the curve symbol in the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in SYMBL array of value to be modified
   !     SYMBOL - code for symbol type for curve
   !              GKS CODE        SYMBOL
   !              --------        ------
   !                  0            NONE
   !                  1              .
   !                  2              +
   !                  3              *
   !                  4              O
   !                  5              X

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   SYmbl(Index) = Symbol

END SUBROUTINE gpsymb


SUBROUTINE ggsymb(Index, Symbol)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(OUT) :: Symbol
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the code for the curve symbol
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in SYMBL array of value to be modified
   !     SYMBOL - code for symbol type for curve
   !              GKS CODE        SYMBOL
   !              --------        ------
   !                  0            NONE
   !                  1              .
   !                  2              +
   !                  3              *
   !                  4              O
   !                  5              X

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Symbol = SYmbl(Index)

END SUBROUTINE ggsymb


SUBROUTINE gplnty(Index, Lntype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(IN) :: Lntype
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the code for the curve line type in the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in LNTYP array of value to be modified
   !     LNTYPE - code for line type for curve
   !              GKS CODE        LNTYPE
   !              --------        ------
   !                  0            NONE
   !                  1            SOLID
   !                  2            DASH
   !                  3             DOT
   !                  4           DOT-DASH

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   LNtyp(Index) = Lntype

END SUBROUTINE gplnty


SUBROUTINE gglnty(Index, Lntype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(OUT) :: Lntype
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current code for the curve line type
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in LNTYP array of value to be modified
   !     LNTYPE - code for line type for curve
   !              GKS CODE        LNTYPE
   !              --------        ------
   !                  0            NONE
   !                  1            SOLID
   !                  2            DASH
   !                  3             DOT
   !                  4           DOT-DASH

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Lntype = LNtyp(Index)

END SUBROUTINE gglnty


SUBROUTINE gppatn(Index, Pttern)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(IN) :: Pttern
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the code for the curve shading pattern in the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in PATTRN array of value to be modified
   !     PTTERN - code for pattern type for curve
   !              (note:  only used for time-series plots)
   !              GKS CODE        PATTERN
   !              --------        -------
   !                  0            NONE
   !                  1           HOLLOW  (plots as a histogram)
   !                  2            SOLID
   !                  3            HORIZ
   !                  4            VERT
   !                  5           DIAGONAL

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   PAttrn(Index) = Pttern

END SUBROUTINE gppatn


SUBROUTINE ggpatn(Index, Pttern)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(OUT) :: Pttern
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current code for the curve shading
   !     pattern from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in PATTRN array of value to be modified
   !     PTTERN - code for pattern type for curve
   !              (note:  only used for time-series plots)
   !              GKS CODE        PATTERN
   !              --------        -------
   !                  0            NONE
   !                  1           HOLLOW  (plots as a histogram)
   !                  2            SOLID
   !                  3            HORIZ
   !                  4            VERT
   !                  5           DIAGONAL

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Pttern = PAttrn(Index)

END SUBROUTINE ggpatn


SUBROUTINE gpcolr(Index, Colr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(IN) :: Colr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the code for curve color in the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in COLOR array of value to be modified
   !     COLR   - code for color for curve
   !              GKS CODE        COLOR
   !              --------        -----
   !                  0         background
   !                  1            B/W
   !                  2            RED
   !                  3           GREEN
   !                  4            BLUE
   !                  5            CYAN
   !                  6          MAGENTA
   !                  7           YELLOW

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   COlor(Index) = Colr

END SUBROUTINE gpcolr


SUBROUTINE ggcolr(Index, Colr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(OUT) :: Colr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current code for curve color
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in COLOR array of value to be modified
   !     COLR   - code for color for curve
   !              GKS CODE        COLOR
   !              --------        -----
   !                  0         background
   !                  1            B/W
   !                  2            RED
   !                  3           GREEN
   !                  4            BLUE
   !                  5            CYAN
   !                  6          MAGENTA
   !                  7           YELLOW

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Colr = COlor(Index)

END SUBROUTINE ggcolr


SUBROUTINE gpwctm(Curve, Yvar)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Curve
   INTEGER, INTENT(IN) :: Yvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the in the CPLTV common block indicating
   !     which y-axis variable corresponds to this curve.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CURVE  - curve number
   !     YVAR   - which variable for y-axis for this curve

   !     + + + PARAMETERS + + +

   !     + + + COMMMONS + + +

   !     + + + END SPECIFICATIONS + + +

   WChvr(1, Curve) = Yvar

END SUBROUTINE gpwctm


SUBROUTINE ggwctm(Curve, Yvar)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Curve
   INTEGER, INTENT(OUT) :: Yvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current value from the CPLTV common block
   !     indicating which y-axis variable corresponds to this curve.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CURVE  - curve number
   !     YVAR   - which variable for y-axis for this curve

   !     + + + PARAMETERS + + +

   !     + + + COMMMONS + + +

   !     + + + END SPECIFICATIONS + + +

   Yvar = WChvr(1, Curve)

END SUBROUTINE ggwctm


SUBROUTINE gpwcxy(Curve, Yvar, Xvar)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Curve
   INTEGER, INTENT(IN) :: Yvar
   INTEGER, INTENT(IN) :: Xvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the values in the CPLTV common block
   !     indicating which y-axis variable and which x-axis variable
   !     correspond to this curve.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CURVE  - curve number
   !     YVAR   - which variable for y-axis for this curve
   !     XVAR   - which variable for x-axis for this curve

   !     + + + PARAMETERS + + +

   !     + + + COMMMONS + + +

   !     + + + END SPECIFICATIONS + + +

   WChvr(1, Curve) = Yvar
   WChvr(2, Curve) = Xvar

END SUBROUTINE gpwcxy


SUBROUTINE ggwcxy(Curve, Yvar, Xvar)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Curve
   INTEGER, INTENT(OUT) :: Yvar
   INTEGER, INTENT(OUT) :: Xvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current values from the CPLTV common block
   !     indicating which y-axis variable and which x-axis variable
   !     correspond to this curve.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CURVE  - curve number
   !     YVAR   - which variable for y-axis for this curve
   !     XVAR   - which variable for x-axis for this curve

   !     + + + PARAMETERS + + +

   !     + + + COMMMONS + + +

   !     + + + END SPECIFICATIONS + + +

   Yvar = WChvr(1, Curve)
   Xvar = WChvr(2, Curve)

END SUBROUTINE ggwcxy


SUBROUTINE gpwcxs(Curve, Yvar, Xvar, Sizvar)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Curve
   INTEGER, INTENT(IN) :: Yvar
   INTEGER, INTENT(IN) :: Xvar
   INTEGER, INTENT(IN) :: Sizvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the values in the CPLTV common block indicating
   !     which y-axis and x-axis variables correspond to this curve and
   !     which variable should be used to determine symbol size.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CURVE  - curve number
   !     YVAR   - which variable for y-axis for this curve
   !     XVAR   - which variable for x-axis for this curve
   !     SIZVAR - which variable used to determine symbol size

   !     + + + PARAMETERS + + +

   !     + + + COMMMONS + + +

   !     + + + END SPECIFICATIONS + + +

   WChvr(1, Curve) = Yvar
   WChvr(2, Curve) = Xvar
   WChvr(3, Curve) = Sizvar

END SUBROUTINE gpwcxs


SUBROUTINE ggwcxs(Curve, Yvar, Xvar, Sizvar)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Curve
   INTEGER, INTENT(OUT) :: Yvar
   INTEGER, INTENT(OUT) :: Xvar
   INTEGER, INTENT(OUT) :: Sizvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current values from the CPLTV common block
   !     indicating which y-axis and x-axis variables correspond to this
   !     curve and which variable should be used to determine symbol size.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CURVE  - curve number
   !     YVAR   - which variable for y-axis for this curve
   !     XVAR   - which variable for x-axis for this curve
   !     SIZVAR - which variable used to determine symbol size

   !     + + + PARAMETERS + + +

   !     + + + COMMMONS + + +

   !     + + + END SPECIFICATIONS + + +

   Yvar = WChvr(1, Curve)
   Xvar = WChvr(2, Curve)
   Sizvar = WChvr(3, Curve)

END SUBROUTINE ggwcxs


SUBROUTINE gpsszb(Index, Symbsz)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   REAL, INTENT(IN) :: Symbsz
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the size of the symbol in the CPLTV
   !     common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in SYMSIZ array of value to be modified
   !     SYMBSZ - symbol height in world coordinates

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   SYmsiz(Index) = Symbsz

END SUBROUTINE gpsszb


SUBROUTINE ggsszb(Index, Symbsz)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   REAL, INTENT(OUT) :: Symbsz
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the size of the symbol from the CPLTV
   !     common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in SYMSIZ array of value to be retrieved
   !     SYMBSZ - symbol height in world coordinates

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Symbsz = SYmsiz(Index)

END SUBROUTINE ggsszb
