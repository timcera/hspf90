!

SUBROUTINE gpncrv(Icrv, Ivar)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Icrv
   INTEGER, INTENT(IN) :: Ivar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts in the CPLTV common block

   !     + + + PURPOSE + + +
   !     This routine gets curve variable minimum and maximum values
   !     from the CPLTV common block.
   !     variables and curves to be plotted.  This routine should be
   !     called before any other routine in the graph library.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ICRV   - number of curves
   !     IVAR   - number of variables (same as ICRV for time-series plots)

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   NCrv = Icrv
   IF (NCrv < 1) THEN
      !       minimum number of curves is 1
      NCrv = 1
      WRITE(FE, *) "Warning:  set number of curves to", Icrv
      WRITE(FE, *) "          the valid range is 1 to", TSMAX
      WRITE(FE, *) "          ", NCrv, " will be used."
   ELSE IF (NCrv > TSMAX) THEN
      !       maximum number of curves is tsmax
      NCrv = TSMAX
      WRITE(FE, *) "Warning:  set number of curves to", Icrv
      WRITE(FE, *) "          the valid range is 1 to", TSMAX
      WRITE(FE, *) "          ", TSMAX, " will be used."
   END IF
   NVar = Ivar
   IF (NVar < 1) THEN
      !       minimum number of variables is 1
      NVar = 1
      WRITE(FE, *) "Warning:  set number of variables to", Ivar
      WRITE(FE, *) "          the valid range is 1 to", TSMAX
      WRITE(FE, *) "          ", NVar, " will be used."
   ELSE IF (NVar > TSMAX) THEN
      !       maximum number of variables is tsmax
      NVar = TSMAX
      WRITE(FE, *) "Warning:  set number of variables to", Ivar
      WRITE(FE, *) "          the valid range is 1 to", TSMAX
      WRITE(FE, *) "          ", TSMAX, " will be used."
   END IF

END SUBROUTINE gpncrv


SUBROUTINE ggncrv(Icrv, Ivar)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Icrv
   INTEGER, INTENT(OUT) :: Ivar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets from the CPLTV common block the number of
   !     variables and curves to be plotted.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ICRV   - number of curves
   !     IVAR   - number of variables (same as ICRV for time-series plots)

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Icrv = NCrv
   Ivar = NVar

END SUBROUTINE ggncrv


SUBROUTINE gpvmnx(Index, Numvar, Ymn, Ymx)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numvar
   INTEGER, INTENT(IN) :: Index
   REAL, INTENT(IN), DIMENSION(Numvar) :: Ymn
   REAL, INTENT(IN), DIMENSION(Numvar) :: Ymx
   EXTERNAL copyr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts curve variable minimum and maximum values
   !     into the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - starting position in YMIN and YMAX arrays where
   !              input values are to be stored
   !     NUMVAR - number of values to store in YMIN and YMAX arrays
   !     YMN    - array of minimum values for curve variables
   !     YMX    - array of maximum values for curve variables

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL copyr(Numvar, Ymn, YMin(Index))
   CALL copyr(Numvar, Ymx, YMax(Index))

END SUBROUTINE gpvmnx


SUBROUTINE ggvmnx(Index, Numvar, Ymn, Ymx)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Numvar
   INTEGER, INTENT(IN) :: Index
   REAL, DIMENSION(Numvar) :: Ymn
   REAL, DIMENSION(Numvar) :: Ymx
   EXTERNAL copyr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets curve variable minimum and maximum values from
   !     the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in YMIN and YMAX arrays of first value
   !              to be retrieved
   !     NUMVAR - number of values to retrive from YMIN and YMAX arrays
   !     YMN    - array of minimum values for curve variables
   !     YMX    - array of maximum values for curve variables

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL copyr(Numvar, YMin(Index), Ymn)
   CALL copyr(Numvar, YMax(Index), Ymx)

END SUBROUTINE ggvmnx


SUBROUTINE gplbvr(Index, Vlab)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   CHARACTER(20), INTENT(IN) :: Vlab
   !
   ! Local variable declarations
   !
   INTEGER :: l20
   EXTERNAL cvarar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts a variable label in the CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - order number of variable
   !     VLAB   - variable label

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l20 = 20
   CALL cvarar(l20, Vlab, l20, LBv(1, Index))

END SUBROUTINE gplbvr


SUBROUTINE gglbvr(Index, Vlab)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Index
   CHARACTER(20), INTENT(OUT) :: Vlab
   !
   ! Local variable declarations
   !
   INTEGER :: l20
   EXTERNAL carvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets a variable label from the CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - order number of variable
   !     VLAB   - variable label

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l20 = 20
   CALL carvar(l20, LBv(1, Index), l20, Vlab)

END SUBROUTINE gglbvr


SUBROUTINE gpvwch(Index, Numvar, Whch)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numvar
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(IN), DIMENSION(Numvar) :: Whch
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts into the CPLTV common block values defining
   !     on which axis each variable should be plotted.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - starting position in WHICH array where input values
   !              are to be stored
   !     NUMVAR - number of values to store in WHICH array
   !     WHCH   - array defining which axis variables are to be plotted on
   !              1 - left
   !              2 - right
   !              3 - auxilary
   !              4 - x-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL copyi(Numvar, Whch, WHich(Index))

END SUBROUTINE gpvwch


SUBROUTINE ggvwch(Index, Numvar, Whch)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numvar
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(OUT), DIMENSION(Numvar) :: Whch
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets values from the CPLTV common block
   !     defining on which axis each variable should be plotted.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in WHICH array of first value to be retrieved
   !     NUMVAR - number of values to retrive from WHICH array
   !     WHCH   - array defining which axis variables are to be plotted on
   !              1 - left
   !              2 - right
   !              3 - auxilary
   !              4 - x-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL copyi(Numvar, WHich(Index), Whch)

END SUBROUTINE ggvwch


SUBROUTINE gptran(Index, Numvar, Trans)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numvar
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(IN), DIMENSION(Numvar) :: Trans
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts transformation types for variables
   !     in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - starting position in TRANSF array where input values
   !              are to be stored
   !     NUMVAR - number of values to store in TRANSF arras
   !     TRANS  - transformation type for variables
   !              1 - arithmetic (no transformation)
   !              2 - logarithmic
   !              3 - normal distribution

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL copyi(Numvar, Trans, TRansf(Index))

END SUBROUTINE gptran


SUBROUTINE ggtran(Index, Numvar, Trans)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numvar
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(OUT), DIMENSION(Numvar) :: Trans
   EXTERNAL copyi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets transformation types for variables from the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - position in TRANSF arrays of first value to be retrieved
   !     NUMVAR - number of values to retrieve from YMIN and YMAX arrays
   !     TRANS  - transformation type for variables
   !              1 - arithmetic (no transformation)
   !              2 - logarithmic
   !              3 - normal distribution

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL copyi(Numvar, TRansf(Index), Trans)

END SUBROUTINE ggtran
