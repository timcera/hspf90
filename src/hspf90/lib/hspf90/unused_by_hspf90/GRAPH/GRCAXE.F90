!

SUBROUTINE gpscyl(Plmnyl, Plmxyl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Plmnyl
   REAL, INTENT(IN) :: Plmxyl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the minimum and maximum values for the left
   !     y-axis in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PLMNYL - minimum value for left y-axis
   !     PLMXYL - maximum value for left y-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   PLmn(1) = Plmnyl
   PLmx(1) = Plmxyl

END SUBROUTINE gpscyl


SUBROUTINE ggscyl(Plmnyl, Plmxyl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT) :: Plmnyl
   REAL, INTENT(OUT) :: Plmxyl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current maximum and minimum values for the
   !     left y-axis from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PLMNYL - minimum value for left y-axis
   !     PLMXYL - maximum value for left y-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Plmnyl = PLmn(1)
   Plmxyl = PLmx(1)

END SUBROUTINE ggscyl


SUBROUTINE gpscyr(Plmnyr, Plmxyr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Plmnyr
   REAL, INTENT(IN) :: Plmxyr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the maximum and minimum values for the right
   !     y-axis in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PLMNYR - minimum value for right y-axis
   !     PLMXYR - maximum value for right y-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   PLmn(2) = Plmnyr
   PLmx(2) = Plmxyr

END SUBROUTINE gpscyr


SUBROUTINE ggscyr(Plmnyr, Plmxyr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT) :: Plmnyr
   REAL, INTENT(OUT) :: Plmxyr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current maximum and minimum values for
   !     the right y-axis from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PLMNYR - minimum value for right y-axis
   !     PLMXYR - maximum value for right y-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Plmnyr = PLmn(2)
   Plmxyr = PLmx(2)

END SUBROUTINE ggscyr


SUBROUTINE gpscaa(Plmnaa, Plmxaa)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Plmnaa
   REAL, INTENT(IN) :: Plmxaa
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the maximum and minimum values for the
   !     auxiliary axis in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PLMNAA - minimum value for auxiliary axis
   !     PLMXAA - maximum value for auxiliary axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   PLmn(3) = Plmnaa
   PLmx(3) = Plmxaa

END SUBROUTINE gpscaa


SUBROUTINE ggscaa(Plmnaa, Plmxaa)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT) :: Plmnaa
   REAL, INTENT(OUT) :: Plmxaa
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current maximum and minimum values for
   !     the auxiliary axis from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PLMNAA - minimum value for auxiliary axis
   !     PLMXAA - maximum value for auxiliary axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Plmnaa = PLmn(3)
   Plmxaa = PLmx(3)

END SUBROUTINE ggscaa


SUBROUTINE gpscxb(Plmnxb, Plmxxb)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Plmnxb
   REAL, INTENT(IN) :: Plmxxb
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the maximum and minimum values for the x-axis
   !     in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PLMNXB - minimum value for x-axis
   !     PLMXXB - maximum value for x-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   PLmn(4) = Plmnxb
   PLmx(4) = Plmxxb

END SUBROUTINE gpscxb


SUBROUTINE ggscxb(Plmnxb, Plmxxb)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT) :: Plmnxb
   REAL, INTENT(OUT) :: Plmxxb
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current maximum and minimum values for the
   !     x-axis from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PLMNXB - minimum value for x-axis
   !     PLMXXB - maximum value for x-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Plmnxb = PLmn(4)
   Plmxxb = PLmx(4)

END SUBROUTINE ggscxb


SUBROUTINE gplbyl(Ylabll)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(80) :: Ylabll
   !
   ! Local variable declarations
   !
   INTEGER :: l80
   EXTERNAL cvarar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the y-axis label in the CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     YLABLL - y-axis label

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l80 = 80
   CALL cvarar(l80, Ylabll, l80, YLabl)

END SUBROUTINE gplbyl


SUBROUTINE gglbyl(Ylabll)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(80) :: Ylabll
   !
   ! Local variable declarations
   !
   INTEGER :: l80
   EXTERNAL carvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current y-axis label from the CPLTC
   !     common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     YLABLL - y-axis label

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l80 = 80
   CALL carvar(l80, YLabl, l80, Ylabll)

END SUBROUTINE gglbyl


SUBROUTINE gplbyr(Ylablr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(80) :: Ylablr
   !
   ! Local variable declarations
   !
   INTEGER :: l80
   EXTERNAL cvarar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the right y-axis label in the CPLTC
   !     common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     YLABLR - right y-axis label

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l80 = 80
   CALL cvarar(l80, Ylablr, l80, YXlabl)

END SUBROUTINE gplbyr


SUBROUTINE gglbyr(Ylablr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(80) :: Ylablr
   !
   ! Local variable declarations
   !
   INTEGER :: l80
   EXTERNAL carvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current right y-axis label
   !     from the CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     YLABLR - right y-axis label

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l80 = 80
   CALL carvar(l80, YXlabl, l80, Ylablr)

END SUBROUTINE gglbyr


SUBROUTINE gplbaa(Ylabaa)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(80) :: Ylabaa
   !
   ! Local variable declarations
   !
   INTEGER :: l80
   EXTERNAL cvarar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the label for the auxiliary plot in the
   !     CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     YLABAA - label for auxiliary plot on top

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l80 = 80
   CALL cvarar(l80, Ylabaa, l80, YAlabl)

END SUBROUTINE gplbaa


SUBROUTINE gglbaa(Ylabaa)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(80) :: Ylabaa
   !
   ! Local variable declarations
   !
   INTEGER :: l80
   EXTERNAL carvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current label for the auxiliary plot
   !     from the CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     YLABAA - label for auxiliary plot on top

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l80 = 80
   CALL carvar(l80, YAlabl, l80, Ylabaa)

END SUBROUTINE gglbaa


SUBROUTINE gplbxb(Ylabxb)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(80) :: Ylabxb
   !
   ! Local variable declarations
   !
   INTEGER :: l80
   EXTERNAL cvarar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the x-axis label in the CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     YLABXB - x-axis label

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l80 = 80
   CALL cvarar(l80, Ylabxb, l80, XLabl)

END SUBROUTINE gplbxb


SUBROUTINE gglbxb(Ylabxb)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(80) :: Ylabxb
   !
   ! Local variable declarations
   !
   INTEGER :: l80
   EXTERNAL carvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current x-axis label from the
   !     CPLTC common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     YLABXB - x-axis label

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l80 = 80
   CALL carvar(l80, YLabl, l80, Ylabxb)

END SUBROUTINE gglbxb


SUBROUTINE gptcyl(Ticnum)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ticnum
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the number of tick marks for the left y-axis
   !     in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TICNUM - number of ticks for left y-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   TIcs(1) = Ticnum

END SUBROUTINE gptcyl


SUBROUTINE ggtcyl(Ticnum)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ticnum
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current number of tick marks for the left
   !     y-axis from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TICNUM - number of ticks for left y-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Ticnum = TIcs(1)

END SUBROUTINE ggtcyl


SUBROUTINE gptcyr(Ticnum)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ticnum
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the number of tick marks for the right y-axis
   !     in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TICNUM - number of ticks for right y-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   TIcs(2) = Ticnum

END SUBROUTINE gptcyr


SUBROUTINE ggtcyr(Ticnum)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ticnum
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current number of tick marks for the right
   !     y-axis from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TICNUM - number of ticks for right y-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Ticnum = TIcs(2)

END SUBROUTINE ggtcyr


SUBROUTINE gptcaa(Ticnum)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ticnum
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the number of tick marks for the auxiliary
   !     axis in the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TICNUM - number of ticks for auxiliary axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   TIcs(3) = Ticnum

END SUBROUTINE gptcaa


SUBROUTINE ggtcaa(Ticnum)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ticnum
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the number of tick marks for the auxiliary
   !     axis from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TICNUM - number of ticks for auxiliary axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Ticnum = TIcs(3)

END SUBROUTINE ggtcaa


SUBROUTINE gptcxb(Ticnum)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ticnum
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the number of tick marks for the x-axis in the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TICNUM - number of ticks for x-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   TIcs(4) = Ticnum

END SUBROUTINE gptcxb


SUBROUTINE ggtcxb(Ticnum)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ticnum
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current number of tick marks for the x-axis
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TICNUM - number of ticks for x-axis

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Ticnum = TIcs(4)

END SUBROUTINE ggtcxb


SUBROUTINE gpatyl(Ytyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ytyp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the value for the left y-axis type the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     YTYP   - left y-axis type
   !              1 - arithmetic
   !              2 - logarithmetic

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   YType(1) = Ytyp

END SUBROUTINE gpatyl


SUBROUTINE ggatyl(Ytyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ytyp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current value for the left y-axis type
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     YTYP   - left y-axis type
   !              1 - arithmetic
   !              2 - logarithmetic

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Ytyp = YType(1)

END SUBROUTINE ggatyl


SUBROUTINE gpatyr(Ytyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ytyp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the value for the right y-axis type in the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     YTYP   - right y-axis type
   !              0 - none
   !              1 - arithmetic
   !              2 - logarithmetic

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   YType(2) = Ytyp

END SUBROUTINE gpatyr


SUBROUTINE ggatyr(Ytyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ytyp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current value for the right y-axis type
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     YTYP   - right y-axis type
   !              0 - none
   !              1 - arithmetic
   !              2 - logarithmetic

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Ytyp = YType(2)

END SUBROUTINE ggatyr


SUBROUTINE gpatxb(Xtyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Xtyp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the value for the x-axis type in the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XTYP   - x-axis type
   !              0 - time
   !              1 - arithmetic
   !              2 - logarithmetic
   !              3 - probability percent (normal distribution) 99 - 1
   !              4 - recurrence interval (normal distribution)1 - 100
   !              5 - probability fraction (normal distribution) .99 - .01
   !              6 - probability percent (normal distribution) 1 - 99
   !              7 - recurrence interval (normal distribution) 100 - 1
   !              8 - probability fraction (normal distribution) 0.01 - .99

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   XType = Xtyp

END SUBROUTINE gpatxb


SUBROUTINE ggatxb(Xtyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Xtyp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current value for the x-axis type
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XTYP   - x-axis type
   !              0 - time
   !              1 - arithmetic
   !              2 - logarithmetic
   !              3 - probability percent (normal distribution) 99 - 1
   !              4 - recurrence interval (normal distribution)1 - 100
   !              5 - probability fraction (normal distribution) .99 - .01
   !              6 - probability percent (normal distribution) 1 - 99
   !              7 - recurrence interval (normal distribution) 100 - 1
   !              8 - probability fraction (normal distribution) 0.01 - .99

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Xtyp = XType

END SUBROUTINE ggatxb


SUBROUTINE gpxyln(Xlngth, Ylngth)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xlngth
   REAL, INTENT(IN) :: Ylngth
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the x- and y-axis lengths in the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLNGTH - length of x-axis (inches)
   !     YLNGTH - length of y-axis (inches) of both main and auxiliary
   !              axis, including small space between them

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   XLen = Xlngth
   YLen = Ylngth

END SUBROUTINE gpxyln


SUBROUTINE ggxyln(Xlngth, Ylngth)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT) :: Xlngth
   REAL, INTENT(OUT) :: Ylngth
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current x- and y-axis lengths
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLNGTH - length of x-axis (inches)
   !     YLNGTH - length of y-axis (inches) of both main and auxiliary
   !              axis, including small space between them

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Xlngth = XLen
   Ylngth = YLen

END SUBROUTINE ggxyln


SUBROUTINE gpalen(Alngth)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Alngth
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts the auxiliary plot axis length in the
   !     CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ALNGTH - auxiliary plot axis length

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   ALen = Alngth

END SUBROUTINE gpalen


SUBROUTINE ggalen(Alngth)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT) :: Alngth
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the current auxiliary plot axis length
   !     from the CPLTV common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ALNGTH - auxiliary plot axis length

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Alngth = ALen

END SUBROUTINE ggalen
