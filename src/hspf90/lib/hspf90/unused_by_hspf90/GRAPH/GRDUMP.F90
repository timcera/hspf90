!

SUBROUTINE grdump(Opt, Text)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Opt
   CHARACTER(12), INTENT(IN) :: Text
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Output selected variables form the plotting common blocks

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OPT    - what should be output
   !              0 - all of below
   !              1 - physical dimensions
   !              2 - relative dimensions
   !              3 - devices
   !              4 - title
   !              5 - devices + title
   !     TEXT   - descriptive text

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   WRITE(FE, 99001) Text

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(1X, a12, " grdump:  plotting parameters:")

   IF (Opt == 0 .OR. Opt == 1) THEN
      !       physical dimensions
      WRITE(FE, 99002) XPage, YPage, XLen, YLen, ALen, SIzel
      99002 FORMAT(23X, "         dimensions:  xpage =", f6.2, /, 23X, &
            "                      ypage =", &
            & f6.2, /, 23X, "                       xlen =", f6.2, /, 23X, &
            &"                       ylen =", f6.2, /, 23X, "                       alen =", &
            & f6.2, /, 23X, "                      sizel =", f6.2)
   END IF
   IF (Opt == 0 .OR. Opt == 2) THEN
      !       relative dimensions
      WRITE(FE, 99003) XPhys, YPhys, XWinlc
      99003 FORMAT(23X, "          locations:  xphys =", f6.2, /, 23X, &
            "                      yphys =", &
            & f6.2, /, 23X, "                     xwinlc =", 4F6.2)
   END IF

   IF (Opt == 0 .OR. Opt == 3 .OR. Opt == 5) THEN
      !       devices
      WRITE(FE, 99004) DEvtyp, DEvcod, MTplut
      99004 FORMAT(23X, "    units & devices: devtyp =", i6, /, 23X, &
            "                     devcod =", &
            & i6, /, 23X, "                     mtplut =", i6)
   END IF

   IF (Opt == 0 .OR. Opt == 4 .OR. Opt == 5) THEN
      !       title
      WRITE(FE, 99005)(TItl(i), i = 1, 40)
      99005 FORMAT(23X, "              title:   titl = ", 40A1)
   END IF

END SUBROUTINE grdump
