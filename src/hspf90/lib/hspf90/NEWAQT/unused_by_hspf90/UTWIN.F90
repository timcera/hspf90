!

SUBROUTINE putwin(Tmxwin, Twipei, Tmapwi, Tpltwi, Twtype, Tnwin, Twindi)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CWINDO.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Tmxwin
   INTEGER, INTENT(IN), DIMENSION(Tmxwin) :: Twipei
   INTEGER, INTENT(IN) :: Tmapwi
   INTEGER, INTENT(IN) :: Tpltwi
   INTEGER, INTENT(IN), DIMENSION(Tmxwin) :: Twtype
   INTEGER, INTENT(IN) :: Tnwin
   REAL, INTENT(IN), DIMENSION(4, Tmxwin) :: Twindi
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     update window set info

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     TMXWIN - maximum number of open windows
   !     TWINDI - position on screen where window is found
   !     TWIPEI - flag indicating window to be opened and closed for resizing
   !     TMAPWI - active map window
   !     TPLTWI - active plot window
   !     TWTYPE - window type
   !     TNWIN  - number of windows defined

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   MApwin = Tmapwi
   PLtwin = Tpltwi
   NWin = Tnwin
   DO i = 1, MXWIN
      WIpeit(i) = Twipei(i)
      WType(i) = Twtype(i)
      WIndim(1, i) = Twindi(1, i)
      WIndim(2, i) = Twindi(2, i)
      WIndim(3, i) = Twindi(3, i)
      WIndim(4, i) = Twindi(4, i)
   END DO

END SUBROUTINE putwin


SUBROUTINE getwin(Tmxwin, Twipei, Tmapwi, Tpltwi, Twtype, Tnwin, Twindi)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CWINDO.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Tmxwin
   INTEGER, INTENT(OUT), DIMENSION(Tmxwin) :: Twipei
   INTEGER, INTENT(OUT) :: Tmapwi
   INTEGER, INTENT(OUT) :: Tpltwi
   INTEGER, INTENT(OUT), DIMENSION(Tmxwin) :: Twtype
   INTEGER, INTENT(OUT) :: Tnwin
   REAL, INTENT(OUT), DIMENSION(4, Tmxwin) :: Twindi
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get window set info

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     TMXWIN - maximum number of open windows
   !     TWINDI - position on screen where window is found
   !     TWIPEI - flag indicating window to be opened and closed for resizing
   !     TMAPWI - active map window
   !     TPLTWI - active plot window
   !     TWTYPE - window type
   !     TNWIN  - number of windows defined

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   Tmapwi = MApwin
   Tpltwi = PLtwin
   Tnwin = NWin
   DO i = 1, MXWIN
      Twipei(i) = WIpeit(i)
      Twtype(i) = WType(i)
      Twindi(1, i) = WIndim(1, i)
      Twindi(2, i) = WIndim(2, i)
      Twindi(3, i) = WIndim(3, i)
      Twindi(4, i) = WIndim(4, i)
   END DO

END SUBROUTINE getwin


SUBROUTINE winmap(Mact)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CWINDO.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Mact
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     find out which map window is currently active

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     MACT   - number of active map window

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Mact = MApwin

END SUBROUTINE winmap


SUBROUTINE winplt(Pact)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CWINDO.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Pact
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     find out which plot window is currently active

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     PACT   - number of active plot window

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Pact = PLtwin

END SUBROUTINE winplt


SUBROUTINE winini
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CWINDO.INC'
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     initialize window dimensions

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   !     init 1st window
   WIndim(1, 1) = 0.0
   WIndim(2, 1) = 0.0
   WIndim(3, 1) = 0.5
   WIndim(4, 1) = 0.5

   !     init 2nd window
   WIndim(1, 2) = 0.52
   WIndim(2, 2) = 0.0
   WIndim(3, 2) = 1.0
   WIndim(4, 2) = 0.5

   !     init 3rd window
   WIndim(1, 3) = 0.0
   WIndim(2, 3) = 0.53
   WIndim(3, 3) = 0.3
   WIndim(4, 3) = 0.85

   !     init 4th window
   WIndim(1, 4) = 0.31
   WIndim(2, 4) = 0.53
   WIndim(3, 4) = 0.6
   WIndim(4, 4) = 0.85

   !     init 5th window
   WIndim(1, 5) = 0.6
   WIndim(2, 5) = 0.0
   WIndim(3, 5) = 1.0
   WIndim(4, 5) = 0.6

   !     init 6th window
   WIndim(1, 6) = 0.31
   WIndim(2, 6) = 0.53
   WIndim(3, 6) = 0.6
   WIndim(4, 6) = 0.85

   !     init 7th window
   WIndim(1, 7) = 0.31
   WIndim(2, 7) = 0.53
   WIndim(3, 7) = 0.6
   WIndim(4, 7) = 0.85

   MApwin = 5
   PLtwin = 1
   NWin = 7
   DO i = 1, MXWIN
      WIpeit(i) = 0
      WType(i) = 2
   END DO
   WType(5) = 1

END SUBROUTINE winini
