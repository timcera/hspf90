!

SUBROUTINE proplt(Messfl, Ichk, Bwnnam, Wndflg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(INOUT), DIMENSION(7) :: Ichk
   CHARACTER(8), INTENT(IN), DIMENSION(2) :: Bwnnam
   INTEGER, INTENT(INOUT) :: Wndflg
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   INTEGER :: i, i0, i1, init, ipar, j, len, lpth, sclu, sgrp, wndw1, wndw2
   INTEGER, DIMENSION(7) :: iloc
   CHARACTER(7), DIMENSION(8) :: paths
   CHARACTER(1), DIMENSION(49) :: pbuff
   CHARACTER(8), DIMENSION(3) :: pthnam
   EXTERNAL carvar, gettxt, pinaxt, pindev, pinexa, pinscl, pinsiz, pinspc, pinttl, pmxcnw, &
         & prntxt, qresp, zbldwr, zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Perform interactive modifications to plot specifications
   !     such as device type, axes, titles, curves, plot size,
   !     legends, axis scales, extra text as determined by ICHK array.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     ICHK   - flag (0=needs input, 1= ok to change, 2= no change)
   !              1 - for graphics device
   !              2 - for axes types
   !              3 - for titles
   !              4 - for specs on curves and legends
   !              5 - for axes scales
   !              6 - for extra text, blank space, and letter style
   !              7 - size of plot and characters
   !     BWNNAM - window name and path
   !              (1) window name, usually Modify
   !              (2) path, usually GM
   !     WNDFLG - flag for change in device type or device code
   !              0 - no change
   !              1 - changed, need to close and reopen workstation

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   blnk = " "
   pthnam(2) = Bwnnam(2)
   sclu = 32

   !     get names of parameter groups
   sgrp = 2
   len = 49
   CALL gettxt(Messfl, sclu, sgrp, len, pbuff)
   len = 7
   j = 1
   DO i = 1, 7
      CALL carvar(len, pbuff(j), len, paths(i))
      j = j + 7
   END DO
   paths(8) = "Return"

   !     see if any specs need defining
   ipar = 0
   i = 0
   Loop_1_2: DO
      i = i + 1
      !         needs defining, set as default for menu
      IF (Ichk(i) == 0) ipar = i
      IF (i >= 7 .OR. ipar/=0) THEN
         IF (ipar == 0) THEN
            !       no undefined parts, default to first part which may be modified
            i = 0
            Loop_2_1: DO
               i = i + 1
               !           this one is ok to modify, make default for menu
               IF (Ichk(i) == 1) ipar = i
               IF (i >= 7 .OR. ipar/=0) EXIT Loop_2_1
            END DO Loop_2_1
         END IF

         !     Initialize local variable with ICHK
         DO i = 1, 7
            iloc(i) = Ichk(i)
         END DO

         Wndflg = 0
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2
   !       Modify: 1-Device, 2-Axes, 3-Titles, 4-Curves, 5-Min/Max,
   !               6-Extra,  7-Size, 8-Return
   100 lpth = 2
   CALL zwnsop(lpth, Bwnnam)
   sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, ipar)
   IF (ipar < 8) THEN
      !         wants to modify something
      pthnam(1) = paths(ipar)
      pthnam(3) = paths(ipar)(1:1)
      IF (Ichk(ipar) == 2) THEN
         !           option not available to user
         lpth = 3
         CALL zwnsop(lpth, pthnam)
         sgrp = 3
         CALL prntxt(Messfl, sclu, sgrp)
      ELSE
         !           ok to modify, allow previous command
         i = 4
         CALL zstcma(i, i1)
         SELECT CASE (ipar)
         CASE (1)
         CASE (2)

            !             axes types
            CALL pinaxt(Messfl, sclu, pthnam)
            iloc(2) = 1
            GOTO 200
         CASE (3)

            !             titles
            CALL pinttl(Messfl, sclu, pthnam)
            iloc(3) = 1
            GOTO 200
         CASE (4)

            !             specs on the curves
            CALL pinspc(Messfl, sclu, pthnam)
            iloc(4) = 1
            GOTO 200
         CASE (5)

            !             scales
            CALL pinscl(Messfl, sclu, pthnam)
            iloc(5) = 1
            GOTO 200
         CASE (6)

            !             extra conditions
            CALL pinexa(Messfl, sclu, pthnam)
            iloc(6) = 1
            GOTO 200
         CASE (7)

            !             sizes of plot
            CALL pinsiz(Messfl, sclu, pthnam, wndw2)
            IF (wndw2 == 1) Wndflg = 1
            iloc(7) = 1
            GOTO 200
         END SELECT

         !             device type?
         CALL pindev(Messfl, sclu, pthnam, wndw1)
         IF (wndw1 == 1) Wndflg = 1
         iloc(1) = 1

      END IF
   ELSE
      !         user wants out, check for any specs which need defining
      init = 1
      i = 0
      Loop_1_3: DO
         i = i + 1
         IF (iloc(i) == 0) THEN
            !             this part still undefined
            IF (init == 1) THEN
               !               first undefined group, write header
               lpth = 3
               pthnam(1) = paths(8)
               pthnam(3) = paths(8)(1:1)
               CALL zwnsop(lpth, pthnam)
               sgrp = 4
               CALL pmxcnw(Messfl, sclu, sgrp, i1, init, i1, j)
               init = -1
               j = i
            END IF
            len = 7
            CALL zbldwr(len, paths(i), i0, -i1, j)
         END IF
         IF (i >= 7) THEN
            IF (init == -1) THEN
               !           messages written, hold for user
               !           turn off previous command
               i = 4
               CALL zstcma(i, i0)
               CALL zbldwr(i0, blnk, i0, i0, j)
               !           set IPAR for next screen to do
               ipar = j
            END IF
            EXIT Loop_1_3
         END IF
      END DO Loop_1_3
   END IF

   !       turn off previous command
   200 i = 4
   CALL zstcma(i, i0)

   IF (ipar/=8) GOTO 100

END SUBROUTINE proplt


SUBROUTINE pindev(Messfl, Sclu, Wndnam, Wndw)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Wndnam
   INTEGER, INTENT(OUT) :: Wndw
   !
   ! Local variable declarations
   !
   INTEGER :: cpu, ind, iret, lpth, oldcod, oldtyp, retcod, sgrp
   INTEGER, DIMENSION(4), SAVE :: index
   CHARACTER(8), DIMENSION(3), SAVE :: pth
   CHARACTER(8), DIMENSION(3) :: pthnam
   INTEGER, DIMENSION(5), SAVE :: sgrp1
   EXTERNAL anprgt, qfopen, qresp, zgtret, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine is called from PROPLT and will allow the user to
   !     select graphics output device.   For DG AVIION, a file name
   !     will be requested for all devices but the screen (X window).

   !     + + + HISTORY + + +
   !     kmf - Oct 24, 2000, force old output file to be closed when
   !                         a new file is opened.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WNDNAM - keystrokes
   !     WNDW   - flag for change in device type or device code
   !              0 - no change
   !              1 - changed, need to close and reopen workstatio

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   !                    pc prime vax  unix aviion
   DATA sgrp1/142, 143, 144, 145, 146/
   !                   screen laser    plotter    meta
   DATA index/40, 41, 42, 43/
   DATA pth/"Laser", "Plotter", "Meta"/

   !     + + + END SPECIFICATIONS + + +

   !     find computer type (1-pc,2-prime,3-vax,4-unix,5-aviion)
   ind = 1
   CALL anprgt(ind, cpu)
   !       unknown cpu type, default to pc
   IF (cpu < 1 .OR. cpu > 5) cpu = 1

   oldcod = DEvcod
   oldtyp = DEvtyp
   Loop_1_1: DO
      !       DEVTYP: pc: 142: 1-Screen, 2-Laser, 3-Plotter, 4-Meta
      !            prime: 143: 1-Screen, 2-Laser, 3-Plotter, 4-Meta/DIS
      !              vax: 144: 1-Screen, 2-Laser, 3-Plotter, 4-Meta/gks
      !             unix: 145: 1-Screen, 2-Laser, 3-Plotter, 4-Meta/cgm
      !           aviion: 146: 1-Screen, 2-Laser, 3-Plotter, 4-Meta/cgm
      lpth = 1
      CALL zwnsop(lpth, Wndnam)
      sgrp = sgrp1(cpu)
      CALL qresp(Messfl, Sclu, sgrp, DEvtyp)
      !         unknown device type, default to screen
      IF (DEvtyp < 1 .OR. DEvtyp > 4) DEvtyp = 1
      !       get device code
      CALL anprgt(index(DEvtyp), DEvcod)
      IF (cpu == 5 .AND. DEvtyp > 1) THEN
         !         need a file name for graphics meta output for Aviion
         lpth = 3
         pthnam(2) = Wndnam(1)
         pthnam(1) = pth(1)
         pthnam(3) = pth(1)(1:1)
         CALL zwnsop(lpth, pthnam)
         sgrp = 149
         CALL qfopen(Messfl, Sclu, sgrp, MTplut, retcod)
         CALL zgtret(iret)
         !         force old file to be closed, kmf Oct 24, 2000
         Wndw = 1
      ELSE
         !         no other action required
         iret = 1
      END IF
      !       if "Prev"ious, go back to menu for device type
      IF (iret/=2) THEN
         IF (oldcod/=DEvcod .OR. oldtyp/=DEvtyp) THEN
            !       new device for output
            Wndw = 1
         ELSE
            !       no change
            Wndw = 0
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE pindev


SUBROUTINE pinaxt(Messfl, Sclu, Wndnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Wndnam
   !
   ! Local variable declarations
   !
   INTEGER :: again, i, i1, ic, iret, lpth, sgrp
   INTEGER, DIMENSION(3) :: idum, rescle
   REAL, DIMENSION(3) :: mmax, mmin
   EXTERNAL prntxt, q1edit, q1init, qgetco, qsetco, scalit, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine is called from PROPLT and will allow the user to
   !     set the specifications for the types of axes.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WNDNAM - keystrokes

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1

   IF (XType == 0) THEN
      Loop_1_1: DO
         !       time-series plots
         !         Type for axes: left y-axis, right y-axis, aux axis (1-n,2-y)
         idum(1) = YType(1)
         IF (YType(2) > 0) THEN
            idum(2) = YType(2) + 1
         ELSE
            idum(2) = 1
         END IF
         IF (ALen > 0.00001) THEN
            idum(3) = 2
         ELSE
            idum(3) = 1
         END IF
         ic = 3
         sgrp = 10
         lpth = 1
         CALL zwnsop(lpth, Wndnam)
         CALL q1init(Messfl, Sclu, sgrp)
         CALL qsetco(ic, idum)
         CALL q1edit(iret)
         IF (iret == 1) THEN
            !           process input
            CALL qgetco(ic, idum)

            rescle(1) = 0
            rescle(2) = 0
            rescle(3) = 0
            IF (YType(1)/=idum(1) .OR. YType(2)/=idum(2) - 1) THEN
               !             type of axis has changed
               DO i = 1, 3
                  !               initialize limits
                  mmin(i) = 1.0E10
                  mmax(i) = -1.0E10
               END DO

               DO i = 1, NVar
                  !               set transformation array
                  IF (WHich(i) == 1) THEN
                     !                 left y axis
                     TRansf(i) = idum(1)
                     IF (YMax(i) > mmax(1)) mmax(1) = YMax(i)
                     IF (YMin(i) < mmin(1)) mmin(1) = YMin(i)
                     rescle(1) = 1
                  ELSE IF (WHich(i) == 2) THEN
                     !                 right y axis
                     TRansf(i) = idum(2) - 1
                     IF (YMax(i) > mmax(2)) mmax(2) = YMax(i)
                     IF (YMin(i) < mmin(2)) mmin(2) = YMin(i)
                     rescle(2) = 1
                  ELSE IF (WHich(i) == 3) THEN
                     !                 aux axis
                     TRansf(i) = 1
                     IF (YMax(i) > mmax(3)) mmax(3) = YMax(i)
                     IF (YMin(i) < mmin(3)) mmin(3) = YMin(i)
                     rescle(3) = 1
                  ELSE
                     !                 shouldn't be an option, set ot 0
                     TRansf(i) = 0
                  END IF
               END DO
            END IF

            YType(1) = idum(1)
            YType(2) = idum(2) - 1
            IF (rescle(1) == 1) THEN
               CALL scalit(YType(1), mmin(1), mmax(1), PLmn(1), PLmx(1))
               IF (YType(1) == 1) TIcs(1) = 10
            END IF
            IF (rescle(2) == 1) THEN
               CALL scalit(YType(2), mmin(2), mmax(2), PLmn(2), PLmx(2))
               IF (YType(2) == 1) TIcs(2) = 10
            END IF
            IF (rescle(3) == 1) THEN
               CALL scalit(i1, mmin(3), mmax(3), PLmn(3), PLmx(3))
               TIcs(3) = 2
            END IF
            IF (idum(3) == 2) THEN
               ALen = 1.0
            ELSE
               ALen = 0.0
            END IF
            again = 0
         ELSE IF (iret == -1) THEN
            !           "Oops" try again
            again = 1
         ELSE
            !           assume "Prev" back to modify
            again = 0
         END IF
         IF (again/=1) THEN

            IF ((YType(2) > 0 .AND. rescle(2) == 0) .OR. (ALen > 0.0001 .AND. rescle(3) == 0)) THEN
               !         warning to select curves to put curve on right y-axis
               sgrp = 15
               lpth = 1
               CALL zwnsop(lpth, Wndnam)
               CALL prntxt(Messfl, Sclu, sgrp)
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1

   ELSE
      Loop_1_2: DO
         !       X-Y plot
         !         type for x and y axes
         idum(1) = XType
         idum(2) = YType(1)
         idum(3) = YType(2) + 1
         ic = 3
         sgrp = 11
         lpth = 1
         CALL zwnsop(lpth, Wndnam)
         CALL q1init(Messfl, Sclu, sgrp)
         CALL qsetco(ic, idum)
         CALL q1edit(iret)
         IF (iret == 1) THEN
            !           process input
            CALL qgetco(ic, idum)

            rescle(1) = 0
            rescle(2) = 0
            rescle(3) = 0
            IF (XType/=idum(1) .OR. YType(1)/=idum(2) .OR. YType(2)/=idum(3) - 1) THEN
               !             type of axis has changed
               DO i = 1, 3
                  !               initialize limits
                  mmin(i) = 1.0E10
                  mmax(i) = -1.0E10
               END DO

               DO i = 1, NVar
                  !               set transformation array
                  IF (WHich(i) == 1) THEN
                     !                 left y axis
                     TRansf(i) = idum(2)
                     IF (YMax(i) > mmax(1)) mmax(1) = YMax(i)
                     IF (YMin(i) < mmin(1)) mmin(1) = YMin(i)
                     rescle(1) = 1
                  ELSE IF (WHich(i) == 2) THEN
                     !                 right y axis
                     TRansf(i) = idum(3) - 1
                     IF (YMax(i) > mmax(2)) mmax(2) = YMax(i)
                     IF (YMin(i) < mmin(2)) mmin(2) = YMin(i)
                     rescle(2) = 1
                  ELSE IF (WHich(i) == 4) THEN
                     !                 x axis
                     TRansf(i) = idum(1)
                     IF (YMax(i) > mmax(3)) mmax(3) = YMax(i)
                     IF (YMin(i) < mmin(3)) mmin(3) = YMin(i)
                     rescle(3) = 1
                  ELSE
                     !                 shouldn't be an option, set ot 0
                     TRansf(i) = 0
                  END IF
               END DO
            END IF

            XType = idum(1)
            YType(1) = idum(2)
            YType(2) = idum(3) - 1
            IF (rescle(1) == 1) THEN
               CALL scalit(YType(1), mmin(1), mmax(1), PLmn(1), PLmx(1))
               IF (YType(1) == 1) TIcs(1) = 10
            END IF
            IF (rescle(2) == 1) THEN
               CALL scalit(YType(2), mmin(2), mmax(2), PLmn(2), PLmx(2))
               IF (YType(2) == 1) TIcs(2) = 10
            END IF
            IF (rescle(3) == 1) THEN
               CALL scalit(XType, mmin(3), mmax(3), PLmn(4), PLmx(4))
               IF (XType == 1) TIcs(4) = 10
            END IF
            ALen = 0.0
            again = 0
         ELSE IF (iret == -1) THEN
            !           "Oops" try again
            again = 1
         ELSE
            !           assume "Prev" back to modify
            again = 0
         END IF
         IF (again/=1) THEN

            IF (YType(2) > 0 .AND. rescle(2) == 0) THEN
               !         warning to select curves to put curve on right y-axis
               sgrp = 16
               lpth = 1
               CALL zwnsop(lpth, Wndnam)
               CALL prntxt(Messfl, Sclu, sgrp)
            END IF
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   END IF

END SUBROUTINE pinaxt


SUBROUTINE pinttl(Messfl, Sclu, Wndnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: OPTS = 6, TTLS = 5
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Wndnam
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(TTLS), SAVE :: blen, blnt, brow
   CHARACTER(1) :: blnk
   INTEGER, DIMENSION(TTLS, OPTS), SAVE :: bloc
   INTEGER, DIMENSION(OPTS), SAVE :: lent, nfld, sgrp
   INTEGER, DIMENSION(11, OPTS), SAVE :: lfld
   INTEGER :: lpth, opt, rtcmnd
   CHARACTER(1), DIMENSION(468) :: titles
   EXTERNAL optnax, pltiti, pltito, q1edit, q1init, qgetct, qsetct, zipc, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Allow user to set or modify the plot and axis titles.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of the message file
   !     SCLU   - cluster number on message file
   !     WNDNAM - keystrokes

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     OPT    - option for titles
   !              1 - plot title and left y-axis
   !              2 - plot title, left y-axis and aux axis
   !              3 - plot title, left and right y-axis, and aux axis
   !              4 - plot title and left and right y-axis
   !              5 - plot title, left y-axis, and x-axis
   !              6 - plot title, left and right y-axis, and x-axis
   !     NFLD   - number of fields for each option
   !     LENT   - total length of titles required for each option
   !     LFLD   - length of each field for each option
   !     BLEN   - length of each row of a title or axis
   !     BROW   - number of rows for each title or axis
   !     BLOC   - location of the title in the screen buffer
   !              0 indicates that title not included for the option

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +

   DATA sgrp/101, 102, 103, 104, 105, 106/
   DATA nfld/5, 9, 11, 7, 7, 9/
   DATA lent/312, 360, 438, 390, 390, 468/
   DATA lfld/3*78, 2*39, 6*0, 3*78, 2*39, 4*12, 2*0, 3*78, 2*39, 2*39, 4*12, 3*78, 2*39, 2*39, &
         & 4*0, 3*78, 2*39, 2*39, 4*0, 3*78, 2*39, 2*39, 2*39, 2*0/
   !                 title, left, aux, right, x
   DATA blen/78, 39, 12, 39, 39/
   DATA brow/3, 2, 4, 2, 2/
   DATA blnt/240, 80, 80, 80, 80/
   DATA bloc/1, 235, 0, 0, 0, 1, 235, 313, 0, 0, 1, 235, 391, 313, 0, 1, 235, 0, 313, 0, 1, 235, &
         & 0, 0, 313, 1, 235, 0, 313, 391/

   !     + + + END SPECIFICATIONS + + +

   !     get option for axis to determine required titles
   CALL optnax(XType, YType, ALen, opt)
   !       unknown option, default to most fields
   IF (opt < 1 .OR. opt > 6) opt = 3
   !     clean out titles buffer
   blnk = " "
   CALL zipc(lent(5), blnk, titles)
   Loop_1_1: DO

      !       stuff current titles into titles buffer, as appropriate
      !       always include plot title and left axis title
      CALL pltiti(bloc(1, opt), brow(1), blen(1), blnt(1), TItl, titles)
      CALL pltiti(bloc(2, opt), brow(2), blen(2), blnt(2), YLabl, titles)
      !       include other titles as appropriate for the option
      !         auxilary axis included
      IF (bloc(3, opt)/=0) CALL pltiti(bloc(3, opt), brow(3), blen(3), blnt(3), YAlabl, titles)
      !         right axis included
      IF (bloc(4, opt)/=0) CALL pltiti(bloc(4, opt), brow(4), blen(4), blnt(4), YXlabl, titles)
      !         x-axis include
      IF (bloc(5, opt)/=0) CALL pltiti(bloc(5, opt), brow(5), blen(5), blnt(5), XLabl, titles)

      !       initialize the question and fill in titles
      lpth = 1
      CALL zwnsop(lpth, Wndnam)
      CALL q1init(Messfl, Sclu, sgrp(opt))
      CALL qsetct(nfld(opt), lfld(1, opt), lent(opt), titles)

      !       edit the screen
      CALL q1edit(rtcmnd)
      !       re-set titles if user OOPSed
      IF (rtcmnd/=-1) THEN

         IF (rtcmnd == 1) THEN
            !       user "Accept"ed screen, get values
            CALL qgetct(nfld(opt), lfld(1, opt), lent(opt), titles)
            !       always include plot title and left axis title
            CALL pltito(bloc(1, opt), brow(1), blen(1), blnt(1), titles, TItl)
            CALL pltito(bloc(2, opt), brow(2), blen(2), blnt(2), titles, YLabl)
            !       retrieve other titles as appropriate for the option
            !         auxilary axis included
            IF (bloc(3, opt)/=0) CALL pltito(bloc(3, opt), brow(3), blen(3), blnt(3), titles, &
                  & YAlabl)
            !         right axis included
            IF (bloc(4, opt)/=0) CALL pltito(bloc(4, opt), brow(4), blen(4), blnt(4), titles, &
                  & YXlabl)
            !         x-axis include
            IF (bloc(5, opt)/=0) CALL pltito(bloc(5, opt), brow(5), blen(5), blnt(5), titles, &
                  & XLabl)
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE pinttl


SUBROUTINE pinspc(Messfl, Sclu, Wndnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(3) :: Wndnam
   EXTERNAL pinctm, pincxy
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine is called from PROPLT and will allow the user to
   !     input or modify the specifications for each curve including
   !     line type, symbol, pattern, color, and labels for the legend.
   !     Mean or point is included if the plot is a time-series.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WNDNAM - window name

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (XType == 0) THEN
      !       time series plot
      CALL pinctm(Messfl, Sclu, Wndnam)
   ELSE
      !       x-y plot
      CALL pincxy(Messfl, Sclu, Wndnam)
   END IF

END SUBROUTINE pinspc


SUBROUTINE pinctm(Messfl, Sclu, Wndnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'CPLOT.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Wndnam
   !
   ! Local variable declarations
   !
   INTEGER :: again, flgan, flgay, flgls, flgrn, flgry, flgvt, i, ic, init, iret, iwrt, j, k, l, &
         & lpth, m, resp, scle, sgrp, type
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(80, TSMAX) :: buff
   INTEGER, DIMENSION(7, 3, TSMAX) :: idum
   INTEGER, SAVE :: l1, l20, l80, maxl, scnfg
   INTEGER, DIMENSION(1, TSMAX) :: ld
   CHARACTER(1), DIMENSION(20), SAVE :: ov
   REAL, DIMENSION(1, TSMAX) :: r
   EXTERNAL chrchr, pmxcnw, q1edit, q1init, qgetco, qrescx, qresp, qsetco, scalem, zgtret, zipc, &
         & zmnsst, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Allows user to input or modify the specifications for each curve
   !     in a time series plot, including line type, symbol, pattern, color,
   !     mean or point, and labels for the legend.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WNDNAM - KEYSTROKES

   !     + + + PARAMETERS

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA l1, l20, l80, maxl, scnfg, blnk/1, 20, 80, 10, 1, " "/
   DATA ov/"O", "n", "l", "y", " ", "v", "a", "r", "i", "a", "b", "l", "e", " ", " ", " ", " ", &
         &" ", " ", " "/

   !     + + + END SPECIFICATIONS + + +

   !       legend, line type, color, symbol, shade, mean/point, which axis
   100 NCrv = NVar
   DO k = 1, NVar
      !         legend
      CALL zipc(l80, blnk, buff(1, k))
      DO i = 1, 20
         j = i + 42
         LBc(i, k) = LBv(i, k)
         buff(j, k) = LBc(i, k)
      END DO

      idum(1, 1, k) = LNtyp(k) + 1
      idum(2, 1, k) = COlor(k) + 1
      idum(3, 1, k) = SYmbl(k) + 1
      idum(4, 1, k) = PAttrn(k) + 1
      m = DType(k)
      IF (m < 1 .OR. m > 2) m = 1
      idum(5, 1, k) = m
      m = WHich(k)
      IF (m < 1 .OR. m > 3) m = 1
      idum(6, 1, k) = m
   END DO
   Loop_1_1: DO

      lpth = 1
      CALL zwnsop(lpth, Wndnam)
      IF (NVar == 1) THEN
         !           only 1 curve, use prm1 screen (don't need axis & legend)
         ic = 5
         sgrp = 20
         CALL q1init(Messfl, Sclu, sgrp)
         CALL qsetco(ic, idum)
         CALL q1edit(iret)
         CALL qgetco(ic, idum)
      ELSE
         !           more than 1 curve, use prm2 table screen
         ic = 7
         sgrp = 21
         CALL qrescx(Messfl, Sclu, sgrp, l1, l1, ic, NVar, scnfg, ld, r, idum, buff)
         CALL zgtret(iret)
      END IF
      IF (iret == -1) THEN
         !           "Oops", try again
         again = 2
      ELSE IF (iret/=1) THEN
         !           probably "Prev" (2), back to Modify menu
         again = 0
      ELSE
         !           user wants to continue, initialize flags
         flgvt = 0
         flgls = 0
         flgay = 1
         flgan = 0
         flgry = 1
         flgrn = 0
         DO k = 1, NVar
            !             convert sequence numbers to match TERM.DAT file
            LNtyp(k) = idum(1, 1, k) - 1
            COlor(k) = idum(2, 1, k) - 1
            SYmbl(k) = idum(3, 1, k) - 1
            PAttrn(k) = idum(4, 1, k) - 1
            DType(k) = idum(5, 1, k)
            IF (NVar > 1) THEN
               WHich(k) = idum(6, 1, k)
               IF (WHich(k) == 1) THEN
                  !                 left y-axis
                  TRansf(k) = YType(1)
               ELSE IF (WHich(k) == 2) THEN
                  !                 right y-axis
                  TRansf(k) = YType(2)
               ELSE IF (WHich(k) == 3) THEN
                  !                 auxiliary axis, always arith
                  TRansf(k) = 1
               END IF
               DO i = 1, 20
                  !                 legend
                  j = i - 1 + idum(7, 2, k)
                  LBv(i, k) = buff(j, k)
                  LBc(i, k) = buff(j, k)
               END DO
            ELSE
               !               one variable
               WHich(1) = 1
               TRansf(1) = YType(1)
               CALL chrchr(l20, ov, LBv)
            END IF
            !             set up type of curve
            IF (CType(k)/=5) THEN
               !               not variable time
               IF (NVar > 1) THEN
                  IF (WHich(k) == 3) THEN
                     !                   for auxilary axis
                     IF (PAttrn(k) == 1) THEN
                        CType(k) = 4
                     ELSE
                        CType(k) = 3
                     END IF
                  ELSE IF (PAttrn(k) == 1) THEN
                     !                   bar graph on main axes
                     CType(k) = 2
                  ELSE
                     !                   regular plot with lines or symbols
                     CType(k) = 1
                  END IF
               ELSE IF (PAttrn(k) == 1) THEN
                  !                   bar graph on main axes
                  CType(1) = 2
               ELSE
                  !                   regular plot with lines or symbols
                  CType(1) = 1
               END IF
               !               variable time
            ELSE IF (WHich(k) == 3) THEN
               !                 variable time can only be plotted on main plot
               flgvt = 1
               WHich(k) = 1
               CType(k) = 1
            END IF
            !             check that values for curve K are ok
            !               no line or symbol drawn
            IF (LNtyp(k) == 0 .AND. SYmbl(k) == 0) flgls = 1
            IF (WHich(k) == 3) THEN
               !               there is a variable for the auxilary axis
               flgay = 0
               !                 aux not selected, REVISE TITLES before PLOTTING.
               IF (ALen < 0.001) flgan = 1
            ELSE IF (WHich(k) == 2) THEN
               !               there is a variable for the right y-axis
               flgry = 0
               !                 right y-axis not previously selected
               IF (YType(2) < 1) flgrn = 1
            END IF
         END DO
         !           check for warning and error flags
         init = 1
         iwrt = -1
         lpth = 1
         CALL zwnsop(lpth, Wndnam)
         IF (flgvt == 1) THEN
            !             variable time can only be plotted on main plot
            sgrp = 30
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            CALL zmnsst
            init = 0
         END IF
         IF (flgls == 1) THEN
            !             no line or symbol drawn
            sgrp = 31
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            CALL zmnsst
            init = 0
         END IF
         IF (flgay == 1 .AND. ALen > 0.001) THEN
            !             aux axis selected, but no variables
            sgrp = 32
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            CALL zmnsst
            init = 0
         END IF
         IF (flgan == 1) THEN
            !             variable for aux axis, but not previously selected
            sgrp = 33
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            CALL zmnsst
            init = 0
         END IF
         IF (flgry == 1 .AND. YType(2) > 0) THEN
            !             right y-axis selected, but no variable
            sgrp = 34
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            CALL zmnsst
            init = 0
         END IF
         IF (flgrn == 1) THEN
            !             variable for right y, but not previously selected
            sgrp = 35
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            CALL zmnsst
            init = 0
         END IF
         IF (init == 0) THEN
            !             does the user want to 1-change curves 2-accept defaults
            sgrp = 36
            resp = 2
            CALL qresp(Messfl, Sclu, sgrp, resp)
            IF (resp == 1) THEN
               !               look at curves window again
               again = 1
            ELSE
               !               go with defaults
               IF (flgay == 1 .AND. ALen > 0.001) THEN
                  !                 don't include aux axis
                  ALen = 0.0
               ELSE IF (flgan == 1) THEN
                  !                 do include aux axis
                  ALen = 1.0
                  type = 1
                  scle = 3
                  CALL scalem(type, scle, NVar, WHich, YMin, YMax, PLmn(3), PLmx(3))
                  TIcs(3) = 2
               END IF
               IF (flgry == 1) THEN
                  !                 don't include right y-axis
                  YType(2) = 0
               ELSE IF (flgrn == 1) THEN
                  !                 do include an arithmetic right y-axis
                  YType(2) = 1
                  scle = 2
                  CALL scalem(YType(2), scle, NVar, WHich, YMin, YMax, PLmn(2), PLmx(2))
                  TIcs(2) = 10
               END IF
               again = 0
            END IF
         ELSE
            !             no warning or error messages
            again = 0
         END IF
      END IF
      IF (again/=2) THEN
         IF (again/=1) EXIT Loop_1_1
         GOTO 100
      END IF
   END DO Loop_1_1

END SUBROUTINE pinctm


SUBROUTINE pincxy(Messfl, Sclu, Wndnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'CPLOT.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Wndnam
   !
   ! Local variable declarations
   !
   INTEGER :: again, c, i, iret, j, k, k1, k2, l, lpth, lstat, m, olen, sgrp
   CHARACTER(78) :: b78, c78
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(80, TSMAX) :: buff
   INTEGER, DIMENSION(5, 3, TSMAX) :: idum5
   INTEGER, SAVE :: just, l0, l1, l2, l20, l3, l40, l78, l8, l80, scnfg
   INTEGER, DIMENSION(2, TSMAX) :: nx
   REAL, DIMENSION(2, TSMAX) :: r
   EXTERNAL carvar, chrchr, intchr, q1edit, q1init, qgeti, qgtcob, qrescx, qrespi, qseti, qstcob, &
         & zgtret, zipc, zquiet, zstadd, zstadq, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Allows user to input or mofdify the specifications for each curve
   !     in an x-y plot, including line type, symbol, pattern, color, and
   !     labels for the legend.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WNDNAM - keystrokes

   !      + + + PARAMETERS

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA scnfg, just, blnk/1, 0, " "/
   DATA l0, l1, l2, l3, l8, l20, l40, l78, l80/0, 1, 2, 3, 8, 20, 40, 78, 80/

   !     + + + END SPECIFICATIONS + + +

   IF (NCrv == 0) THEN
      !       Number of curves?
      sgrp = 40
      lpth = 1
      CALL zwnsop(lpth, Wndnam)
      CALL qrespi(Messfl, Sclu, sgrp, NCrv)
   END IF

   !       variable on which axes not known, create status block
   100 lstat = 0
   l = 1
   DO j = 1, NVar
      IF (mod(j, 2) == 0) THEN
         k1 = 40
         k2 = 54
      ELSE
         k1 = 1
         k2 = 14
      END IF
      CALL zipc(l40, blnk, buff(k1, 1))
      CALL intchr(j, l8, just, olen, buff(k1, 1))
      CALL chrchr(l20, LBv(1, j), buff(k2, 1))
      CALL carvar(l78, buff, l78, c78)
      IF (j > 10) THEN
         !           do nothing
         l = 10
      ELSE IF (j == NVar .OR. j == 10) THEN
         CALL zstadd(l, c78)
      ELSE IF (mod(j, 2) == 0) THEN
         CALL zstadq(l, c78, l0)
         l = l + 1
      END IF
   END DO
   lstat = l

   !       # x-axis,# y-axis, left or right, line type, color,
   !       symbol, legend
   DO k = 1, NCrv
      CALL zipc(l80, blnk, buff(1, k))
      !         set which variable for which axis
      !           not defined, set to defaults
      IF (WChvr(1, k) < 0 .OR. WChvr(1, k) > TSMAX) WChvr(1, k) = 1
      !           not defined, set to defaults
      IF (WChvr(2, k) < 0 .OR. WChvr(2, k) > TSMAX) WChvr(2, k) = 2
      nx(1, k) = WChvr(2, k)
      nx(2, k) = WChvr(1, k)

      IF (WHich(WChvr(1, k)) == 2) THEN
         !           right y-axis
         idum5(1, 1, k) = 2
      ELSE
         !           left y-axis
         idum5(1, 1, k) = 1
      END IF
      CALL chrchr(l20, LBc(1, k), buff(43, k))
      idum5(2, 1, k) = LNtyp(k) + 1
      idum5(3, 1, k) = COlor(k) + 1
      idum5(4, 1, k) = SYmbl(k) + 1
   END DO
   Loop_1_1: DO

      lpth = 1
      CALL zwnsop(lpth, Wndnam)
      IF (NCrv == 1) THEN
         !           only 1 curve, use prm1 screen
         sgrp = 41
         CALL q1init(Messfl, Sclu, sgrp)
         CALL qseti(l2, nx)
         CALL qstcob(l1, l1, idum5(2, 1, 1))
         CALL qstcob(l1, l2, idum5(3, 1, 1))
         CALL qstcob(l1, l3, idum5(4, 1, 1))
         CALL q1edit(iret)
         IF (iret == 1) THEN
            CALL qgeti(l2, nx)
            CALL qgtcob(l1, l1, idum5(2, 1, 1))
            CALL qgtcob(l1, l2, idum5(3, 1, 1))
            CALL qgtcob(l1, l3, idum5(4, 1, 1))
         END IF
      ELSE
         !         more than 1 curve, use prm2 table screen
         i = 2
         c = 5
         sgrp = 42
         CALL qrescx(Messfl, Sclu, sgrp, i, l1, c, NCrv, scnfg, nx, r, idum5, buff)
         !           get user exit command
         CALL zgtret(iret)
      END IF
      IF (iret == -1) THEN
         !           "Oops", try again
         again = 2
      ELSE IF (iret/=1) THEN
         !           probably "Prev" (2), back to Modify menu
         again = 0
      ELSE
         !           user wants to continue
         again = 0
         DO k = 1, NCrv
            !             L= variable # for x-axis,
            !             M = variable # for y-axis
            WChvr(2, k) = nx(1, k)
            WChvr(1, k) = nx(2, k)
            l = WChvr(2, k)
            m = WChvr(1, k)
            WHich(l) = 4
            TRansf(WChvr(2, k)) = XType
            IF (idum5(1, 1, k) == 1) THEN
               !               left y-axis
               WHich(m) = 1
               TRansf(WChvr(1, k)) = YType(1)
            ELSE
               !               right y-axis
               WHich(m) = 2
               TRansf(WChvr(1, k)) = YType(2)
            END IF
            LNtyp(k) = idum5(2, 1, k) - 1
            COlor(k) = idum5(3, 1, k) - 1
            SYmbl(k) = idum5(4, 1, k) - 1
            CType(k) = 6

            !               uses curve names
            IF (NCrv > 1) CALL chrchr(l20, buff(43, k), LBc(1, k))
         END DO

         IF (lstat > 0) THEN
            !             delete status block
            CALL zipc(l78, blnk, b78)
            DO i = 1, lstat
               CALL zstadq(i, b78, l0)
            END DO
            CALL zquiet
         END IF
      END IF
      IF (again/=2) THEN
         !       go to 100 is here to allow for later addion of checking kmf
         !       such as checking that a curve has a line type or a symbol.
         IF (again/=1) EXIT Loop_1_1
         GOTO 100
      END IF
   END DO Loop_1_1

END SUBROUTINE pincxy


SUBROUTINE pinscl(Messfl, Sclu, Wndnam)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: OPTS = 6
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Wndnam
   !
   ! Local variable declarations
   !
   INTEGER :: again, cbas, k, l, len, lpth, opt, rtcmnd, type
   CHARACTER(1), SAVE :: blnk
   INTEGER, DIMENSION(12, OPTS), SAVE :: bloc
   CHARACTER(1), DIMENSION(60) :: bufa
   INTEGER, DIMENSION(4) :: bufc
   INTEGER, DIMENSION(3) :: bufi
   REAL, DIMENSION(12) :: bufr, rdef, rmax, rmin
   INTEGER, DIMENSION(3), SAVE :: clen, idef, imax, imin
   REAL(KIND=REAL64), DIMENSION(1), SAVE :: ddef, dmax, dmin
   CHARACTER(20), DIMENSION(3), SAVE :: descx
   CHARACTER(20), DIMENSION(2, 3), SAVE :: descy
   INTEGER, SAVE :: dnum, len20
   INTEGER, DIMENSION(OPTS), SAVE :: lenb, lenc, lenr, lent, lnal, lnan, nfld, sgrp
   REAL, DIMENSION(4) :: mmax, mmin
   INTEGER, DIMENSION(8, OPTS), SAVE :: pos
   INTEGER, DIMENSION(22, OPTS), SAVE :: uccnt, ustrln, vlinfg
   INTEGER, DIMENSION(7, OPTS), SAVE :: ucdef
   CHARACTER(1), DIMENSION(960) :: urspst
   CHARACTER(48), SAVE :: vbad
   EXTERNAL copyi, cvarar, optnax, plscli, q1edit, q1init, qgetco, qgeti, qgetr, qscset, qsetco, &
         & qseti, qsetr, qstctb, scalit, zipc, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Allow the user to set or modify the scales and the action to be
   !     taken if any points will be off the scale.

   !     + + + HISTORY + + +
   !     kmf 01/05/16  force probability x-axis to have symetrical bounds

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WNDNAM - keystrokes

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     OPT    - option for axis included
   !              1 - left                   4 - left & right
   !              2 - left & aux             5 - left & bottom
   !              3 - left, right & aux      6 - left, right & bottom
   !     NFLD   - number of fields for each option (LENT+LENR+LENC)
   !     LENR   - number of real fields for scale and data ranges
   !     LENT   - number of fields for tic marks
   !     LENB   - number of fields for handling off-scale (bad) values
   !     LNAN   - number of fields for axis description
   !     LENC   - total number of character fields (LENB+LNAN)
   !     LNAL   - total number of characters in axis descriptions
   !     BLOC   - location in buffers for scale ranges, tics, and off-scale
   !     POS    - location in buffers for data range and axis descriptions

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA sgrp/111, 112, 113, 114, 115, 116/
   DATA nfld/8, 14, 20, 14, 16, 22/
   DATA lenr/4, 8, 12, 8, 8, 12/
   DATA lent/1, 2, 3, 2, 2, 3/
   DATA lenb/2, 2, 2, 2, 4, 4/
   DATA lnan/1, 2, 3, 2, 2, 3/
   DATA lenc/3, 4, 5, 4, 6, 7/
   DATA lnal/20, 40, 60, 40, 40, 60/
   !                 <--- plmn ----> <--- tics ----> <--- bvalfg -->
   !                 (1) (2) (3) (4) (1) (2) (3) (4) (1) (2) (3) (4)
   DATA bloc/1, 0, 0, 0, 1, 0, 0, 0, 1, 2, 0, 0, 1, 0, 3, 0, 1, 0, 2, 0, 1, 2, 0, 0, 1, 3, 5, 0, &
         & 1, 2, 3, 0, 1, 2, 0, 0, 1, 3, 0, 0, 1, 2, 0, 0, 1, 2, 0, 0, 1, 0, 0, 3, 1, 0, 0, 2, 1, &
         & 2, 3, 4, 1, 3, 0, 5, 1, 2, 0, 3, 1, 2, 3, 4/
   !                 <--- mmin ----> <--- desc ---->
   !                 (1) (2) (3) (4) (1) (2) (3) (4)
   DATA pos/3, 0, 0, 0, 1, 0, 0, 0, 5, 0, 7, 0, 1, 0, 21, 0, 7, 9, 11, 0, 1, 21, 41, 0, 5, 7, 0, &
         & 0, 1, 21, 0, 0, 5, 0, 0, 7, 1, 0, 0, 21, 7, 9, 0, 11, 1, 21, 0, 41/
   DATA imin, imax, idef, dnum, dmin, dmax, ddef/3*0, 3*0, 3*0, 1, 0, 0, 0/
   DATA clen, len20, blnk/3*20, 20, " "/
   DATA descy/"<-- Left-Y arith -->", "<--- Left-Y log --->", "<- Right-Y arith -->", &
         &"<--- Right-Y log -->", "<---- Auxiliary --->", "<---- Auxiliary --->"/
   DATA descx/"<-- X arithmetic -->", "<- X logarithmic -->", "<- X probability -->"/
   DATA vbad/"CLIP  SKIP  ARROW IGNORECLIP  SKIP  ARROW IGNORE"/
   !                  scale  tic  bound  desc range
   DATA vlinfg/2*0, 0, 2*1, 0, 2*0, 14*0, 4*0, 2*0, 2*1, 2*0, 4*0, 8*0, 6*0, 3*0, 2*1, 3*0, 6*0, &
         & 2*0, 4*0, 2*0, 2*1, 2*0, 4*0, 8*0, 4*0, 2*0, 4*1, 2*0, 4*0, 6*0, 6*0, 3*0, 4*1, 3*0, 6*0/
   !                  bound  desc           bound  desc
   DATA ucdef/2*4, 0, 4*0, 2*4, 2*0, 3*0, 2*4, 3*0, 2*0, 2*4, 2*0, 3*0, 4*4, 2*0, 0, 4*4, 3*0/
   !                        bound                 bound
   DATA uccnt/3*0, 2*4, 17*0, 6*0, 2*4, 14*0, 9*0, 2*4, 11*0, 6*0, 2*4, 14*0, 6*0, 4*4, 12*0, 9*0,&
         & 4*4, 9*0/
   !                        bound                 bound
   DATA ustrln/3*0, 2*6, 17*0, 6*0, 2*6, 14*0, 9*0, 2*6, 11*0, 6*0, 2*6, 14*0, 6*0, 4*6, 12*0, &
         & 9*0, 4*6, 9*0/

   !     + + + DEBUG FORMATS + + +
   !3001 format (//,'  <-- pinscl: xtype=', i5,
   !    $         /,'              plmx =', 4f10.2,
   !    $         /,'              plmn =', 4f10.2 )
   !3002 format (   '              plmx =', 4f10.2,
   !    $         /,'              plmn =', 4f10.2 )

   !     + + + END SPECIFICATIONS + + +

   !     get option for axis to determine required scales
   CALL optnax(XType, YType, ALen, opt)

   !     determine minimum and maximum of all curves on axis
   DO l = 1, 4
      IF (bloc(l, opt)/=0) THEN
         !         this axis is include, initialize limits
         mmin(l) = 1.0E10
         mmax(l) = -1.0E10
         DO k = 1, NVar
            IF (WHich(k) == l) THEN
               !             variable K is on axis L
               IF (YMax(k) > mmax(l)) mmax(l) = YMax(k)
               IF (YMin(k) < mmin(l)) mmin(l) = YMin(k)
            END IF
         END DO
      END IF
   END DO
   Loop_1_1: DO

      !       handling for off-scale values (1-clip,2-skip,3-arrow,4-ignore)
      len = 960
      CALL zipc(len, blnk, urspst)
      len = 48
      cbas = 3
      CALL cvarar(len, vbad, len, urspst)
      IF (lenb(opt) == 4) THEN
         !         include left and right bounds
         cbas = 5
         CALL cvarar(len, vbad, len, urspst(len + 1))
      END IF
      CALL copyi(lenb(opt), BValfg, bufc(bloc(9, opt)))

      !       always include left y-axis
      IF (YType(1) == 1) THEN
         !         arithmatic axis, include tic marks
         CALL cvarar(len20, descy(1, 1), len20, bufa(pos(5, opt)))
         bufi(bloc(5, opt)) = TIcs(1)
      ELSE
         !         log axis, tic marks not applicable
         CALL cvarar(len20, descy(2, 1), len20, bufa(pos(5, opt)))
         bufi(bloc(5, opt)) = 0
      END IF
      CALL plscli(YType(1), bloc(5, opt), bloc(1, opt), pos(1, opt), imin, imax, idef, rmin, rmax, &
            & rdef)
      !       calcualte recommended scale
      CALL scalit(YType(1), mmin(1), mmax(1), PLmn(1), PLmx(1))
      !       put recommended scale and actual limits
      bufr(bloc(1, opt)) = PLmn(1)
      bufr(bloc(1, opt) + 1) = PLmx(1)
      bufr(pos(1, opt)) = mmin(1)
      bufr(pos(1, opt) + 1) = mmax(1)

      IF (bloc(2, opt)/=0) THEN
         !         right y-axis is included
         IF (YType(2) == 1) THEN
            !           arithmatic axis, includes tic marks
            CALL cvarar(len20, descy(1, 2), len20, bufa(pos(6, opt)))
            bufi(bloc(6, opt)) = TIcs(2)
         ELSE
            !           log axis, tic marks not applicable
            CALL cvarar(len20, descy(2, 2), len20, bufa(pos(6, opt)))
            bufi(bloc(6, opt)) = 0
         END IF
         CALL plscli(YType(2), bloc(6, opt), bloc(2, opt), pos(2, opt), imin, imax, idef, rmin, &
               rmax,&
               & rdef)
         !         calculate recommended scale
         CALL scalit(YType(2), mmin(2), mmax(2), PLmn(2), PLmx(2))
         !         put recommended scale and actual limits
         bufr(bloc(2, opt)) = PLmn(2)
         bufr(bloc(2, opt) + 1) = PLmx(2)
         bufr(pos(2, opt)) = mmin(2)
         bufr(pos(2, opt) + 1) = mmax(2)
      END IF

      IF (bloc(3, opt)/=0) THEN
         !         auxiliary axis is included, always arithmatic
         CALL cvarar(len20, descy(1, 3), len20, bufa(pos(7, opt)))
         bufi(bloc(7, opt)) = TIcs(3)
         type = 1
         CALL plscli(type, bloc(7, opt), bloc(3, opt), pos(3, opt), imin, imax, idef, rmin, rmax, &
               & rdef)
         !         calculate recommended scale
         CALL scalit(type, mmin(3), mmax(3), PLmn(3), PLmx(3))
         !         put recommended scale and actual limits
         bufr(bloc(3, opt)) = PLmn(3)
         bufr(bloc(3, opt) + 1) = PLmx(3)
         bufr(pos(3, opt)) = mmin(3)
         bufr(pos(3, opt) + 1) = mmax(3)
      END IF

      IF (bloc(4, opt)/=0) THEN
         !         x axis is included
         IF (XType == 1) THEN
            !           arithmatic axis, includes tic marks
            CALL cvarar(len20, descx(1), len20, bufa(pos(8, opt)))
            bufi(bloc(8, opt)) = TIcs(4)
         ELSE IF (XType == 2) THEN
            !           log axis, tic marks not applicable
            CALL cvarar(len20, descx(2), len20, bufa(pos(8, opt)))
            bufi(bloc(8, opt)) = 0
         ELSE
            !           assume probability axis, tic marks not applicable
            CALL cvarar(len20, descx(3), len20, bufa(pos(8, opt)))
            bufi(bloc(8, opt)) = 0
         END IF
         CALL plscli(XType, bloc(8, opt), bloc(4, opt), pos(4, opt), imin, imax, idef, rmin, rmax, &
               & rdef)
         !         calculate recommended scale
         CALL scalit(XType, mmin(4), mmax(4), PLmn(4), PLmx(4))
         !         put recommended scale and actual limits
         bufr(bloc(4, opt)) = PLmn(4)
         bufr(bloc(4, opt) + 1) = PLmx(4)
         bufr(pos(4, opt)) = mmin(4)
         bufr(pos(4, opt) + 1) = mmax(4)
      END IF

      !       set the valid min, max, def for the responses
      lpth = 1
      CALL zwnsop(lpth, Wndnam)
      CALL qscset(lent(opt), lenr(opt), dnum, lenc(opt), nfld(opt), imin, imax, idef, rmin, rmax, &
            & rdef, dmin, dmax, ddef, vlinfg(1, opt), uccnt(1, opt), ucdef(1, opt), ustrln(1, opt)&
            & , urspst)

      !       initialize question and fill in current values
      CALL q1init(Messfl, Sclu, sgrp(opt))
      CALL qsetr(lenr(opt), bufr)
      CALL qseti(lent(opt), bufi)
      CALL qsetco(lenb(opt), bufc)
      CALL qstctb(lnan(opt), clen, lnal(opt), cbas, bufa(pos(5, opt)))

      !       edit the screen
      CALL q1edit(rtcmnd)

      IF (rtcmnd == -1) THEN
         !         user "Oops"ed, try again
         again = 1
      ELSE IF (rtcmnd == 1) THEN
         !         user "Accept"ed screen, get user's responses
         CALL qgetr(lenr(opt), bufr)
         CALL qgeti(lent(opt), bufi)
         CALL qgetco(lenb(opt), bufc)

         !         handling for off-scale (bad) values
         CALL copyi(lenb(opt), bufc(bloc(9, opt)), BValfg)
         !         left y-axis is always included
         TIcs(1) = bufi(bloc(5, opt))
         PLmn(1) = bufr(bloc(1, opt))
         PLmx(1) = bufr(bloc(1, opt) + 1)

         IF (bloc(2, opt)/=0) THEN
            !           right y-axis is included
            TIcs(2) = bufi(bloc(6, opt))
            PLmn(2) = bufr(bloc(2, opt))
            PLmx(2) = bufr(bloc(2, opt) + 1)
         END IF

         IF (bloc(3, opt)/=0) THEN
            !           auxiliary axis is included
            TIcs(3) = bufi(bloc(7, opt))
            PLmn(3) = bufr(bloc(3, opt))
            PLmx(3) = bufr(bloc(3, opt) + 1)
         END IF

         IF (XType > 0) THEN
            !           x axis is include
            TIcs(4) = bufi(bloc(8, opt))
            PLmn(4) = bufr(bloc(4, opt))
            PLmx(4) = bufr(bloc(4, opt) + 1)
            IF (XType > 2) THEN
               !kmf          probability, force limits to be symetrical
               !             write (99,3001) xtype, plmx, plmn
               IF (abs(abs(PLmx(4)) - abs(PLmn(4))) > 0.0001) THEN
                  PLmx(4) = max(abs(PLmx(4)), abs(PLmn(4)))
                  PLmn(4) = -PLmx(4)
                  !               write (99,3002) plmx, plmn
               END IF
            END IF
            !kmf        end addition May 16, 2001 kmf
         END IF
         again = 0
      ELSE
         !         user did not "Accept" or "Oops", probably "Prev"
         again = 0
      END IF
      IF (again/=1) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE pinscl


SUBROUTINE pinexa(Messfl, Sclu, Wndnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Wndnam
   !
   ! Local variable declarations
   !
   INTEGER :: again, iret, lgdopt, lpth, nl, opt, resp, sgrp
   INTEGER, DIMENSION(2) :: idum
   INTEGER, SAVE :: l1, l2, l4, lmax
   INTEGER, DIMENSION(2), SAVE :: ll
   REAL, DIMENSION(2) :: rdum, tlclgd
   EXTERNAL prntxt, q1edit, q1init, qgetco, qgetct, qgeti, qgetr, qresp, qsetco, qsetct, qseti, &
         & qsetr, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine contains the Extra options to allow the user to add
   !     a block of text to a plot, positon the legend on the plot, and
   !     designate a window to be blanked out so that text can be written
   !     to the plot.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WNDNAM - keystrokes

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA l1, l2, l4, lmax, ll/1, 2, 4, 120, 60, 60/

   !     + + + END SPECIFICATIONS + + +

   !       Extra option: 1-return,2-text,3-legend,4-blanking
   100 lpth = 1
   CALL zwnsop(lpth, Wndnam)
   IF (XType > 0 .AND. NCrv > 1) THEN
      !         not time plot, include all options
      sgrp = 70
      CALL qresp(Messfl, Sclu, sgrp, resp)
      opt = resp
   ELSE IF (NCrv > 1 .AND. XType == 0) THEN
      !         time plot, include options 1, 2, and 3, but no blanking
      sgrp = 71
      CALL qresp(Messfl, Sclu, sgrp, resp)
      opt = resp
   ELSE IF (NCrv <= 1 .AND. XType == 1) THEN
      !         include options 1, 2, and 4, but no legend
      sgrp = 72
      CALL qresp(Messfl, Sclu, sgrp, resp)
      opt = resp
      IF (opt == 3) opt = 4
   ELSE IF (NCrv <= 1 .AND. XType == 0) THEN
      !         include options 1 and 2, but no legend or blanking
      sgrp = 73
      CALL qresp(Messfl, Sclu, sgrp, opt)
      opt = resp
   END IF
   IF (opt == 2) THEN
      Loop_1_1: DO
         !           adding text, get location and text
         rdum(1) = FXt
         rdum(2) = FYt
         idum(1) = CPr
         IF (CPr/=0) THEN
            idum(2) = NChr / CPr
         ELSE
            idum(2) = -999
         END IF
         sgrp = 75
         lpth = 1
         CALL zwnsop(lpth, Wndnam)
         CALL q1init(Messfl, Sclu, sgrp)
         CALL qsetr(l2, rdum)
         CALL qseti(l2, idum)
         CALL qsetct(l2, ll, lmax, CTxt)
         CALL q1edit(iret)
         IF (iret == -1) THEN
            !             "Oops", try again
            again = 1
         ELSE IF (iret == 1) THEN
            !             user wants the values
            CALL qgetr(l2, rdum)
            CALL qgeti(l2, idum)
            nl = idum(2)
            CPr = idum(1)
            NChr = nl * CPr
            FXt = rdum(1)
            FYt = rdum(2)
            CALL qgetct(l2, ll, lmax, CTxt)
            !             now check it out
            IF (NChr > lmax) THEN
               !               too many characters, maximum is 120
               sgrp = 76
               lpth = 1
               CALL zwnsop(lpth, Wndnam)
               CALL prntxt(Messfl, Sclu, sgrp)
               again = 1
            END IF
         ELSE
            !             assume "Prev"ious
            again = 0
         END IF
         IF (again/=1) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE IF (opt == 3) THEN
      Loop_1_2: DO
         !         set location of legend
         IF (LOclgd(1) < -1.9) THEN
            !             legend not to be used so set to default
            tlclgd(1) = 0.05
            tlclgd(2) = 0.95
            lgdopt = 3
         ELSE IF (LOclgd(1) < -0.999) THEN
            !             use default legend
            tlclgd(1) = 0.05
            tlclgd(2) = 0.95
            lgdopt = 2
         ELSE
            !             use current values
            tlclgd(1) = LOclgd(1)
            tlclgd(2) = LOclgd(2)
            IF (abs(tlclgd(1) - 0.05) < 0.0001 .AND. abs(tlclgd(2) - 0.95) < 0.0001) THEN
               !               must be default
               lgdopt = 2
            ELSE
               !               must be custom
               lgdopt = 1
            END IF
         END IF
         sgrp = 77
         lpth = 1
         CALL zwnsop(lpth, Wndnam)
         CALL q1init(Messfl, Sclu, sgrp)
         CALL qsetr(l2, tlclgd)
         CALL qsetco(l1, [lgdopt])
         CALL q1edit(iret)
         IF (iret == -1) THEN
            !             "Oops", try again
            again = 1
         ELSE IF (iret == 1) THEN
            !             user wants the values
            CALL qgetco(l1, [lgdopt])
            IF (lgdopt == 1) THEN
               !               custom
               CALL qgetr(l2, LOclgd)
            ELSE IF (lgdopt == 2) THEN
               !               default
               LOclgd(1) = 0.05
               LOclgd(2) = 0.95
            ELSE
               !               no legend
               LOclgd(1) = -2.0
               LOclgd(2) = -2.0
            END IF
            again = 0
         ELSE
            !             assume "Prev"ious
            again = 0
         END IF
         IF (again/=1) EXIT Loop_1_2
      END DO Loop_1_2
   ELSE IF (opt == 4) THEN
      Loop_1_3: DO
         !         define window for blanking
         sgrp = 78
         lpth = 1
         CALL zwnsop(lpth, Wndnam)
         CALL q1init(Messfl, Sclu, sgrp)
         CALL qsetr(l4, BLnkit)
         CALL q1edit(iret)
         IF (iret == -1) THEN
            !             "Oops", try again
            again = 1
         ELSE IF (iret == 1) THEN
            !             user wants the values
            CALL qgetr(l4, BLnkit)
            again = 0
         ELSE
            !             assume "Prev"ious
            again = 0
         END IF
         IF (again/=1) EXIT Loop_1_3
      END DO Loop_1_3
   END IF
   IF (opt/=1) GOTO 100

END SUBROUTINE pinexa


SUBROUTINE pinsiz(Messfl, Sclu, Wndnam, Wndw)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Wndnam
   INTEGER, INTENT(OUT) :: Wndw
   !
   ! Local variable declarations
   !
   INTEGER :: again, cpt, init, ir, iret, iwrt, k, l, lpth, nlt, nlx, nly, resp, rflg, sgrp
   INTEGER, SAVE :: l1, l240, l4, l80, maxl
   CHARACTER(1), DIMENSION(1), SAVE :: nxtlne
   REAL, DIMENSION(4) :: oldwnd
   REAL, DIMENSION(8) :: rdum
   INTEGER, EXTERNAL :: strfnd
   REAL :: temp, ymlen
   EXTERNAL anprgt, copyr, pmxcnw, q1edit, q1init, qgetr, qresp, qsetr, sizaxe, zmnsst, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine is called from PROPLT and will allow the user to
   !     modify page size, axis lengths, location of origin, and
   !     letter sizes and checks that the sizes are reasonable.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WNDNAM - keystrokes
   !     WNDW   - flag for change in size of graphics window
   !              0 - no change
   !              1 - changed, need to close and reopen workstatio

   !     + + + PARAMETERS + + +

   !     + + + COMMOMS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     DATA INITIALIZATIONS
   DATA l1, l4, l80, l240, nxtlne, maxl/1, 4, 80, 240, "&", 10/

   !     + + + END SPECIFICATIONS + + +

   IF (XLen <= 0.0) THEN
      !       compute default sizes if XLEN not set
      nlt = 1
      nly = 1
      nlx = 1
      k = strfnd(l240, TItl, l1, nxtlne)
      IF (k > 0) nlt = nlt + 1
      k = strfnd(l240 - k, TItl(k + 1), l1, nxtlne)
      IF (k > 0) nlt = nlt + 1
      k = strfnd(l80, YXlabl, l1, nxtlne)
      IF (k > 0) nlx = nlx + 1
      k = strfnd(l80, YLabl, l1, nxtlne)
      IF (k > 0) nly = nly + 1
      CALL sizaxe(XPage, YPage, NCrv, CType, YType, nlt, nlx, nly, XLen, YLen, SIzel, XPhys, &
            & YPhys)
   END IF

   CALL copyr(l4, XWinlc, oldwnd)
   Wndw = 0
   !       Get axes length, letter size and location of origin.
   100 rflg = 0
   rdum(1) = YPage
   rdum(2) = XPage
   rdum(3) = YLen
   rdum(4) = XLen
   rdum(7) = SIzel
   rdum(5) = YPhys
   rdum(6) = XPhys
   rdum(8) = ALen
   Loop_1_2: DO
      again = 0
      IF (ALen > 0.0001) THEN
         !           include auxilary axis
         ir = 8
         sgrp = 80
      ELSE
         !           don't include aux axis
         ir = 7
         sgrp = 81
      END IF
      lpth = 1
      CALL zwnsop(lpth, Wndnam)
      CALL q1init(Messfl, Sclu, sgrp)
      CALL qsetr(ir, rdum)
      CALL q1edit(iret)
      IF (iret == -1) THEN
         !           user "Oops"ed, try again
         again = 1
      ELSE IF (iret/=1) THEN
         !           user wants out and back to "Prev"
         again = 0
      ELSE
         !           user has accepted, get the values
         CALL qgetr(ir, rdum)
         YPage = rdum(1)
         XPage = rdum(2)
         YLen = rdum(3)
         XLen = rdum(4)
         SIzel = rdum(7)
         YPhys = rdum(5)
         XPhys = rdum(6)
         IF (ALen > 0.0001) ALen = rdum(8)
         !           check that values are ok
         init = 1
         iwrt = -1
         rflg = 0
         lpth = 1
         CALL zwnsop(lpth, Wndnam)
         IF (YLen + YPhys > YPage) THEN
            !             Origin plus y-axis length too big
            sgrp = 82
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            init = -1
            rflg = 1
         END IF
         IF (XLen + XPhys > XPage) THEN
            !             Origin plus x-axis length too big
            sgrp = 83
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            init = -1
            rflg = 1
         END IF
         !           estimate space required for y-axis label
         ymlen = YPage - 1.0 - 10.0 * SIzel
         DO k = 1, NCrv
            !             account for aux axis if appropriate
            IF (CType(k) == 3) ymlen = YPage - ALen - 1.5 * SIzel
         END DO
         IF (SIzel * 40.0 > ymlen) THEN
            !             letter size may be too big for y-axis
            sgrp = 84
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            init = -1
         END IF
         IF (ALen > 0.0001) THEN
            !             check number of tics against aux  axis length
            temp = 2.0 * SIzel * real(TIcs(3))
            IF (temp > ALen) THEN
               !               letter size to big for # of tics, reduce size or # tics
               sgrp = 85
               CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
               init = -1
            END IF
         END IF
         !           any problems or warnings?
         IF (rflg == 1) THEN
            !             problems with axis lengths must be fixed
            sgrp = 86
            iwrt = 0
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            again = 1
         ELSE IF (init/=1) THEN
            !             letter size problems fix them 1-no, 2-yes
            sgrp = 87
            resp = 1
            CALL zmnsst
            CALL qresp(Messfl, Sclu, sgrp, resp)
            IF (resp == 1) THEN
               !               no, don't fix letters
               again = 0
               iret = 1
            ELSE
               !               yes, fix letter size
               again = 1
            END IF
         END IF
      END IF
      IF (again/=1) THEN

         IF (iret == 1) THEN
            !         set window position if running under X11
            CALL anprgt(l1, cpt)
            IF (cpt == 5 .AND. DEvcod == 1100) THEN
               Loop_2_1: DO
                  sgrp = 90
                  lpth = 1
                  CALL zwnsop(lpth, Wndnam)
                  CALL q1init(Messfl, Sclu, sgrp)
                  CALL qsetr(l4, XWinlc)
                  CALL q1edit(iret)
                  IF (iret == -1) THEN
                     !               "Oops", try again
                     again = 1
                  ELSE IF (iret == 1) THEN
                     !               make the change
                     CALL qgetr(l4, XWinlc)
                     again = 0
                  ELSE
                     !               "Prev" or unknown, presume "Prev"
                     again = 2
                  END IF
                  IF (again/=1) EXIT Loop_2_1
               END DO Loop_2_1
            END IF
         END IF
         IF (again == 2) GOTO 100

         !     check for change in location of graphics window
         DO k = 1, 4
            IF (abs(XWinlc(k) - oldwnd(k)) >= 0.0001) Wndw = 1
         END DO
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE pinsiz


SUBROUTINE psetup(Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: wsid
   EXTERNAL pstupw
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine, called by DOPLOT, does the level one and two
   !     calls for GKS to set the scales, establish the plotting space,
   !     set the origin, and allow the axes to be labeled by special
   !     routines.  The information is read from the users TERM.DAT file
   !     (or uses AIDE system defaults) and call the non-AIDE routine
   !     GSTUPW. Assumes the workstation id is 1.

   !     + + + KEYWORDS + + +
   !     GKS

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     RETCOD - return code    0 = everything ok,
   !                             1 = device not setup to plot

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   wsid = 1

   CALL pstupw(wsid, Retcod)

END SUBROUTINE psetup


SUBROUTINE pstupw(Wsid, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wsid
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   REAL :: bcb, bcg, bcr, cb, cg, chsp, chxp, cr, fcb, fcg, fcr, rr
   INTEGER :: bcolor, clrfrc, fcolor, font, i, iblue, ic, ichsp, ichxp, igreen, imet, ired, jr, &
         & prec, prmind
   REAL, DIMENSION(2), SAVE :: blue, green, red
   CHARACTER(8) :: clrstr
   INTEGER, SAVE :: l1
   EXTERNAL anprgt, ggdvcd, ggtgla, gscr, gstupw
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine, called by DOPLOT, does the level one and two
   !     calls for GKS to set the scales, establish the plotting space,
   !     set the origin, and allow the axes to be labeled by special
   !     routines.  The information is read from the users TERM.DAT file
   !     (or uses AIDE system defaults) and call the non-AIDE routine
   !     GSTUPW.

   !     + + + KEYWORDS + + +
   !     GKS

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WSID   - workstation (Xwindow) identification number
   !     RETCOD - return code    0 = everything ok,
   !                             1 = device not setup to plot

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA red, green, blue/0.0, 1.0, 0.0, 1.0, 0.0, 1.0/, l1/1/

   !     + + + END SPECIFICATIONS + + +

   !     find computer type
   prmind = 1
   CALL anprgt(prmind, ic)

   !     Check for meta files
   !     initialize IMET to 0 (no meta files)
   imet = 0
   !       set GKS or CGM meta file code number for Prime
   IF (ic == 2 .AND. DEvtyp == 4) imet = 1
   !       set DISSPLA meta file flags
   IF (ic == 2 .AND. DEvcod == 5) imet = 1

   !     get text font and precision
   prmind = 47
   CALL anprgt(prmind, prec)
   prec = prec - 1
   IF (DEvtyp == 3) THEN
      !       plotter
      prmind = 50
   ELSE IF (DEvtyp == 2) THEN
      !       printer
      prmind = 49
   ELSE
      !       screen
      prmind = 48
   END IF
   CALL anprgt(prmind, font)

   !     get expansion factor/char spacing from TERM.DAT
   prmind = 103
   CALL anprgt(prmind, ichxp)
   prmind = 104
   CALL anprgt(prmind, ichsp)
   IF (ic == 2) THEN
      !       spacing and expansion for PRIME with GKS bug
      chxp = 1.0
      chsp = 0.2
   ELSE
      !       use values from TERM.DAT file for all other systems
      chsp = real(ichsp) / 100.0
      chxp = real(ichxp) / 100.0
   END IF

   !     set background color
   prmind = 101
   CALL anprgt(prmind, bcolor)
   IF (bcolor == 1 .OR. bcolor == 2) THEN
      !       1 is black, 2 is white, check device code
      CALL ggdvcd(DEvcod)
      IF (ic == 5 .AND. bcolor == 1 .AND. DEvcod/=1100) THEN
         !         special case, DG, non-window device, use white for background
         bcolor = 2
         WRITE(99, *) " Black Background color for non-Xwindow"
         WRITE(99, *) " Black background changed to white."
      END IF
      bcr = red(bcolor)
      bcg = green(bcolor)
      bcb = blue(bcolor)
   ELSE
      !       input colors from TERM.DAT file for 'other' color
      prmind = 105
      CALL anprgt(prmind, ired)
      prmind = 106
      CALL anprgt(prmind, igreen)
      prmind = 107
      CALL anprgt(prmind, iblue)
      bcr = real(ired) / 100.0
      bcg = real(igreen) / 100.0
      bcb = real(iblue) / 100.0
   END IF

   !     Set symbol size ratio
   prmind = 102
   CALL anprgt(prmind, jr)
   rr = real(jr) / 100.0

   CALL gstupw(ic, imet, prec, font, chxp, chsp, bcr, bcg, bcb, rr, Wsid, Retcod)

   !     color table (values in table start with index of 0 which
   !     is for the background which is set in GSTUPW

   !     set axes and label color as index 1
   prmind = 109
   CALL anprgt(prmind, fcolor)
   !     check that don't have white on white or black on black
   IF (bcolor == 1 .AND. fcolor == 1) THEN
      !       black on black, change index 1 to white
      fcolor = 2
   ELSE IF (bcolor == 2 .AND. fcolor == 2) THEN
      !       white on white, change index 1 to black
      fcolor = 1
      !     ELSE
      !       background is some color other than white or black,
      !       so do nothing
   END IF
   !     set index 1
   fcr = red(fcolor)
   fcg = green(fcolor)
   fcb = blue(fcolor)
   CALL gscr(Wsid, l1, fcr, fcg, fcb)
   !     set LBCOLR to color index 1
   LBcolr = 1

   clrstr = "COLOR   "
   i = 0
   Loop_1_1: DO
      !       reads term.dat color values and ignores the first two
      !       since they are forground and background previously
      !       defined above
      i = i + 1
      CALL ggtgla(clrstr, i, clrfrc)
      IF (clrfrc > 0 .AND. i > 2) THEN
         !         update color fraction
         cr = float(clrfrc / 65536) / 256.0
         cg = float(mod((clrfrc / 256), 256)) / 256.0
         cb = float(mod(clrfrc, 256)) / 256.0
         CALL gscr(Wsid, i - 1, cr, cg, cb)
         !         WRITE(99,*) 'color:',I-1,'  fracs:',CR,CG,CB
      END IF
      IF (clrfrc < 0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE pstupw


SUBROUTINE doplot(Messfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   !
   ! Local variable declarations
   !
   INTEGER :: iclos, iwait, retcod, sclu, sgrp, wsid
   EXTERNAL pdnplt, pltone, prntxt, psetup
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine calls PSETUP to open and activate the workstation,
   !     calls PLTONE to make the plot, and calls PDNPLT to deactivate
   !     and close the workstation.  This routine should only be called when
   !     using the interactive AIDE routines.  For the PRIME with DISSPLA,
   !     GKS is closed and opened because of bugs in that implementation.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   sclu = 32

   !     set up the plotting area, open workstation
   CALL psetup(retcod)

   IF (retcod == 0) THEN
      !       make a plot
      CALL pltone
   ELSE
      !       couldn't accept device
      !       Could not get GKS or device, review ERROR.FIL
      sgrp = 140
      CALL prntxt(Messfl, sclu, sgrp)
   END IF

   !     close work stations
   iclos = 1
   iwait = 1
   wsid = 1
   CALL pdnplt(wsid, iclos, iwait)

END SUBROUTINE doplot


SUBROUTINE pdnplt(Wsid, Iclos, Iwait)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wsid
   INTEGER :: Iclos
   INTEGER :: Iwait
   !
   ! Local variable declarations
   !
   INTEGER :: i1, ic, imet
   EXTERNAL anprgt, dnpltw
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine deactivates a workstation and closes a workstation
   !     depending on the value of ICLOS.  It checks for computer type
   !     (AIDE dependent) and does additional shutdowns necessary for
   !     the PC and PRIME with DISSPLA.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WSID   - workstation id number (usually 1 unless multiple
   !              Xwindows are used
   !     ICLOS  - flag to close workstation.  Not used for PRIME or PC's
   !                 0 - do not close the workstation
   !                 1 - close the workstation
   !     IWAIT  - set to 1 to require the user to press return before
   !              plot device deactivated (and closed depending on ICLOS),
   !              else set to 0.

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     find computer type
   i1 = 1
   CALL anprgt(i1, ic)

   imet = 0
   IF (ic == 2 .AND. DEvtyp >= 4) imet = 1

   !     force IWAIT
   IF (ic <= 3 .AND. DEvtyp == 1) Iwait = 1

   CALL dnpltw(Iwait, Wsid, Iclos, ic, imet)

END SUBROUTINE pdnplt


SUBROUTINE gpopen(Fe)
   USE, INTRINSIC :: iso_fortran_env, ONLY:&
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Fe
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: aprmgp
   EXTERNAL gbopen, glvini
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine calls the routine to open the GKS error file,
   !     'error fil', and opens GKS.  It also calls routines to set
   !     AIDE global variables.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FE     - Fortran unit number of GKS error file

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     call base gks open routine
   CALL gbopen(Fe)

   !     get global info on colors
   aprmgp = 120
   CALL glvini(aprmgp)
   !     get global info on line types
   aprmgp = 121
   CALL glvini(aprmgp)
   !     get global info on symbols
   aprmgp = 122
   CALL glvini(aprmgp)
   !     get global info on fills
   aprmgp = 123
   CALL glvini(aprmgp)

END SUBROUTINE gpopen
