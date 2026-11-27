SUBROUTINE gsetmp(Xphys, Yphys, Xpage, Ypage, Devcod, Window, Drawn, Xyout, Ncoli, Rxdc, Rydc, &
      & Inpt)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xphys
   REAL, INTENT(IN) :: Yphys
   REAL, INTENT(IN) :: Xpage
   REAL, INTENT(IN) :: Ypage
   INTEGER, INTENT(IN) :: Devcod
   INTEGER, INTENT(INOUT) :: Window
   INTEGER, INTENT(INOUT) :: Drawn
   REAL, INTENT(OUT) :: Xyout
   INTEGER, INTENT(IN) :: Ncoli
   REAL, INTENT(INOUT) :: Rxdc
   REAL, INTENT(INOUT) :: Rydc
   INTEGER, INTENT(INOUT) :: Inpt
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: cola, dcunit, err, fe, ilen, ipet, nchd, npcd, npci, nskd, nstd, nvld, vid
   CHARACTER(1), DIMENSION(1) :: cval
   CHARACTER(80), DIMENSION(1) :: datrec
   INTEGER :: i0, i1, lx, ly
   INTEGER, DIMENSION(1) :: ival, izar
   REAL :: rtmp, rtmz, rxmin, rxndc, rxwin, rymin, ryndc, rywin, x2, xrpge, y2, yrpge, zero
   REAL, DIMENSION(1) :: rval
   EXTERNAL drwbdr, gclrwk, ginlc, gprec, gqcf, gqdsp, gqli, gsclip, gselnt, gsvp, gswkvp, gswkwn, &
         & gswn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine does the level one and two calls for GKS
   !     to establish the plotting space, set the origin

   !     + + + KEYWORDS + + +
   !     GKS

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XPHYS  - world coordinate of x origin of plot
   !     YPHYS  - world coordinate of y origin of plot
   !     XPAGE  - length of plots x axis(wc)
   !     YPAGE  - length of plots y axis(wc)
   !     DEVCOD - device code(1-display,2-printer,3-plotter)
   !     XYOUT  -
   !     NCOLI  - number of colors available
   !     RXDC  -
   !     RYDC  -
   !     INPT   - input device code
   !     WINDOW - currently active map window
   !     DRAWN  - flag indicating if the map is currently drawn in this window

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +
   !     (none)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i0 = 0
   fe = 99
   zero = 0.0
   vid = 2

   !       clear workstation
   IF (Drawn == 0) CALL gclrwk(Window, i0)
   !     inquire about workstation
   CALL gqdsp(Devcod, err, dcunit, Rxdc, Rydc, lx, ly)
   WRITE(fe, *) "just inquired about workstation", Devcod, err
   WRITE(fe, *) "     units,sizes are ", dcunit, Rxdc, Rydc, lx, ly
   IF (Devcod == 1100) THEN
      !       AViiON X window
      rxwin = 500.0
   ELSE
      !       other devices
      rxwin = 800.0
   END IF
   rywin = 600.0
   IF (err/=0) THEN
      !       don't know size of device, give warning
      WRITE(fe, *) "DONT KNOW ABOUT DEVICE, ERR:", err
      !       determine normalized device coordinates
   ELSE IF (rxwin > rywin) THEN
      rxndc = 1.0
      ryndc = rywin / rxwin
   ELSE
      ryndc = 1.0
      rxndc = rxwin / rywin
   END IF

   !     set global window (wc)
   !     find limiting dimension
   rxmin = rxwin / Xpage
   rymin = rywin / Ypage
   WRITE(fe, *) " X:", Xphys, Xpage, rxndc, Rxdc, rxwin, rxmin
   WRITE(fe, *) " Y:", Yphys, Ypage, ryndc, Rydc, rywin, rymin
   IF (rxmin < rymin) THEN
      !       plot wider than screen
      xrpge = Xpage
      rtmp = rywin / rxwin
      yrpge = Xpage * rtmp
      WRITE(fe, *) "wider:", xrpge, yrpge, rtmp
   ELSE
      !       plot higher than screen
      yrpge = Ypage
      rtmp = rxwin / rywin
      xrpge = Ypage * rtmp
      WRITE(fe, *) "higher:", xrpge, yrpge, rtmp
   END IF
   x2 = xrpge + Xphys
   y2 = yrpge + Yphys
   CALL gswn(vid, Xphys, x2, Yphys, y2)
   WRITE(fe, *) "just set global window (WC),X:", xrpge, Xphys, x2
   WRITE(fe, *) "                            Y:", yrpge, Yphys, y2
   !     set global viewport (ndc)
   CALL gsvp(vid, zero, rxndc, zero, ryndc)
   WRITE(fe, *) "just set global viewport, (NDC)", rxndc, ryndc
   !     select normalization transformation
   CALL gselnt(vid)
   WRITE(fe, *) "just selected normalization transformation", vid

   IF (rxndc < 1.0) THEN
      !       check x axis
      rtmp = Xpage / Ypage
      IF (rtmp < rxndc) THEN
         rtmz = Rxdc
         Rxdc = Rxdc * rtmp / rxndc
         IF (Rxdc > rtmz) Rxdc = rtmz
         rxndc = rtmp
      END IF
      !       check y axis
      rtmp = Ypage / Xpage
      IF (rtmp > rxndc .OR. rtmp < ryndc) THEN
         rtmz = Rydc
         Rydc = Rxdc * rtmp
         IF (Rydc > rtmz) Rydc = rtmz
         ryndc = rxndc * rtmp
      END IF
   ELSE IF (ryndc < 1.0) THEN
      !       check y axis
      rtmp = Ypage / Xpage
      IF (rtmp < ryndc) THEN
         rtmz = Rydc
         Rydc = Rydc * rtmp / ryndc
         IF (Rydc > rtmz) Rydc = rtmz
         ryndc = rtmp
      END IF
      !       check x axis
      rtmp = Xpage / Ypage
      IF (rtmp > ryndc .OR. rtmp < rxndc) THEN
         rtmz = Rxdc
         Rxdc = Rydc * rtmp
         IF (Rxdc > rtmz) Rxdc = rtmz
         rxndc = ryndc * rtmp
      END IF
   END IF

   Xyout = Xpage / rxndc
   rtmz = Ypage / ryndc
   WRITE(fe, *) "XYOUT:", Xyout, rtmz
   !     set workstation window (ndc)
   CALL gswkwn(Window, zero, rxndc, zero, ryndc)
   WRITE(fe, *) "just set workstation window (NDC)", rxndc, ryndc
   !     set workstation viewport
   CALL gswkvp(Window, zero, Rxdc, zero, Rydc)
   WRITE(fe, *) "just set workstation viewport (DC)", Rxdc, Rydc

   !     how many input devices available
   CALL gqli(Devcod, err, Inpt, nskd, nvld, nchd, npcd, nstd)
   WRITE(fe, *) "input device available:", Devcod, err, Inpt, nskd, nvld, nchd, npcd, nstd

   IF (err == 0) THEN
      !       initialize locator at center of map
      IF (Devcod == 1100) THEN
         !         AViiON X window
         ival(1) = i1
         izar(1) = 0
         CALL gprec(i1, ival, i0, rval, i0, izar, cval, i1, err, ilen, datrec)
      ELSE
         !         other devices
         ilen = 1
         datrec(1) = " "
      END IF
      ipet = 1
      CALL ginlc(Window, Inpt, vid, Xphys + Xpage / 2.0, Yphys + Ypage / 2.0, ipet, zero, Rxdc, &
            zero, &
            Rydc, &
            & ilen, datrec)
   ELSE
      !       assume no input available
      Inpt = 0
   END IF

   !     colors
   CALL gqcf(Devcod, err, Ncoli, cola, npci)
   WRITE(fe, *) "just inquired color", err, Ncoli, cola, npci
   !       draw a border if not an X window
   IF (Devcod/=1100) CALL drwbdr(fe, Xphys, Yphys, Xpage, Ypage)
   !     set clipping on
   WRITE(fe, *) "SET CLIPPING ON"
   CALL gsclip(i1)

END SUBROUTINE gsetmp


SUBROUTINE drwbdr(Fe, Xphys, Yphys, Xpage, Ypage)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Fe
   REAL, INTENT(IN) :: Xphys
   REAL, INTENT(IN) :: Yphys
   REAL, INTENT(IN) :: Xpage
   REAL, INTENT(IN) :: Ypage
   !
   ! Local variable declarations
   !
   INTEGER :: i
   REAL :: rlw
   REAL, DIMENSION(5) :: x, y
   EXTERNAL gpl, gslwsc, gsplci
   !
   ! End of declarations
   !

   !     draw a border at limits of dlg

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FE     - file unit to log errors, etc to
   !     XPHYS  - world coordinate of x origin of plot
   !     YPHYS  - world coordinate of y origin of plot
   !     XPAGE  - length of plots x axis(wc)
   !     YPAGE  - length of plots y axis(wc)

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   x(1) = Xphys
   y(1) = Yphys
   x(2) = Xphys
   y(2) = Yphys + Ypage * 0.9999
   x(3) = Xphys + Xpage * 0.9999
   y(3) = Yphys + Ypage * 0.9999
   x(4) = Xphys + Xpage * 0.9999
   y(4) = Yphys
   x(5) = Xphys
   y(5) = Yphys
   WRITE(Fe, *) "border:     X  ", x
   WRITE(Fe, *) "            Y  ", y
   !     border color is white
   CALL gsplci(1)
   !     try thick line for border
   rlw = 2.0
   CALL gslwsc(rlw)
   i = 5
   CALL gpl(i, x, y)
   !     back to thin line
   rlw = 1.0
   CALL gslwsc(rlw)

END SUBROUTINE drwbdr


SUBROUTINE gelbli(Ilabel, Mclr, Xyout, Px, Py)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Ilabel
   INTEGER :: Mclr
   REAL, INTENT(IN) :: Xyout
   REAL, INTENT(IN) :: Px
   REAL, INTENT(IN) :: Py
   !
   ! Local variable declarations
   !
   INTEGER :: ilen, just, olen
   CHARACTER(5) :: label
   CHARACTER(1), DIMENSION(5) :: label1
   REAL :: rtmp
   EXTERNAL gschh, gstxci, gtx, intchr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     display an integer label on a map

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ILABEL - integer to display
   !     MCLR   - color of label
   !     XYOUT  -
   !     PX     - x position to start label from
   !     PY     - y position to start label from

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCE + + +
   EQUIVALENCE(label, label1)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     make the integer a string
   ilen = 5
   just = 1
   CALL intchr(Ilabel, ilen, just, olen, label1)

   !     set character height
   rtmp = Xyout * 0.005
   CALL gschh(rtmp * 2.0)
   !     change color
   CALL gstxci(Mclr)
   !     write id
   CALL gtx(Px + rtmp * 1.5, Py - rtmp, label(1:olen))

END SUBROUTINE gelbli


SUBROUTINE gelblr(Rlabel, Mclr, Xyout, Px, Py)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Rlabel
   INTEGER :: Mclr
   REAL, INTENT(IN) :: Xyout
   REAL, INTENT(IN) :: Px
   REAL, INTENT(IN) :: Py
   !
   ! Local variable declarations
   !
   INTEGER :: decpla, ilen, olen, sigdig
   CHARACTER(10) :: label
   CHARACTER(1), DIMENSION(10) :: labl1
   INTEGER, EXTERNAL :: lenstr
   REAL :: rtmp
   EXTERNAL decchx, gschh, gstxci, gtx, lftstr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     display an decimal label on a map

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     RLABEL - decimal number to display
   !     MCLR   - color of label
   !     XYOUT  -
   !     PX     - x position to start label from
   !     PY     - y position to start label from

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(label, labl1)

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     make the real number a string
   decpla = 2
   sigdig = 3
   ilen = 10
   CALL decchx(Rlabel, ilen, sigdig, decpla, labl1)
   CALL lftstr(ilen, labl1)
   olen = lenstr(ilen, labl1)

   !     set character height
   rtmp = Xyout * 0.005
   CALL gschh(rtmp * 2.0)
   !     change color
   CALL gstxci(Mclr)
   !     write id
   CALL gtx(Px + rtmp * 1.5, Py - rtmp, label(1:olen))

END SUBROUTINE gelblr


SUBROUTINE gemagt(Inpt, Devcod, Hancnt, Brsfg, Rxdc, Rydc, Xyout, Xphys, Yphys, Popcnt, Optid, &
      & Optnam, Stafl, Mkid, Mkx, Mky, Window, Nclact, Clact, Msiz, Mkdis, Mkstat, &
      & Txmin, Txmax, Tymin, Tymax, Ians, Zoomed, Clickd)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CSTAID.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXDSN = 500
   !
   ! Dummy argument declarations
   !
   INTEGER :: Popcnt
   INTEGER, INTENT(IN) :: Nclact
   INTEGER :: Inpt
   INTEGER :: Devcod
   INTEGER :: Hancnt
   INTEGER :: Brsfg
   REAL :: Rxdc
   REAL :: Rydc
   REAL :: Xyout
   REAL, INTENT(IN) :: Xphys
   REAL, INTENT(IN) :: Yphys
   INTEGER, DIMENSION(Popcnt) :: Optid
   CHARACTER(5), DIMENSION(Popcnt) :: Optnam
   INTEGER :: Stafl
   REAL, DIMENSION(*) :: Mkid
   REAL, DIMENSION(*) :: Mkx
   REAL, DIMENSION(*) :: Mky
   INTEGER :: Window
   INTEGER, DIMENSION(Nclact) :: Clact
   REAL, DIMENSION(Nclact) :: Msiz
   REAL, DIMENSION(*) :: Mkdis
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Mkstat
   REAL, INTENT(INOUT) :: Txmin
   REAL, INTENT(INOUT) :: Txmax
   REAL, INTENT(INOUT) :: Tymin
   REAL, INTENT(INOUT) :: Tymax
   INTEGER, INTENT(INOUT) :: Ians
   INTEGER, INTENT(OUT) :: Zoomed
   INTEGER, INTENT(OUT) :: Clickd
   !
   ! Local variable declarations
   !
   INTEGER :: actflg, dspfg, fe, i, i0, i1, ierr, iold, ipet, iprnfl, ista, it, itmp, ix, j, &
         & locflg, mclr1, mclr2, mtyp, ndsn, staclo, tmploc, vid
   INTEGER, DIMENSION(MXDSN) :: adsn
   CHARACTER(1), DIMENSION(1) :: cval
   CHARACTER(80), DIMENSION(1) :: datrec
   INTEGER, DIMENSION(1) :: ival, izar
   REAL :: msizf, px, py, rtmp, x1, x2, y1, y2, zero
   REAL, DIMENSION(1) :: rval
   EXTERNAL caldis, clgdsn, clgetg, gedopt, ginlc, gmark1, gprec, grqlc, gschh, gspmci, gstxci, &
         & gtx, staprt, tsdsac, tsdslc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     let user get information about station displayed

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INPT  - input device code
   !     DEVCOD- output device code
   !     HANCNT- number of available handles found
   !     BRSFG  - browse flag: 1-go to browse screen from map click
   !     RXDC  - x length in device coordinates
   !     RYDC  - y length in device coordinates
   !     XPHYS -
   !     YPHYS -
   !     XYOUT -
   !     POPCNT- number of active options
   !     OPTID - array of option ids
   !     OPTNAM- array of option names
   !     STAFL - unit number of file containing details about station
   !     MKID  - marker ID array
   !     MKX   - marker X array
   !     MKY   - marker Y array
   !     MKDIS - marker distance array
   !     MKSTAT- marker status array - 1-selected,2-unselected
   !     TXMIN - x min values (wc)
   !     TXMAX - x max values (wc)
   !     TYMIN - y min values (wc)
   !     TYMAX - y max values (wc)
   !     IANS  - response from user
   !             -2:draw again
   !             -3:zoom
   !             -4:full
   !             -5:return
   !     WINDOW- current map window
   !     MSIZ  - marker size
   !     ZOOMED- flag indicating if zoom has been used
   !     CLICKD- did the user click on any points on the map
   !     NCLACT- number of classes active
   !     CLACT - active classes

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   Clickd = 0
   i0 = 0
   i1 = 1
   vid = 2
   fe = 99
   zero = 0.0
   !     open output printer
   iprnfl = 97
   OPEN(UNIT = iprnfl, FILE="PRT")
   !     no station at start
   ista = 0
   Loop_1_1: DO
      !       let user get more info, sample a point
      CALL grqlc(Window, Inpt, ix, it, x1, y1)
      !       WRITE (FE,*) 'location selected:',IT,X1,Y1
      x1 = Xphys + x1 * Xyout
      y1 = Yphys + y1 * Xyout
      !       WRITE (FE,*) 'wc location:',X1,Y1
      !       get location of nearest handle
      CALL caldis(x1, y1, Hancnt, Mkx, Mky, Mkdis, staclo)
      !       WRITE (FE,*) 'STACLO:',STACLO
      !       WRITE (FE,*) 'XY:    ',MKX(STACLO),MKY(STACLO)
      IF (Devcod == 1100) THEN
         !         AViiON X - pack color index for locator
         ival(1) = i1
         izar(1) = 0
         CALL gprec(i1, ival, i0, rval, i0, izar, cval, i1, ierr, itmp, datrec)
      ELSE
         itmp = 1
         datrec(1) = " "
      END IF
      WRITE(fe, *) "IERR,ETC", ierr, itmp, zero, Rxdc, Rydc
      !       save last station id
      iold = ista
      ipet = 1
      CALL ginlc(Window, Inpt, vid, Mkx(staclo), Mky(staclo), ipet, zero, Rxdc, zero, Rydc, itmp, &
            & datrec)
      ista = Mkid(staclo)
      WRITE(fe, *) "ID:     ", ista, Ians
      IF (ista > 0) THEN
         !         a valid station id
         IF (Ians == -1) THEN
            !           identify station selected
            WRITE(fe, *) "station record:", ista
            IF (Devcod == 1100) THEN
               !             display a record to X window
               dspfg = 2
            ELSE
               !             only one window, single line above options
               dspfg = 0
               !             x and y positions
               py = Tymin + Xyout * 0.04
               px = Txmin + Xyout * 0.005
               !             set character height
               CALL gschh(Xyout * 0.012)
               IF (iold > 0) THEN
                  !               erase prev, set color to black
                  CALL gstxci(i0)
                  !               write station name
                  IF (STanam(iold)/=" ") THEN
                     CALL gtx(px, py, STanam(iold))
                  ELSE
                     CALL gtx(px, py, LOcid(iold))
                  END IF
               END IF
               !             set color to white
               CALL gstxci(i1)
               !             write station name
               IF (STanam(ista)/=" ") THEN
                  CALL gtx(px, py, STanam(ista))
               ELSE
                  CALL gtx(px, py, LOcid(ista))
               END IF
            END IF
            !             this routine supplied by the application program
            IF (dspfg >= 0) CALL staprt(iprnfl, dspfg, Stafl, ista, Brsfg, Xyout, Tymin, Txmin, &
                  & Popcnt, Optid, Optnam, Ians, Devcod, Hancnt, Mkid, Mkx, &
                  & Mky)
         END IF

         IF (Ians == -1) THEN
            !           select/unselect
            IF (Brsfg == 1) THEN
               !             user browsed, see if any data sets selected
               DO j = 1, Nclact
                  !               check each active class to see if location here
                  CALL clgdsn(Clact(j), MXDSN, i0, ndsn, adsn)
                  locflg = 0
                  Mkstat(ista) = 2
                  DO i = 1, ndsn
                     !                 get location associated with each data set in class
                     CALL tsdslc(adsn(i), tmploc)
                     IF (tmploc == ista) THEN
                        !                   this class is at this location, flag it
                        locflg = 1
                        !                   see if selected
                        CALL tsdsac(adsn(i), actflg)
                        IF (actflg == 1) Mkstat(ista) = 1
                     END IF
                  END DO
                  IF (locflg == 1) THEN
                     !                 set polymarker color in gks
                     CALL clgetg(Clact(j), mtyp, mclr2, mclr1, msizf)
                     IF (Mkstat(ista) == 1) THEN
                        CALL gspmci(mclr1)
                     ELSE
                        CALL gspmci(mclr2)
                     END IF
                     CALL gmark1(mtyp, Msiz(j), Mkx(staclo), Mky(staclo))
                     Clickd = 1
                  END IF
               END DO
               !             automatically select/unselect all data sets here
            ELSE IF (Mkstat(ista) == 2) THEN
               !               status is 'unselected', change to 'selected'
               DO j = 1, Nclact
                  !                 check each active class to see if location here
                  CALL clgdsn(Clact(j), MXDSN, i0, ndsn, adsn)
                  locflg = 0
                  DO i = 1, ndsn
                     !                   get location associated with each data set in class
                     CALL tsdslc(adsn(i), tmploc)
                     !                     this class is at this location, flag it
                     IF (tmploc == ista) locflg = 1
                  END DO
                  IF (locflg == 1) THEN
                     !                   set polymarker color in gks
                     CALL clgetg(Clact(j), mtyp, mclr2, mclr1, msizf)
                     CALL gspmci(mclr1)
                     CALL gmark1(mtyp, Msiz(j), Mkx(staclo), Mky(staclo))
                     Mkstat(ista) = 1
                     Clickd = 1
                  END IF
               END DO
            ELSE IF (Mkstat(ista) == 1) THEN
               !               status is 'selected', change to 'unselected'
               DO j = 1, Nclact
                  !                 check each active class to see if location here
                  CALL clgdsn(Clact(j), MXDSN, i0, ndsn, adsn)
                  locflg = 0
                  DO i = 1, ndsn
                     !                   get location associated with each data set in class
                     CALL tsdslc(adsn(i), tmploc)
                     !                     this class is at this location, flag it
                     IF (tmploc == ista) locflg = 1
                  END DO
                  IF (locflg == 1) THEN
                     !                   set polymarker color in gks
                     CALL clgetg(Clact(j), mtyp, mclr2, mclr1, msizf)
                     CALL gspmci(mclr2)
                     CALL gmark1(mtyp, Msiz(j), Mkx(staclo), Mky(staclo))
                     Mkstat(ista) = 2
                     Clickd = 1
                  END IF
               END DO
            END IF
         END IF
      ELSE
         !         an option
         Ians = ista
         !           display option active
         IF (Ians/=-5) CALL gedopt(i0, Xyout, Tymin, Txmin, Popcnt, Optid, Optnam, Ians, Devcod, &
               & Hancnt, Mkid, Mkx, Mky)
         !           since window is back to full there's no need to remember
         !           that zoom was used
         IF (Ians == -4) Zoomed = 0
         IF (Ians == -3) THEN
            !           zoom, change flag so map will be redrawn next time
            Zoomed = 1
            !           sample first point
            CALL grqlc(Window, Inpt, ix, it, x1, y1)
            WRITE(fe, *) "zoom1 location selected:", it, x1, y1
            x1 = Xphys + x1 * Xyout
            y1 = Yphys + y1 * Xyout
            WRITE(fe, *) "zoom, pt1:", ierr, itmp, x1, y1
            !           move to first point
            IF (Devcod == 1100) THEN
               !             AViiON X - pack color index for locator
               ival(1) = i1
               izar(1) = 0
               CALL gprec(i1, ival, i0, rval, i0, izar, cval, i1, ierr, itmp, datrec)
               WRITE(fe, *) ierr, itmp
               ipet = 1
            ELSE
               !             others, rect pet
               ipet = 1
               itmp = 1
               datrec(1) = " "
            END IF
            WRITE(fe, *) ipet, zero, Rxdc, Rydc
            CALL ginlc(Window, Inpt, vid, x1, y1, ipet, zero, Rxdc, zero, Rydc, itmp, datrec)
            !           sample second point
            CALL grqlc(Window, Inpt, ix, it, x2, y2)
            WRITE(fe, *) "zoom2 location selected:", it, x2, y2
            x2 = Xphys + x2 * Xyout
            y2 = Yphys + y2 * Xyout
            !           check no abort
            CALL caldis(x2, y2, Hancnt, Mkx, Mky, Mkdis, staclo)
            i = Mkid(staclo)
            rtmp = Mkdis(Hancnt) / Xyout
            WRITE(fe, *) "zoom 2nd pt:", x2, y2, rtmp, staclo
            IF (i == -5 .AND. rtmp < 0.03) THEN
               !             user selected return, get out of zoom
               !             reset to identify
               Ians = -1
               !             display option active
               CALL gedopt(i0, Xyout, Tymin, Txmin, Popcnt, Optid, Optnam, Ians, Devcod, Hancnt, &
                     & Mkid, Mkx, Mky)
            ELSE
               !             reset coords for zoom
               IF (x1 > x2) THEN
                  !               first pt bigger x
                  Txmin = x2
                  Txmax = x1
               ELSE
                  !               second pt bigger x
                  Txmin = x1
                  Txmax = x2
               END IF
               IF (y1 > y2) THEN
                  !               first pt bigger y
                  Tymin = y2
                  Tymax = y1
               ELSE
                  !               second pt bigger y
                  Tymin = y1
                  Tymax = y2
               END IF
               WRITE(fe, *) "zoom to:", Txmin, Txmax, Tymin, Tymax
            END IF
         END IF
      END IF
      WRITE(fe, *) "IANS:   ", Ians
      IF (Ians < -1) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE gemagt


SUBROUTINE gedopt(Initfg, Xyout, Tymin, Txmin, Popcnt, Optid, Optnam, Ians, Devcod, Hancnt, Mkid, &
      & Mkx, Mky)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Popcnt
   INTEGER, INTENT(IN) :: Initfg
   REAL, INTENT(IN) :: Xyout
   REAL, INTENT(IN) :: Tymin
   REAL, INTENT(IN) :: Txmin
   INTEGER, INTENT(IN), DIMENSION(Popcnt) :: Optid
   CHARACTER(5), DIMENSION(Popcnt) :: Optnam
   INTEGER, INTENT(IN) :: Ians
   INTEGER, INTENT(IN) :: Devcod
   INTEGER, INTENT(INOUT) :: Hancnt
   REAL, INTENT(OUT), DIMENSION(*) :: Mkid
   REAL, INTENT(OUT), DIMENSION(*) :: Mkx
   REAL, INTENT(OUT), DIMENSION(*) :: Mky
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(4) :: bx, by
   INTEGER :: i, icol, n, sbcolr, sfcolr, ubcolr, ufcolr
   REAL :: lsize, px, pxinc, py
   EXTERNAL gfa, gschh, gsfaci, gsfais, gsfasi, gstxci, gtx, mopget
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     display valid options on map and save centroids

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INITFG - initialize flag, 1-save locations, 0-dont save locations
   !     XYOUT  -
   !     TYMIN  - y min pos(WC)
   !     TXMIN  - x min pos(WC)
   !     POPCNT - number of active options
   !     OPTID  - array of option ids
   !     OPTNAM - array of option names
   !     IANS   - current option, zero to erase options
   !     HANCNT - count of handles in use
   !     MKID   - marker ID
   !     MKX    - marker X coord
   !     MKY    - marker Y coord
   !     DEVCOD - device code

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     y position
   py = Tymin + Xyout * 0.010
   !       not x window
   IF (Devcod/=1100) py = Tymin + Xyout * 0.015
   pxinc = 0.07 * Xyout

   !     get map option label specs
   CALL mopget(lsize, sbcolr, ubcolr, sfcolr, ufcolr)
   !     set character height
   CALL gschh(Xyout * lsize)
   DO i = 1, Popcnt

      !       draw background
      !       x position
      IF (i == 1) THEN
         !         leave room for left border
         bx(1) = Txmin + (0.003 * Xyout)
         bx(4) = Txmin + (0.003 * Xyout)
      ELSE
         bx(1) = Txmin + ((i - 1) * pxinc * lsize / 0.01)
         bx(4) = Txmin + ((i - 1) * pxinc * lsize / 0.01)
      END IF
      bx(2) = Txmin + ((i) * (pxinc) * lsize / 0.01)
      bx(3) = Txmin + ((i) * (pxinc) * lsize / 0.01)
      !       leave some room between boxes
      bx(2) = bx(2) - (0.05 * (bx(2) - bx(1)))
      bx(3) = bx(3) - (0.05 * (bx(3) - bx(1)))
      !       y position
      by(1) = Tymin + (0.005 * Xyout)
      by(2) = Tymin + (0.005 * Xyout)
      by(3) = Tymin + (2.5 * lsize * Xyout)
      by(4) = Tymin + (2.5 * lsize * Xyout)
      !       set color
      IF (Ians == 0) THEN
         !         turn off options
         icol = 0
      ELSE IF (Ians == Optid(i)) THEN
         !         current option
         icol = sbcolr
      ELSE
         !         other options yellow
         icol = ubcolr
      END IF
      !       change color
      CALL gsfaci(icol)
      !       set fill area style
      n = -2
      !         not x window
      IF (Devcod/=1100) n = 1
      CALL gsfais(n)
      n = -2
      CALL gsfasi(n)
      !       make box
      n = 4
      CALL gfa(n, bx, by)

      !       write text
      !       x position
      px = Txmin + (pxinc * 0.1) + ((i - 1) * pxinc * lsize / 0.01)
      !       set color
      IF (Ians == 0) THEN
         !         turn off options
         icol = 0
      ELSE IF (Ians == Optid(i)) THEN
         !         current option
         icol = sfcolr
      ELSE
         !         other options yellow
         icol = ufcolr
      END IF
      !       change color
      CALL gstxci(icol)
      !       write id
      CALL gtx(px, py, Optnam(i))
      IF (Initfg == 1) THEN
         !         save locations
         Hancnt = Hancnt + 1
         Mkid(Hancnt) = Optid(i)
         Mkx(Hancnt) = px + pxinc / 2.0
         Mky(Hancnt) = py
         !         WRITE(99,*) 'handle:',HANCNT,OPTID(I),MKX(HANCNT),PY
      END IF
   END DO

END SUBROUTINE gedopt


SUBROUTINE msetup(Devtyp, Devcod, Window, Windim, Msizf, Retcod, Iwait, Imet)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Devtyp
   INTEGER :: Devcod
   INTEGER :: Window
   REAL, INTENT(IN), DIMENSION(4, 7) :: Windim
   REAL, INTENT(INOUT) :: Msizf
   INTEGER, INTENT(OUT) :: Retcod
   INTEGER, INTENT(OUT) :: Iwait
   INTEGER, INTENT(INOUT) :: Imet
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(5), SAVE :: aconid
   INTEGER :: alh, alv, bcolor, clrfrc, conid, err, errind, fcolor, font, i, iblue, ic, ichsp, &
         & ichxp, ierr, igreen, ired, iss, istate, jr, lbcolr, ldr, lodr, prec, prmind
   REAL :: bcb, bcg, bcr, cb, cg, chbx, chby, chh, chsp, chxp, cr, fcb, fcg, fcr
   REAL, DIMENSION(2), SAVE :: blue, green, red
   CHARACTER(8) :: clrstr
   CHARACTER(80), DIMENSION(10) :: datrec, odr
   INTEGER, DIMENSION(13), SAVE :: i1
   INTEGER, DIMENSION(10) :: ia
   INTEGER, SAVE :: l0, l1
   INTEGER, DIMENSION(5) :: lstr
   REAL, DIMENSION(1) :: ra
   CHARACTER(80) :: str
   EXTERNAL anprgt, gacwk, gesc, ggmtfl, ggtgla, gopwk, gplbcl, gprec, gqchb, gqchh, gqchsp, &
         & gqchxp, gqops, gqtxfp, gqwks, gsasf, gschsp, gschxp, gscr, gstxal, gstxfp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     *** taken from PSETUP/GSETUP, specific for mapping graphics ***
   !     This routine does the level one and two calls for GKS
   !     to set the scales, establish the plotting space, set the
   !     origin, and allow the axes to be labeled by special routines.

   !     + + + KEYWORDS + + +
   !     GKS

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DEVTYP - device type
   !     DEVCOD - device code
   !     RETCOD - return code    0 = everything ok,
   !                             1 = device not setup to plot
   !     IWAIT  - flag for waiting after plot is done
   !              0 - don't wait
   !              1 - wait for user to use any key to continue
   !     IMET   - 0 - no action required
   !              1 - DISSPLA meta file so change name
   !     WINDOW - current map window
   !     WINDIM - array of window dimensions and locations
   !     MSIZF  - marker size factor

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   !                                  pc   prime  vax  unix  aviion
   DATA i1/13*1/, l0/0/, aconid/0, 10, 10, 0, -32768/
   DATA red, green, blue/0.0, 1.0, 0.0, 1.0, 0.0, 1.0/, l1/1/

   !     + + + END SPECIFICATIONS + + +

   !     *** following code (to start of GSETUP code) taken from PSETUP ***

   !     find computer type
   prmind = 1
   CALL anprgt(prmind, ic)

   !     Check for meta files
   !     initialize IMET to 0 (no meta files)
   Imet = 0
   !       set GKS or CGM meta file code number for Prime
   IF (ic == 2 .AND. Devtyp == 4) Imet = 1
   !       set DISSPLA meta file flags
   IF (ic == 2 .AND. Devcod == 5) Imet = 1

   !     get text font and precision
   prmind = 47
   CALL anprgt(prmind, prec)
   prec = prec - 1
   IF (Devtyp == 3) THEN
      !       plotter
      prmind = 48
   ELSE IF (Devtyp == 2) THEN
      !       printer
      prmind = 49
   ELSE
      !       screen
      prmind = 50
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
      bcr = red(bcolor)
      bcg = green(bcolor)
      bcb = blue(bcolor)
   ELSE
      !       input from TERM.DAT file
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
   Msizf = Msizf * (real(jr) / 100.0)

   !     ***   following code (to start of color table code) taken from GSETUP

   Iwait = 0
   ierr = 0
   Retcod = 0
   conid = aconid(ic)

   WRITE(99, *)
   WRITE(99, *) "-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-"
   !     find state of system
   CALL gqops(iss)
   WRITE(99, *) "State of system is", iss, ic, Devtyp, Devcod

   !     make all text attributes INDIVIDUAL
   CALL gsasf(i1)
   !     initialize the GKS environment
   IF (ic == 5) THEN
      !       computer is Aviion with Prior GKS
      IF (Devcod == 1100 .OR. Devcod == 1101) THEN
         !         X window size
         ia(1) = 1
         ia(2) = 0
         ia(3) = int(Windim(1, Window) * 1271.0)
         ia(4) = int(Windim(2, Window) * 996.0)
         ia(5) = int(Windim(3, Window) * 1271.0)
         ia(6) = int(Windim(4, Window) * 996.0)
         str = "GKS WINDOW " // char(Window + 48)
         lstr(1) = 14
         CALL gprec(6, ia, 0, ra, 1, lstr, str, 12, errind, ldr, datrec)
         CALL gesc(-9, ldr, datrec, 10, lodr, odr)
      ELSE
         !         not X window, must need a file, so set unit number
         CALL ggmtfl(conid)
      END IF
   END IF

   !     inquire about workstation
   CALL gqwks(Window, ierr, istate)
   WRITE(99, *) "WORKSTATION INQUIRE:", Window, ierr, istate
   IF (ierr/=0) THEN
      !       open specific workstation
      WRITE(99, *) "ABOUT TO OPEN DEVICE", Devcod
      CALL gopwk(Window, conid, Devcod)
      !       color table (values in table start with index of 0)
      clrstr = "COLOR   "
      i = 0
      Loop_1_1: DO
         i = i + 1
         CALL ggtgla(clrstr, i, clrfrc)
         IF (clrfrc > 0) THEN
            !           update color fraction
            cr = float(clrfrc / 65536) / 256.0
            cg = float(mod((clrfrc / 256), 256)) / 256.0
            cb = float(mod(clrfrc, 256)) / 256.0
            CALL gscr(Window, i - 1, cr, cg, cb)
            !           WRITE(99,*) 'color:',I-1,'  fracs:',CR,CG,CB
         END IF
         IF (clrfrc < 0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   !     Check for meta file for Prime
   IF (Imet == 0 .OR. ic/=2) THEN
      !       not a meta file, ok to activate
      WRITE(99, *) "ACTIVATE WORKSTATION"
      CALL gacwk(Window)
      WRITE(99, *) "GET WORKSTATION CHARACTERISTICS"
      CALL gqwks(Window, ierr, istate)
      WRITE(99, *) "WORKSTATION STATE & ERROR CODE", istate, ierr
   ELSE
      istate = 1
   END IF

   !     set IWAIT based on device type
   !       output to screen
   IF (Devtyp == 1) Iwait = 1

   IF (istate == 0 .OR. ierr/=0) THEN
      !       device & not available, can't make plot
      WRITE(99, *) "DEVICE", Devcod, " NOT AVAILABLE"
      Retcod = 1
   ELSE
      !       set text font and precision
      CALL gstxfp(font, prec)
      CALL gqtxfp(err, font, prec)
      WRITE(99, *) "FONT, PRECISION, ERROR CODE ARE ", font, prec, err

      !       set expansion factor
      CALL gschxp(chxp)
      CALL gqchxp(err, chxp)
      WRITE(99, *) "EXPANSION FACTOR AND ERROR CODE", chxp, err

      CALL gschsp(chsp)
      CALL gqchsp(err, chsp)
      WRITE(99, *) "CHARACTER SPACING AND ERROR CODE", chsp, err

      alh = 0
      alv = 0
      !       write(*,*) 'vertical text alignment (1-6)'
      !       read(*,*) alv
      !       write(*,*) 'horizontal text alignment(1-4)'
      !       read(*,*) alh
      CALL gstxal(alh, alv)
      WRITE(99, *) "TEXT ALIGNMENT ", alh, alv

      CALL gqchh(err, chh)
      WRITE(99, *) "CHARACTER HEIGHT (WC) AND ERROR CODE", chh, err
      CALL gqchb(err, chbx, chby)
      WRITE(99, *) "BASE VECTOR AND ERROR CODE", chbx, chby, err

      !       set background color
      CALL gscr(Window, l0, bcr, bcg, bcb)
   END IF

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
   CALL gscr(Window, l1, fcr, fcg, fcb)
   !     set LBCOLR to color index 1
   lbcolr = 1
   CALL gplbcl(lbcolr)

   clrstr = "COLOR   "
   i = 0
   Loop_1_2: DO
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
         CALL gscr(Window, i - 1, cr, cg, cb)
         !         WRITE(99,*) 'color:',I-1,'  fracs:',CR,CG,CB
      END IF
      IF (clrfrc < 0) EXIT Loop_1_2
   END DO Loop_1_2

END SUBROUTINE msetup


SUBROUTINE getitl(Basnam, Icol, Lsize, Xyout, Typhys, Typage, Xpage, Xphys)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(64) :: Basnam
   INTEGER :: Icol
   REAL, INTENT(IN) :: Lsize
   REAL, INTENT(IN) :: Xyout
   REAL, INTENT(IN) :: Typhys
   REAL, INTENT(IN) :: Typage
   REAL, INTENT(IN) :: Xpage
   REAL, INTENT(IN) :: Xphys
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(64) :: basnm1
   CHARACTER(64) :: ctitle
   INTEGER :: i, i64, j
   REAL :: px, py
   EXTERNAL carvar, ctrstr, cvarar, gschh, gstxal, gstxci, gtx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     display basin name as title of map

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XYOUT  -
   !     BASNAM - basin name to use as title of map
   !     TYPHYS -
   !     TYPAGE -
   !     XPHYS  - world coordinate of x origin of plot
   !     XPAGE  - length of plots x axis(wc)
   !     ICOL   - color of map title
   !     LSIZE  - size of map title

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     y position
   py = Typhys + (Typage * 0.97)
   !     PY = TYMIN + (XYOUT*.97)
   !     x position
   px = (Xpage / 2) + Xphys
   !     set character height
   CALL gschh(Xyout * Lsize)
   !     set color
   CALL gstxci(Icol)
   !     set to center text
   i = 2
   j = 0
   CALL gstxal(i, j)
   !     center text in string
   i64 = 64
   CALL cvarar(i64, Basnam, i64, basnm1)
   CALL ctrstr(i64, basnm1)
   CALL carvar(i64, basnm1, i64, ctitle)
   !     write title
   CALL gtx(px, py, ctitle)
   !     set to left justify text
   i = 0
   CALL gstxal(i, i)

END SUBROUTINE getitl


SUBROUTINE gelegd(Xyout, Tymin, Tymax, Xpage, Xphys, Bmsize, Basey, Basex, Lsize, Icol)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xyout
   REAL, INTENT(IN) :: Tymin
   REAL, INTENT(IN) :: Tymax
   REAL, INTENT(IN) :: Xpage
   REAL, INTENT(IN) :: Xphys
   REAL, INTENT(IN) :: Bmsize
   REAL, INTENT(INOUT) :: Basey
   REAL, INTENT(IN) :: Basex
   REAL, INTENT(IN) :: Lsize
   INTEGER :: Icol
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: ccons, cloc, cscen
   INTEGER :: i, iact, nclas
   CHARACTER(64) :: legnam
   INTEGER, DIMENSION(3) :: mapmrk
   REAL :: msiz, msizf, px, py
   EXTERNAL clcnt, clget, clgetg, gmark1, gschh, gspmci, gstxal, gstxci, gtx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     display map legend

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XYOUT  -
   !     TYMIN  - y min pos(WC)
   !     TYMAX  - y min pos(WC)
   !     XPHYS  - world coordinate of x origin of plot
   !     XPAGE  - length of plots x axis(wc)
   !     BMSIZE - marker size factor
   !     BASEX  - base position of legend in horiz
   !     BASEY  - base position of legend in vert
   !     ICOL   - color of legend text
   !     LSIZE  - lettering size

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     do legend title
   !     y position
   py = Tymin + (Xyout * Basey)
   !     x position
   px = (Xpage * Basex) + Xphys
   !     set character height
   CALL gschh(Xyout * Lsize)
   !     set color
   CALL gstxci(Icol)
   !     set legend title
   legnam = "LEGEND"
   !     set to left justify text
   i = 0
   CALL gstxal(i, i)
   !     write title
   CALL gtx(px, py, legnam)

   !     y position
   Basey = Basey - 0.025
   py = Tymin + (Xyout * Basey)
   !     set to left justify text
   i = 0
   CALL gstxal(i, i)
   !     set legend title
   legnam = "Sel"
   CALL gtx(px, py, legnam)
   !     x position
   px = (Xpage * (Basex + 0.08)) + Xphys
   legnam = "Unsel"
   CALL gtx(px, py, legnam)
   !     x position
   px = (Xpage * (Basex + 0.22)) + Xphys
   legnam = "Scen"
   CALL gtx(px, py, legnam)
   !     x position
   px = (Xpage * (Basex + 0.42)) + Xphys
   legnam = "Const"
   CALL gtx(px, py, legnam)

   !     what classes are active?
   CALL clcnt(nclas)
   DO i = 1, nclas
      CALL clget(i, cscen, cloc, ccons, iact)
      IF (iact == 1) THEN
         !         this class is active
         !           set scen to all
         IF (cscen == "        ") cscen = "<all>"
         !           set cons to all
         IF (ccons == "        ") ccons = "<all>"
         CALL clgetg(i, mapmrk(1), mapmrk(3), mapmrk(2), msizf)
         !         marker size (world coords)
         msiz = (Tymax - Tymin) * msizf * Bmsize / 50
         !         y position
         Basey = Basey - 0.025
         py = Tymin + (Xyout * Basey)
         !         x position
         px = (Xpage * (Basex + 0.02)) + Xphys
         !         set polymarker color in gks
         CALL gspmci(mapmrk(2))
         !         display select marker
         CALL gmark1(mapmrk(1), msiz, px, py)
         !         x position
         px = (Xpage * (Basex + 0.10)) + Xphys
         !         set polymarker color in gks
         CALL gspmci(mapmrk(3))
         !         display unselect marker
         CALL gmark1(mapmrk(1), msiz, px, py)
         !         set legend text
         legnam = cscen
         !         x position
         px = (Xpage * (Basex + 0.22)) + Xphys
         !         write title
         CALL gtx(px, py, legnam)
         !         set legend text
         legnam = ccons
         !         x position
         px = (Xpage * (Basex + 0.42)) + Xphys
         !         write title
         CALL gtx(px, py, legnam)
      END IF
   END DO

END SUBROUTINE gelegd
