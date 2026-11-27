!

BLOCKDATA gksint
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'

   !     + + + PURPOSE + + +
   !     initialize various values in the common blocks for GKS

   !     + + + COMMON BLOCKS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA GKsopn/0/, WSstat/MXNWKS*0.0/

END BLOCKDATA gksint

SUBROUTINE gopks(Errfil, Bufa)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Errfil
   INTEGER, INTENT(IN) :: Bufa
   !
   ! Local variable declarations
   !
   CHARACTER(64) :: exname
   INTEGER :: i, j
   INTEGER, DIMENSION(16), SAVE :: lclr
   LOGICAL :: opn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     start working with GKS

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ERRFIL - error message file
   !     BUFA   - buffer area memory units, not used

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + DATA INITIALIZATIONS + + +
   !     standard aqt/usgs colors (interactor GCOLN)
   !               black,white,red,  green,blue, cyan, magen,yello,
   DATA lclr/0, 216, 40, 104, 168, 136, 200, 56, 72, 248, 184, 232, 24, 88, 120, 0/

   !     + + + END SPECIFCATIONS + + +

   !     clear error and warning flags
   EFlag = 0
   WFlag = 0

   !     transfer errfil to common
   STderr = Errfil

   INQUIRE(UNIT = STderr, OPENED=opn, NAME=exname)
   IF (opn) THEN
      WRITE(STderr, 99001) STderr, exname
      !               orang,brown,viole,grey, ltred,ltgrn,ltblu,x

      !     + + + OUTPUT FILES + + +
      99001 FORMAT(/, " GOPKS:Error file unit number", i5, " is already open.", /, 9X, &
            &"It will be used for error reporting.", /, 9X, "Its name is:", 5X, a)
   ELSE
      exname = "error.fil"
      OPEN(UNIT = STderr, FILE=exname)
      WRITE(STderr, 99002) STderr, exname
      99002 FORMAT(/, " GOPKS:Error file unit number", i5, " opened.", /, 9X, &
            &"It will be used for error reporting.", /, 9X, "Its name is:", 5X, a)
   END IF

   !     set clipping off- clipping not yet supported, may never be!
   CLipit = 0

   !     set non-standard polymarker option to OFF
   MRkopt = 0

   !     set default trarnsformation 0
   XWminv(0) = 0
   XWmaxv(0) = 1.0
   YWminv(0) = 0
   YWmaxv(0) = 1.0
   XVminv(0) = 0
   XVmaxv(0) = 1.0
   YVminv(0) = 0
   YVmaxv(0) = 1.0
   MXwxvv(0) = 1.0
   MYwyvv(0) = 1.0
   !     set current transformation to 0
   XWmin = XWminv(0)
   XWmax = XWmaxv(0)
   YWmin = YWminv(0)
   YWmax = YWmaxv(0)
   XVmin = XVminv(0)
   XVmax = XVmaxv(0)
   YVmin = YVminv(0)
   YVmax = YVmaxv(0)
   MXwxv = MXwxvv(0)
   MYwyv = MYwyvv(0)

   !     set workstation window and workstation
   !     viewport limits to zero.  can be used as flag to indicate lack
   !     of some information in later subprograms.
   DO i = 1, MXNTNR
      XWminv(i) = 0.0
      XWmaxv(i) = 0.0
      YWminv(i) = 0.0
      YWmaxv(i) = 0.0
      XVminv(i) = 0.0
      XVmaxv(i) = 0.0
      YVminv(i) = 0.0
      YVmaxv(i) = 0.0
   END DO

   DO i = 1, MXNWKS
      XNminv(i) = 0.0
      XNmaxv(i) = 0.0
      YNminv(i) = 0.0
      YNmaxv(i) = 0.0
      XDminv(i) = 0.0
      XDmaxv(i) = 0.0
      YDminv(i) = 0.0
      YDmaxv(i) = 0.0
   END DO

   !     set standard dos color taype and current color table
   DO i = 1, MXNWKS
      DO j = 0, 15
         DOsclr(i, j) = j
         CLrtab(i, j) = lclr(j + 1)
      END DO
   END DO

   !     a shrunk circle is used for marker 1.  a circle is used
   !     for 4 and an hourglass for 3 in place of an asterisk because
   !     a centered asterisk symbol is not available
   !     set base values for line width and marker height
   BSlinw = 0.015
   BSmrkh = 0.05

   !     set defualt values for character baseline
   CHarbx = 0.0
   CHarby = 0.0

   !     set default character height
   CHarh = 0.10

   !     set default factors for poly lines
   GLtype = FULL
   GLwid = 1.0
   LColor = BRIGHTWHITE
   PLwid = BSlinw

   !     set default factors for polymarkers
   MType = 1
   MArkh = BSmrkh
   MColor = BRIGHTWHITE
   MArksf = 1.0

   !     set default values for polyline and polymarker
   !     representations: bundled.
   DO i = 1, MXNWKS
      DO j = 1, MXNPLI
         LType(i, j) = 0
         LWidth(i, j) = 1.0
         ARplci(i, j) = LIGHTYELLOW
      END DO

      DO j = 1, MXNPMI
         ARmt(i, j) = 1
         ARms(i, j) = 1
         ARpmci(i, j) = LIGHTYELLOW
      END DO
   END DO

   !     set default hatch symbols

   !     set the default line patterns for interactor
   !     solid, dash, dot, mix, 1usr
   LInptr(1) = 0
   LInptr(2) = 2
   LInptr(3) = 1
   LInptr(4) = 3
   LInptr(5) = 4

   DO i = -9, -1
      MRkptr(i) = -i
   END DO
   MRkptr(0) = 0
   MRkptr(1) = 4
   MRkptr(2) = 1
   MRkptr(3) = 6
   MRkptr(4) = 3
   MRkptr(5) = 2

   !     set the open GKS flag
   GKsopn = 1

END SUBROUTINE gopks


SUBROUTINE gopwk(Wkid, Conid, Wtype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Wkid
   INTEGER :: Conid
   INTEGER, INTENT(IN) :: Wtype
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     open workstation, that is establish values about the work
   !     station that will be needed later.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WKID   - workstation identifier, user choice
   !     CONID  - connection identifier, use for file to write output to
   !     WTYPE  - workstation type, predefined number selected by user

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Wkid/=1) THEN
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX ONLY ONE WORKSTATION CAN BE USED AT A TIME")
      Wkid = 1
      EFlag = 1
   END IF

   !     set the state value for GKS and WORKSTATION
   GKsopn = 2
   WSstat(Wkid) = 1

   !     set type of workstation
   MOnvec(Wkid) = Wtype

   !     set background and foreground global color values

   CFore = IFrvec(Wkid)
   CBack = IBkvec(Wkid)

   !     set txpath to right
   TXpath = GRIGHT

   !     set horizontal text alignment to left
   TXalgh = GALEFT

   !     set vertical text alignment to base
   TXalgv = GABASE

   !     set text color
   TXcoli = BRIGHTWHITE

   !     set interior hatching style index to horizontal hatching
   FSindx = HAT00

   !     set interior style to hatched
   FStyle = HATCHED

END SUBROUTINE gopwk


SUBROUTINE gacwk(Wkid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   !
   ! Local variable declarations
   !
   INTEGER :: errind
   INTEGER, EXTERNAL :: infogr
   EXTERNAL ckwkid, gchjus, gclear, gdevic, getmon, ghcsel, grinit, gstfnt, gunit, scclal, shinit
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     activate the workstation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     WKID - WORKSTATION ID NUMBER

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL ckwkid(Wkid)

   !     get background color from the standard GKS location,
   !     that is index zero in the current color table for the
   !     workstaiton.

   CBack = CLrtab(Wkid, 0)

   IF (WSstat(Wkid) == 1) THEN
      !       work station is open.  activate the station

      !       clear AIDE screen
      CALL scclal
      !       init Interactor graphics
      CALL shinit(" ")
      CALL grinit(" ", 1280, 700, 16)
      IF (MOnvec(Wkid) == 1) THEN
         !         set device to screen only
         CALL ghcsel(1, 4)
         CALL gdevic("S")
      ELSE IF (MOnvec(Wkid) == 2) THEN
         !         output to standard printer
         CALL ghcsel(1, 4)
         CALL gdevic("PRN")
      ELSE IF (MOnvec(Wkid) == 3) THEN
         !         output to screen and plotter
         CALL ghcsel(1, 1)
         CALL gdevic(" ")
      ELSE IF (MOnvec(Wkid) == 4) THEN
         !         output to postscript printer
         CALL ghcsel(1, 2)
         CALL gdevic("PRN")
      ELSE IF (MOnvec(Wkid) == 5) THEN
         !         output raster print file
         CALL ghcsel(1, 4)
         CALL gdevic(" ")
      ELSE IF (MOnvec(Wkid) == 6) THEN
         !         output to postscript print file
         CALL ghcsel(1, 2)
         CALL gdevic(" ")
      END IF
      !       get information for this workstation
      WRITE(99, *) "INFOGR(7)  ", infogr(7)
      WRITE(99, *) "INFOGR(30) ", infogr(30)
      WRITE(99, *) "INFOGR(31) ", infogr(31)
      CALL getmon(MOnvec(Wkid), STderr, errind, MOnwid(Wkid), MOnhgt(Wkid), MOnlx(Wkid), &
            & MOnly(Wkid), IFrvec(Wkid), IBkvec(Wkid))

      !       clear Interactor graphics screen
      CALL gclear
      !       set interactor area based on graphics device width/height
      CALL gunit(0.0, 0.0, MOnwid(Wkid), MOnhgt(Wkid))
      !       use left justification for text
      CALL gchjus("L")
      !       set default character font and precision
      CALL gstfnt(1, 1)

      !       set workstation scale factors to 1.0 to prevent
      !       zero divides on user errors
      MXnxd = 1.0
      MYnyd = 1.0

      !       set state values for GKS and workstation to indicate that
      !       the work station is open and activated.
      GKsopn = 3
      WSstat(Wkid) = 2
   ELSE
      !       problem
      WRITE(STderr, 99001) Wkid

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Workstation number=", i5, " not open. Cannot", &
            " activate in GACWK.")
      EFlag = 1
   END IF

END SUBROUTINE gacwk


SUBROUTINE gstfnt(Font, Prec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Font
   INTEGER :: Prec
   !
   ! Local variable declarations
   !
   INTEGER :: ierr
   INTEGER, EXTERNAL :: infoer
   EXTERNAL gchset
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     choose a character set

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Font <= 1) THEN
      CALL gchset("simplexr.chr")
   ELSE IF (Font == 2) THEN
      CALL gchset("duplexr.chr")
   ELSE IF (Font == 3) THEN
      CALL gchset("triplexr.chr")
   ELSE IF (Font == 4) THEN
      CALL gchset("complexr.chr")
   END IF
   ierr = infoer(1)
   IF (ierr == 1 .OR. ierr == 2) THEN
      !       could not open character set
      WRITE(99, *) "ERR:XXX GSTFNT could not open character set", Font
   ELSE
      !       looking good
      WRITE(99, *) "INF:XXX GSTFNT using character set", Font, ierr
   END IF

END SUBROUTINE gstfnt


SUBROUTINE getmon(Monid, Stderr, Errind, Width, Height, Pixelx, Pixely, Forec, Backc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Monid
   INTEGER, INTENT(IN) :: Stderr
   INTEGER, INTENT(OUT) :: Errind
   REAL, INTENT(INOUT) :: Width
   REAL, INTENT(INOUT) :: Height
   INTEGER, INTENT(INOUT) :: Pixelx
   INTEGER, INTENT(INOUT) :: Pixely
   INTEGER, INTENT(OUT) :: Forec
   INTEGER, INTENT(OUT) :: Backc
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: infosc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get information for the given monitor id

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   WRITE(99, *) "GETMOD:MONID:", Monid
   Forec = 1
   Backc = 0
   IF (Monid < 0 .OR. Monid > 20) THEN
      !       monitor type unknown
      WRITE(Stderr, 99001) Monid

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Monitor type=", i5, " is unknown.")
      Errind = -1
   ELSE IF (Monid == 2) THEN
      !       laser jet
      Width = 10.5
      Height = 8.0
      Pixelx = 3150
      Pixely = 2400
      WRITE(Stderr, *) "GETMON:laser", Pixelx, Pixely, Width, Height
   ELSE IF (Monid == 3) THEN
      !       plotter
      Width = 10.50
      Height = 7.50
      Pixelx = 3360
      Pixely = 2400
      WRITE(Stderr, *) "GETMON:plotter", Pixelx, Pixely, Width, Height
   ELSE IF (Monid == 4) THEN
      !       postscript
      Width = 10.5
      Height = 7.50
      Pixelx = 3360
      Pixely = 2400
      WRITE(Stderr, *) "GETMON:postscript", Pixelx, Pixely, Width, Height
   ELSE
      !       ok monitor
      Width = 10.5
      Height = 8.0
      Pixelx = infosc(4)
      Pixely = infosc(5)
      WRITE(Stderr, *) "GETMON:monitor", Pixelx, Pixely, Width, Height
   END IF

END SUBROUTINE getmon


SUBROUTINE gclwk(Wkid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   EXTERNAL ckwkid, gpage, grquit, shquit
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     close workstation- that is bring back the orignial video
   !     mode when the workstation was activated.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WKID   - WORKSTATION ID NUMBER

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNAL + + +

   !     + + + END SPECIFICATIONS + + +

   CALL ckwkid(Wkid)

   !     shut down Interactor graphics
   CALL gpage(" ")
   CALL grquit
   CALL shquit(" ")
   !     set the state value for GKS and WORKSTATION
   GKsopn = 1
   WSstat(Wkid) = 0

END SUBROUTINE gclwk


SUBROUTINE gdawk(Wkid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     deactivate the workstation.  not clear what this means
   !     in our current context.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WKID   - WORKSTATION ID NUMBER

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   !     do nothing until we can determine what this subroutine means

END SUBROUTINE gdawk


SUBROUTINE gclrwk(Wkid, Cofl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   INTEGER :: Cofl
   EXTERNAL ckwkid, gclear
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     clear workstation.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WKID   - workstation id number
   !     COFL   - control flag for clearing action
   !              1: clear screen but leave the plot in memory.
   !              2: clear screen and the memory copy of it if any

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   WRITE(STderr, *) " GCLRWK: WKID=", Wkid

   CALL ckwkid(Wkid)

   !     clear Interactor graphics screen
   CALL gclear

END SUBROUTINE gclrwk


FUNCTION strsiz(Lchrhd, Chars)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Function and Dummy argument declarations
   !
   REAL :: strsiz
   REAL, INTENT(IN) :: Lchrhd
   CHARACTER(*) :: Chars
   !
   ! Local variable declarations
   !
   INTEGER :: itmp
   REAL :: rtmp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     returns length of string in inches

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + OUTPUT FORMATS + + +
   !2000 FORMAT (' strsiz:',I5,2F10.2,1X,A)

   !     + + + END SPECIFICATIONS + + +

   !     ???
   itmp = len(Chars)
   rtmp = itmp * 1.0 * Lchrhd / 6.0

   !     WRITE(STDERR,2000) ITMP,RTMP,LCHRHD,CHARS

   strsiz = rtmp

END FUNCTION strsiz


SUBROUTINE linwid(Lwide, Thick)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Lwide
   REAL :: Thick
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set line width

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LWIDE  - 0 - use thick, >0 thickness in pixels
   !     THICK  - line thickness in inches

   !     + + + END SPECIFICATIONS + + +

   !     **** nyi ****

END SUBROUTINE linwid


SUBROUTINE gpl(N, Px, Py)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: N
   REAL, INTENT(IN), DIMENSION(N) :: Px
   REAL, INTENT(IN), DIMENSION(N) :: Py
   !
   ! Local variable declarations
   !
   INTEGER :: i
   REAL :: xl, xr, yl, yr
   REAL, EXTERNAL :: xntoxd, xwtoxv, yntoyd, ywtoyv
   EXTERNAL gcoln, glinea, glityp, gmovea, linwid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     polyline- plot polyline in world coordinates

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     N      - number of points to plot
   !     PX     - array of x coordinates to plot
   !     PY     - array of y coordinates to plot

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     WRITE(99,*) 'gpl:',N,GLTYPE,LCOLOR
   !     WRITE(99,*) '    ',PX(1),PX(N),PY(1),PY(N)

   CALL linwid(0, PLwid)
   CALL gcoln(LColor)

   !     do simple approach first,  add optional clipping second.
   xl = Px(1)
   yl = Py(1)
   !     scale from world to device
   xl = xntoxd(xwtoxv(xl))
   yl = yntoyd(ywtoyv(yl))

   !     set line type
   CALL glityp(GLtype)
   !     move to the initial point
   CALL gmovea(xl, yl)

   DO i = 2, N
      xr = Px(i)
      yr = Py(i)
      xr = xntoxd(xwtoxv(xr))
      yr = yntoyd(ywtoyv(yr))
      !       IF (I .EQ. 2) THEN
      !         WRITE(99,*) GLTYPE,XL,XR,YL,YR
      !       END IF
      !       draw a line to the next point
      CALL glinea(xr, yr)
   END DO

END SUBROUTINE gpl


!     REAL FUNCTION SRMIN
!    I                   (NPTS, VALUE)

!     + + + PURPOSE + + +
!     Find the minimum value in a vector

!     + + + DUMMY ARGUMENTS + + +
!     INTEGER   NPTS
!     REAL      VALUE(NPTS)

!     + + + ARGUMENT DEFINITIONS + + +
!     NPTS   - number of items in vector value
!     VALUE  - vector with npnts items

!     + + + LOCAL VARIABLES + + +
!     INTEGER   I
!     REAL      TEMP

!     + + + INTRINSICS + + +
!     INTRINSIC   MIN

!     + + + END SPECIFICATIONS + + +

!     TEMP = 1.E30
!     DO 100 I=1,NPTS
!       TEMP = MIN(TEMP, VALUE(I))
!100  CONTINUE

!     SRMIN = TEMP

!     RETURN
!     END

!     REAL FUNCTION SRMAX
!    I                   (NPTS, VALUE)

!     + + + PURPOSE + + +
!     Find the maximum value in a vector

!     + + + DUMMY ARGUMENTS + + +
!     INTEGER   NPTS
!     REAL      VALUE(NPTS)

!     + + + ARGUMENT DEFINITIONS + + +
!     NPTS   - number of items in vector value
!     VALUE  - vector with npnts items

!     + + + LOCAL VARIABLES + + +
!     INTEGER   I
!     REAL      TEMP

!     + + + INTRINSICS + + +
!     INTRINSIC   MAX

!     + + + END SPECIFICATIONS + + +

!     TEMP = -1.E30
!     DO 100 I=1,NPTS
!       TEMP = MAX(TEMP, VALUE(I))
!100  CONTINUE

!     SRMAX = TEMP

!     RETURN
!     END

SUBROUTINE ckfai(Fai)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Fai
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check a fill area index

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FAI    - fill area index to check

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   OKflag = YES
   IF (Fai > MXNFAI .OR. Fai < 1) THEN
      WRITE(STderr, 99001) Fai, MXNFAI

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX FAI=", i5, " > maximum of", i5, " or < 1.")
      OKflag = NO
      EFlag = 1
      Fai = 1
   END IF

END SUBROUTINE ckfai


SUBROUTINE cktalh(Talh)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Talh
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check text hoizontal alingment

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TALH   - horizontal alignment code to check

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   OKflag = YES
   IF (Talh < GAHNOR .OR. Talh > GARITE) THEN
      WRITE(STderr, 99001) Talh

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Text hor. align. index=", i5, " < 0 or >3.")
      OKflag = NO
      EFlag = 1
      Talh = GALEFT
   END IF

END SUBROUTINE cktalh


SUBROUTINE ckfasi(Fasi)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Fasi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check fill area style index.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FASI   - fill area style index to check

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   OKflag = YES
   IF (Fasi < -8 .OR. Fasi > -1) THEN
      WRITE(STderr, 99001) Fasi

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Fill area style index=", i5, " < -8 or >-1.")
      OKflag = NO
      EFlag = 1
      Fasi = -1
   END IF

END SUBROUTINE ckfasi


SUBROUTINE ckfont(Font)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Font
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     CHECK THE FONT CODE

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FONT   - font number to check

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   OKflag = YES

   IF (Font < 0 .OR. Font > 9) THEN
      WRITE(STderr, 99001) Font

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Font number=", i5, " < 0 or > 9.")
      OKflag = NO
      EFlag = 1
      Font = 1
   END IF

END SUBROUTINE ckfont


SUBROUTINE ckprec(Prec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Prec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check the text percision. not used but included to support any calls

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PREC   - TEXT PRECISION CODE TO CHECK

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   OKflag = YES

   IF (Prec < GSTRP .OR. Prec > GSTRKP) THEN
      WRITE(STderr, 99001) Prec

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Precision code=", i5, " < 0 or > 2.")
      OKflag = NO
      EFlag = 1
      Prec = GSTRP
   END IF

END SUBROUTINE ckprec


SUBROUTINE ckmt(Mt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Mt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check the marker type code

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MT     - marker type code to check

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   OKflag = YES
   IF (Mt < -9 .OR. Mt > 5) THEN
      WRITE(STderr, 99001) Mt

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Marker type=", i5, " < -9 or > 5.")
      OKflag = NO
      EFlag = 1
      Mt = 0
   END IF

END SUBROUTINE ckmt


SUBROUTINE ckwkid(Wkid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Wkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check the work station id

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WKID   - workstation id number to check. must always be 1.

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   OKflag = YES
   IF (Wkid > MXNWKS .OR. Wkid < 1) THEN
      WRITE(STderr, 99001) Wkid, MXNWKS

      !     + + + END SPECIFICATIONS + + +
      99001 FORMAT(/, " ERR:XXX WKID=", i5, " > maximum of", i5, " or < 1.")
      OKflag = NO
      EFlag = 1
      Wkid = 1
   END IF

END SUBROUTINE ckwkid


SUBROUTINE cktxi(Txi)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Txi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check the text index

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TXI   - text index to check

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   OKflag = YES
   IF (Txi > MXNTXI .OR. Txi < 1) THEN
      WRITE(STderr, 99001) Txi, MXNTXI

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX TXI=", i5, " > maximum of", i5, " or < 1.")
      OKflag = NO
      EFlag = 1
      Txi = 1
   END IF

END SUBROUTINE cktxi


SUBROUTINE ckpli(Pli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Pli
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     CHECK THE POLYLINE INDEX

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PLI    - POLYLINE INDEX TO CHECK

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   OKflag = YES
   IF (Pli > MXNPLI .OR. Pli < 1) THEN
      WRITE(STderr, 99001) Pli, MXNPLI

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX PLI=", i5, " > maximum of", i5, " or < 1.")
      OKflag = NO
      EFlag = 1
      Pli = 1
   END IF

END SUBROUTINE ckpli


SUBROUTINE ckpmi(Pmi)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Pmi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     CHECK THE POLYMARKER INDEX

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PMI - polymarker index to check

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   OKflag = YES
   IF (Pmi > MXNPMI .OR. Pmi <= 0) THEN
      WRITE(STderr, 99001) Pmi, MXNPMI

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX PMI=", i5, " > maximum of", i5, " or < 1")
      OKflag = NO
      EFlag = 1
      Pmi = 1
   END IF

END SUBROUTINE ckpmi


SUBROUTINE cktnr(Tnr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Tnr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check the window, the normalization index

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TNR    - transformation index to check

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   OKflag = YES
   IF (Tnr == 0) THEN
      WRITE(STderr, 99002)
      99002 FORMAT(/, " WRN:XXX Normalization transformation number= 0 ", "cannot be changed.")
      WFlag = 1
   ELSE IF (Tnr > MXNTNR .OR. Tnr < 1) THEN
      WRITE(STderr, 99001) Tnr, MXNTNR

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX TNR=", i5, " > maximum of", i5, " or < 1")
      OKflag = NO
      EFlag = 1
      Tnr = 1
   END IF

END SUBROUTINE cktnr


SUBROUTINE ckci(Ci)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Ci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check the color index

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CI - color index to check

   !     + + + PARAMETERS + + +

   !     + + + END SPECIFICATIONS + + +

   OKflag = YES
   IF (Ci < 0 .OR. Ci > 15) THEN
      WRITE(STderr, 99001) Ci

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Color index=", i5, " < 0 or > 15.")
      OKflag = NO
      EFlag = 1
      Ci = LIGHTYELLOW
   END IF

END SUBROUTINE ckci


SUBROUTINE gqdsp(Devcod, Err, Dcunit, Rx, Ry, Lx, Ly)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Devcod
   INTEGER, INTENT(OUT) :: Err
   INTEGER, INTENT(OUT) :: Dcunit
   REAL, INTENT(OUT) :: Rx
   REAL, INTENT(OUT) :: Ry
   INTEGER, INTENT(OUT) :: Lx
   INTEGER, INTENT(OUT) :: Ly
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: wkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire about the display characteristics

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DEVCND - work station type-integer*4 defines a particular
   !              plotting device
   !     ERR    - 0 no error, 8 system not opened, 22- invalid
   !     DCUNIT - 0 meters, 1 other
   !     RX, RY - max hor and vertical size, convient units
   !     LX, LY - max hor and vertical size, raster units, pixels

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA wkid/1/

   !     + + + END SPECIFICATIONS + + +

   IF (GKsopn < 2) THEN
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX GQDSP cannot respond because no workstation", " is open.")
      Err = 8
      EFlag = 1
      RETURN
   END IF

   !     ONLY ONE WORKSTATION CAN BE OPEN AND IT MUST BE WKID=1.
   IF (Devcod/=MOnvec(wkid)) THEN
      WRITE(STderr, 99002) Devcod, MOnvec(wkid)
      99002 FORMAT(/, " ERR:XXX GQDSP expected display type=", i5, " but found", &
            "display type=", i5, &
            &" instead.")
      Err = 22
      EFlag = 1
      RETURN
   END IF

   !     UNITS ARE NOT METERS- THEY ARE INCHES
   Dcunit = 1
   Rx = MOnwid(wkid)
   Ry = MOnhgt(wkid)
   Lx = MOnlx(wkid)
   Ly = MOnly(wkid)
   Err = 0

END SUBROUTINE gqdsp


SUBROUTINE gqchb(Errind, Chbx, Chby)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   REAL, INTENT(OUT) :: Chbx
   REAL, INTENT(OUT) :: Chby
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire character base vector.  not clear why this is
   !     needed but it is requested.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ERRIND - error indicator
   !     CHBX   - character base vector horizontal component
   !     CHBY   - character base vector vertical component

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (GKsopn/=3) THEN
      Errind = 8
      EFlag = 1
   ELSE
      Errind = 0
      Chbx = CHarbx
      Chby = CHarby
   END IF

END SUBROUTINE gqchb


SUBROUTINE gclks
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'

   !     + + + PURPOSE + + +
   !     stop working with GKS

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (EFlag/=0) THEN
      WRITE(*, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " Please check error file.  Errors have been logged.")
   END IF
   IF (WFlag/=0) THEN
      WRITE(*, 99002)
      99002 FORMAT(/, " Please check error file.  Warnings have been logged.")
   END IF
   CLOSE(STderr)
   GKsopn = 0

END SUBROUTINE gclks


SUBROUTINE gesc(Fctid, Lidr, Idr, Modr, Lodr, Odr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lidr
   INTEGER, INTENT(IN) :: Modr
   INTEGER :: Fctid
   CHARACTER(80), DIMENSION(Lidr) :: Idr
   INTEGER :: Lodr
   CHARACTER(80), DIMENSION(Modr) :: Odr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     ???

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ESCAPE - standard way of performing non-standard functions
   !     make dummy for now
   !     FCTID  -
   !     LIDR   -
   !     IDR    -
   !     MODR   -
   !     LODR   -
   !     ODR    -

   !     + + + END SPECIFICATIONS + + +

END SUBROUTINE gesc


SUBROUTINE gswn(Tnr, Xmin, Xmax, Ymin, Ymax)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Tnr
   REAL, INTENT(IN) :: Xmin
   REAL, INTENT(IN) :: Xmax
   REAL, INTENT(IN) :: Ymin
   REAL, INTENT(IN) :: Ymax
   EXTERNAL cktnr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Set window in world coordinates

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL cktnr(Tnr)
   XWminv(Tnr) = Xmin
   XWmaxv(Tnr) = Xmax
   YWminv(Tnr) = Ymin
   YWmaxv(Tnr) = Ymax

   !     attempt to set the scale factors
   IF (abs(XVminv(Tnr)) > 1.0E-30 .OR. abs(XVmaxv(Tnr)) > 1.0E-30) THEN
      !       viewport is known
      MXwxvv(Tnr) = (XVmaxv(Tnr) - XVminv(Tnr)) / (Xmax - Xmin)
      MYwyvv(Tnr) = (YVmaxv(Tnr) - YVminv(Tnr)) / (Ymax - Ymin)
   END IF

END SUBROUTINE gswn


SUBROUTINE gsvp(Tnr, Xmin, Xmax, Ymin, Ymax)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Tnr
   REAL, INTENT(IN) :: Xmin
   REAL, INTENT(IN) :: Xmax
   REAL, INTENT(IN) :: Ymin
   REAL, INTENT(IN) :: Ymax
   EXTERNAL cktnr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set the viewpoint in normalized device co-ordinates of the
   !     specified normalization transformation.  note:this sets the
   !     relationship between the aspect of the world view and the
   !     aspect of all other representations.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL cktnr(Tnr)
   XVminv(Tnr) = Xmin
   XVmaxv(Tnr) = Xmax
   YVminv(Tnr) = Ymin
   YVmaxv(Tnr) = Ymax
   !     attempt to set the scale factors
   IF (abs(XWminv(Tnr)) > 1.0E-30 .OR. abs(XWmaxv(Tnr)) > 1.0E-30) THEN
      !       viewport is known
      MXwxvv(Tnr) = (Xmax - Xmin) / (XWmaxv(Tnr) - XWminv(Tnr))
      MYwyvv(Tnr) = (Ymax - Ymin) / (YWmaxv(Tnr) - YWminv(Tnr))
   END IF

END SUBROUTINE gsvp


SUBROUTINE gswkwn(Wkid, Xmin, Xmax, Ymin, Ymax)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   REAL, INTENT(IN) :: Xmin
   REAL, INTENT(IN) :: Xmax
   REAL, INTENT(IN) :: Ymin
   REAL, INTENT(IN) :: Ymax
   EXTERNAL ckwkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set the workstation window and compute scale factors if
   !     possible

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL ckwkid(Wkid)
   XNminv(Wkid) = Xmin
   XNmaxv(Wkid) = Xmax
   YNminv(Wkid) = Ymin
   YNmaxv(Wkid) = Ymax
   XNmin = Xmin
   XNmax = Xmax
   YNmin = Ymin
   YNmax = Ymax
   !      CALL GAREA (XMIN,YMIN,XMAX,1.0)
   WRITE(99, *) "GSWKWN:", Xmin, Xmax, Ymin, Ymax
   IF (abs(XNminv(Wkid)) > 1.0E-30 .OR. abs(XNmaxv(Wkid)) > 1.0E-30) THEN
      IF (abs(XDminv(Wkid)) > 1.0E-30 .OR. abs(XDmaxv(Wkid)) > 1.0E-30) THEN
         !         we can compute the scale factors
         MXnxd = (XDmaxv(Wkid) - XDminv(Wkid)) / (XNmaxv(Wkid) - XNminv(Wkid))
         MYnyd = (YDmaxv(Wkid) - YDminv(Wkid)) / (YNmaxv(Wkid) - YNminv(Wkid))
      END IF
   END IF
   WRITE(99, *) "      :", MXnxd, MYnyd

END SUBROUTINE gswkwn


SUBROUTINE gswkvp(Wkid, Xmin, Xmax, Ymin, Ymax)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   REAL, INTENT(IN) :: Xmin
   REAL, INTENT(IN) :: Xmax
   REAL, INTENT(IN) :: Ymin
   REAL, INTENT(IN) :: Ymax
   EXTERNAL ckwkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set the workstation viewport

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +
   !     EXTERNAL   GUNIT

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL ckwkid(Wkid)
   XDminv(Wkid) = Xmin
   XDmaxv(Wkid) = Xmax
   YDminv(Wkid) = Ymin
   YDmaxv(Wkid) = Ymax
   XDmin = Xmin
   XDmax = Xmax
   YDmin = Ymin
   YDmax = Ymax
   !      CALL GUNIT (XMIN,YMIN,XMAX,YMAX)
   WRITE(99, *) "GSWKVP:", Xmin, Xmax, Ymin, Ymax
   IF (abs(XNminv(Wkid)) > 1.0E-30 .OR. abs(XNmaxv(Wkid)) > 1.0E-30) THEN
      IF (abs(XDminv(Wkid)) > 1.0E-30 .OR. abs(XDmaxv(Wkid)) > 1.0E-30) THEN
         !         we can compute the scale factors
         MXnxd = (XDmaxv(Wkid) - XDminv(Wkid)) / (XNmaxv(Wkid) - XNminv(Wkid))
         MYnyd = (YDmaxv(Wkid) - YDminv(Wkid)) / (YNmaxv(Wkid) - YNminv(Wkid))
      END IF
   END IF
   WRITE(99, *) "      :", MXnxd, MYnyd

END SUBROUTINE gswkvp


SUBROUTINE gselnt(Tnr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Tnr
   EXTERNAL cktnr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Select normalization transformation.  Define the global
   !     values for the co-ordinate transformations

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL cktnr(Tnr)
   XWmin = XWminv(Tnr)
   XWmax = XWmaxv(Tnr)
   YWmin = YWminv(Tnr)
   YWmax = YWmaxv(Tnr)
   XVmin = XVminv(Tnr)
   XVmax = XVmaxv(Tnr)
   YVmin = YVminv(Tnr)
   YVmax = YVmaxv(Tnr)
   MXwxv = MXwxvv(Tnr)
   MYwyv = MYwyvv(Tnr)

   IF (abs(MXwxv) < 1.0E-30) THEN
      WRITE(STderr, 99001) Tnr

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Scale factor for Norm. tran. number=", i5, /, 5X, &
            " x-axis undefined.")
      EFlag = 1
      MXwxv = 1.0
   END IF
   IF (abs(MYwyv) < 1.0E-30) THEN
      WRITE(STderr, 99002) Tnr
      99002 FORMAT(/, " ERR:XXX Scale factor for Norm. tran. number=", i5, /, 5X, &
            " y-axis undefined.")
      EFlag = 1
      MYwyv = 1.0
   END IF

END SUBROUTINE gselnt


FUNCTION xwtoxv(Xw)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Function and Dummy argument declarations
   !
   REAL :: xwtoxv
   REAL, INTENT(IN) :: Xw
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     transform an x-axis value from world to NDC

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   xwtoxv = XVmin + MXwxv * (Xw - XWmin)

END FUNCTION xwtoxv


FUNCTION xvtoxw(Xv)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Function and Dummy argument declarations
   !
   REAL :: xvtoxw
   REAL, INTENT(IN) :: Xv
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     transform an x-axis value from NCD to world

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   xvtoxw = XWmin + (Xv - XVmin) / MXwxv

END FUNCTION xvtoxw


FUNCTION xntoxd(Xn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Function and Dummy argument declarations
   !
   REAL :: xntoxd
   REAL, INTENT(IN) :: Xn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     transform an x-axis value from NDC to device

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   xntoxd = XDmin + MXnxd * (Xn - XNmin)

END FUNCTION xntoxd


FUNCTION ywtoyv(Yw)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Function and Dummy argument declarations
   !
   REAL :: ywtoyv
   REAL, INTENT(IN) :: Yw
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     transform a y-axis value from world to NDC

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   ywtoyv = YVmin + MYwyv * (Yw - YWmin)

END FUNCTION ywtoyv


FUNCTION yvtoyw(Yv)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Function and Dummy argument declarations
   !
   REAL :: yvtoyw
   REAL, INTENT(IN) :: Yv
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     transform a y-axis value from NDC to world

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   yvtoyw = YWmin + (Yv - YVmin) / MYwyv

END FUNCTION yvtoyw


FUNCTION yntoyd(Yn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Function and Dummy argument declarations
   !
   REAL :: yntoyd
   REAL, INTENT(IN) :: Yn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     transform a y-axis value from NDC to device

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   yntoyd = YDmin + MYnyd * (Yn - YNmin)

END FUNCTION yntoyd


FUNCTION xdtoxn(Xd)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Function and Dummy argument declarations
   !
   REAL :: xdtoxn
   REAL, INTENT(IN) :: Xd
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     transform a x-axis value from device to NDC

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   xdtoxn = XNmin + (Xd - XDmin) / MXnxd

END FUNCTION xdtoxn


FUNCTION ydtoyn(Yd)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Function and Dummy argument declarations
   !
   REAL :: ydtoyn
   REAL, INTENT(IN) :: Yd
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     transform a y-axis value from device to NDC

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   ydtoyn = YNmin + (Yd - YDmin) / MYnyd

END FUNCTION ydtoyn


SUBROUTINE gpm(N, Px, Py)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: N
   REAL, INTENT(IN), DIMENSION(N) :: Px
   REAL, INTENT(IN), DIMENSION(N) :: Py
   !
   ! Local variable declarations
   !
   REAL :: d, xdl, xdr, ydl, ydr
   INTEGER :: i
   EXTERNAL gchsiz, gcoln, gmark1
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     polymarker - uses non-standard option flag.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     N      - number of points to plot
   !     PX     - array of x coordinates to plot
   !     PY     - array of y coordinates to plot

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + ++

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     set the foreground color for the marker
   CALL gcoln(MColor)
   !     set marker size
   CALL gchsiz(MArkh, MArkh)

   xdl = Px(1)
   ydl = Py(1)
   !     draw the marker
   CALL gmark1(MType, MArkh, xdl, ydl)
   DO i = 2, N
      xdr = Px(i)
      ydr = Py(i)
      IF (MRkopt == 1) THEN
         !         find square of straightline distance from last point marked
         d = (xdr - xdl)**2 + (ydr - ydl)**2
         WRITE(STderr, *) " D=", d, 4. * MArkh**2
         IF (d > 4.0 * MArkh**2) THEN
            !           mark the point- it is more than twice the marker height
            !           away from the center of the previous marker
            !           draw the marker
            CALL gmark1(MType, MArkh, xdr, ydr)
            !           update the last point marked
            xdl = xdr
            ydl = ydr
         END IF
      ELSE
         !         mark every point
         CALL gmark1(MType, MArkh, xdr, ydr)
      END IF
   END DO

END SUBROUTINE gpm


SUBROUTINE gsplr(Wkid, Pli, Ltyp, Lwid, Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   INTEGER :: Pli
   INTEGER, INTENT(INOUT) :: Ltyp
   REAL, INTENT(IN) :: Lwid
   INTEGER :: Coli
   EXTERNAL ckci, ckpli, ckwkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set polyline representation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL ckpli(Pli)
   CALL ckwkid(Wkid)
   CALL ckci(Coli)
   IF (Ltyp/=1) THEN
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " WRN:XXX Only FULL lines supported now. Line type set", " to 1.")
      Ltyp = FULL
   END IF

   LType(Wkid, Pli) = Ltyp
   LWidth(Wkid, Pli) = Lwid
   ARplci(Wkid, Pli) = Coli

END SUBROUTINE gsplr


SUBROUTINE gspli(Index)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Index
   EXTERNAL ckpli
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set polyline index

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDEX  - ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL ckpli(Index)

   IF (WKmode(1) == GBUNDL) THEN
      IF (GLtype >= 1 .AND. GLtype <= 5) THEN
         !         set the pattern for the line
         GLtype = LInptr(LType(1, Index))
      ELSE
         WRITE(STderr, 99001) GLtype, FULL

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(/, " ERR:XXX Invalid line type=", i5, " GSPLI. Reset to", i3)
         EFlag = 1
         GLtype = FULL
      END IF
   END IF

   IF (WKmode(2) == GBUNDL) PLwid = BSlinw * LWidth(1, Index)

   IF (WKmode(3) == GBUNDL) LColor = CLrtab(1, ARplci(1, Index))

END SUBROUTINE gspli


SUBROUTINE gscr(Wkid, Ci, Cr, Cg, Cb)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   INTEGER :: Ci
   REAL :: Cr
   REAL :: Cg
   REAL :: Cb
   EXTERNAL ckci, ckwkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set color representation. also set background color if CI=0

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL ckwkid(Wkid)
   CALL ckci(Ci)

   !     *** not implemented for interactor

END SUBROUTINE gscr


SUBROUTINE gspmr(Wkid, Pmi, Mtyp, Mszsf, Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   INTEGER :: Pmi
   INTEGER :: Mtyp
   REAL, INTENT(IN) :: Mszsf
   INTEGER :: Coli
   EXTERNAL ckci, ckmt, ckpmi, ckwkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set polymarker representation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL ckwkid(Wkid)
   CALL ckpmi(Pmi)
   CALL ckci(Coli)
   CALL ckmt(Mtyp)
   ARmt(Wkid, Pmi) = MRkptr(Mtyp)
   ARms(Wkid, Pmi) = Mszsf
   ARpmci(Wkid, Pmi) = Coli

END SUBROUTINE gspmr


SUBROUTINE gspmi(Index)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Index
   EXTERNAL ckpmi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set polymarker index

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL ckpmi(Index)
   IF (WKmode(4) == GBUNDL) MType = ARmt(1, Index)
   IF (WKmode(5) == GBUNDL) MArkh = BSmrkh * ARms(1, Index)
   IF (WKmode(6) == GBUNDL) MColor = CLrtab(1, ARpmci(1, Index))

END SUBROUTINE gspmi


SUBROUTINE gschh(Chh)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Chh
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set character height- in world units.  unclear as to
   !     what this means when the characters are not vertical or
   !     horizontal.  we will convert to device units here
   !     remember only one work station can be open at a time
   !     in this simple version of GKS.  Therefore conversion to
   !     device co-ordinates is always possible!

   !     the information I have on GKS does not make clear which
   !     of the two world values are to be used for character
   !     height!  I assume that the vertical, y, direction is always
   !     used, no matter what the orientation of the text is to be.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   CHarh = Chh
   CHarhd = 50.0 * CHarh * MYwyv

   !     WRITE(99,*) 'GSCHH:',CHARH,MYWYV,MYNYD,CHARHD

END SUBROUTINE gschh


SUBROUTINE gschup(Chux, Chuy)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Chux
   REAL, INTENT(IN) :: Chuy
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: dxv, dyv, theta
   REAL(KIND=REAL64), SAVE :: fac
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set character up vector

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA fac/57.29577951/

   !     + + + END SPECIFICATIONS + + +
   CHarux = Chux
   CHaruy = Chuy

   !     CONVERT TO NDC CO-ORDINATES AND THEN DETERMINE THE ANGLE.
   dxv = MXwxv * dble(CHarux)
   dyv = MYwyv * dble(CHaruy)
   theta = fac * datan2(dyv, dxv)
   IF (theta < 0) theta = theta + 360.D0
   TXangl = theta - 90.
   IF (abs(TXangl) <= 1.E-5) TXangl = 0.E0
   IF (TXangl < 0.0) TXangl = TXangl + 360.

END SUBROUTINE gschup


SUBROUTINE gstxp(Txp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Txp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set text path

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + END SPECIFICATIONS + + +

   !     only support characters from right to left relative to the
   !     character up vector at this time
   IF (Txp/=GRIGHT) THEN
      WRITE(STderr, 99001) Txp

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Text path code=", i5, " not yet supported.", /, 5X, &
            &"Only support text path:right.")
      EFlag = 1
      Txp = GRIGHT
   END IF
   TXpath = Txp

END SUBROUTINE gstxp


SUBROUTINE gstxal(Txalh, Txalv)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Txalh
   INTEGER, INTENT(IN) :: Txalv
   EXTERNAL cktalh
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set text alignment

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL cktalh(Txalh)
   IF (OKflag == YES) THEN
      TXalgh = Txalh
   ELSE
      TXalgh = GALEFT
   END IF
   IF (Txalv/=GABASE .AND. Txalv/=GAVNOR) THEN
      WRITE(STderr, 99001) Txalv

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Vertical text alignment code=", i5, " not yet", "supported.", /, 5X&
            , &
            &"Only support vert. text alignm: base.")
      EFlag = 1
      TXalgv = GABASE
   END IF
   TXalgv = GABASE

END SUBROUTINE gstxal


SUBROUTINE gstxi(Index)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Index
   EXTERNAL cktxi, gstfnt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set text index.  since only one workstation is permitted
   !     using the SVS graphics, this subroutine will set
   !     global values directly.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL cktxi(Index)
   TXindx = Index
   IF (WKmode(7) == GBUNDL) THEN
      TXfont = TXfnta(1, Index)
      TXprec = TXprca(1, Index)
      CALL gstfnt(TXfont, TXprec)
   END IF
   IF (WKmode(8) == GBUNDL) TXexpf = ARcef(1, Index)
   IF (WKmode(9) == GBUNDL) TXspcf = ARcs(1, Index)
   IF (WKmode(10) == GBUNDL) TXcoli = CLrtab(1, ARtci(1, Index))

END SUBROUTINE gstxi


SUBROUTINE gsclip(Clsw)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Clsw
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set clipping indicator

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Clsw/=GNCLIP .AND. Clsw/=GCLIP) THEN
      WRITE(STderr, 99001) Clsw

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " WRN:XXX Clipping indicator neither CLIP nor NOCLIP", " in GSCLIP.", /, 5X, &
            &"NOCLIP used.")
      WFlag = 1
      CLipit = GNCLIP
   ELSE
      CLipit = Clsw
   END IF

END SUBROUTINE gsclip


SUBROUTINE gstxr(Wkid, Txi, Font, Prec, Chxp, Chsp, Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   INTEGER :: Txi
   INTEGER :: Font
   INTEGER, INTENT(IN) :: Prec
   REAL, INTENT(IN) :: Chxp
   REAL, INTENT(IN) :: Chsp
   INTEGER :: Coli
   EXTERNAL ckci, ckfont, cktxi, ckwkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set text representation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL ckwkid(Wkid)
   CALL cktxi(Txi)
   !        TXFONT -I*4- TEXT FONT NUMBER
   !        TXPREC -I*4- TEXT PRECISION NUMBER; 0 STRING, 1 CHAR, 2 STROKE
   !        ARCEF   R*4 -TEXT EXPANSION FACTOR- RELATIVE NUMBER
   !        ARCS    R*4  TEXT SPACING FACTOR
   !        ARTCI   I*4  POINTER TO THE CURRENT COLOR TABLE: 0-15

   CALL ckfont(Font)
   TXfnta(Wkid, Txi) = Font

   IF (Prec < 0 .OR. Prec > 2) THEN
      WRITE(STderr, 99001) Prec

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Text precision=", i5, " < 0 or > 2.")
      EFlag = 1
      TXprca(Wkid, Txi) = 0
      WFlag = 1
      WRITE(STderr, 99002)
   ELSE
      TXprca(Wkid, Txi) = Prec
      WFlag = 1
      WRITE(STderr, 99002)
   END IF
   ARcef(Wkid, Txi) = Chxp
   ARcs(Wkid, Txi) = Chsp
   WRITE(STderr, 99003)
   99003 FORMAT(/, " WRN:XXX In GSTXR character spacing change not", " supported.")
   WFlag = 1

   CALL ckci(Coli)
   ARtci(Wkid, Txi) = Coli
   99002 FORMAT(/, " WRN:XXX Text precision ignored in this GKS interface.")

END SUBROUTINE gstxr


SUBROUTINE gtx(Px, Py, Chars)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   REAL :: Px
   REAL :: Py
   CHARACTER(*) :: Chars
   !
   ! Local variable declarations
   !
   REAL :: slen, xd, yd
   REAL, EXTERNAL :: strsiz, xntoxd, xwtoxv, yntoyd, ywtoyv
   EXTERNAL gchoua, gchrot, gchsiz, gcoln, glityp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Output graphics text.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PX     - x coordinate for start of text
   !     PX     - y coordinate for start of text
   !     CHARS  - text being output

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     set base vector values in common
   CHarbx = Px
   CHarby = Py

   !     no clipping in this routine because we have no control over
   !     the inner workings of the symbol subroutine.
   xd = xntoxd(xwtoxv(Px))
   yd = yntoyd(ywtoyv(Py))

   !     make adjustments for alignment support so far
   IF (TXpath == 0) THEN
      IF (TXalgh == 1 .OR. TXalgh == 0) THEN
      ELSE IF (TXalgh == 2) THEN
         !         center the string on the point
         slen = strsiz(CHarhd, Chars)
         xd = xd - 0.5 * slen
      ELSE
         !         set string so point is in the right
         slen = strsiz(CHarhd, Chars)
         xd = xd - slen
      END IF
   END IF

   !     set color, size, and rotation
   CALL gcoln(TXcoli)
   CALL gchsiz(CHarhd, CHarhd)
   CALL gchrot(TXangl)
   !     set line type to solid
   CALL glityp(0)
   !     output the text
   !     WRITE(99,*) 'gtx:',XD,YD,CHARS
   CALL gchoua(xd, yd, Chars)
   !     set line type to user spec
   CALL glityp(GLtype)

END SUBROUTINE gtx


SUBROUTINE gsln(Ltyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ltyp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set line type - individual access

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (WKmode(1)/=GINDIV) THEN
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GSLN working mode is: bundled.")
      EFlag = 1
   ELSE IF (Ltyp >= 1 .AND. Ltyp <= 5) THEN
      !         set the pattern for the line
      GLtype = LInptr(Ltyp)
   ELSE
      !         unknown pattern, set to solid
      WRITE(STderr, 99002) GLtype, FULL
      99002 FORMAT(/, " ERR:XXX Invalid line type=", i5, " in GSLN. Reset to", i3)
      EFlag = 1
      GLtype = FULL
   END IF

END SUBROUTINE gsln


SUBROUTINE gslwsc(Lwid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Lwid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set linewidth scale factor- individual

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (WKmode(2) == GINDIV) THEN
      PLwid = Lwid * BSlinw
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GSLWSC working mode is: bundled.")
      EFlag = 1
   END IF

END SUBROUTINE gslwsc


SUBROUTINE gsplci(Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Coli
   EXTERNAL ckci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set polyline color index

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (WKmode(3) == GINDIV) THEN
      CALL ckci(Coli)
      LColor = CLrtab(1, Coli)
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GSPLCI working mode is: bundled.")
      EFlag = 1
   END IF

END SUBROUTINE gsplci


SUBROUTINE gsmk(Mtyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Mtyp
   EXTERNAL ckmt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set marker type

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (WKmode(4) == GINDIV) THEN
      CALL ckmt(Mtyp)
      MType = MRkptr(Mtyp)
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In MTYP working mode is:bundled.")
      EFlag = 1
   END IF

END SUBROUTINE gsmk


SUBROUTINE gsmksc(Mszsf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Mszsf
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set marker scale factor

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (WKmode(5) == GINDIV) THEN
      MArksf = Mszsf
      !       SET THE CURRENT MARKER HEIGHT DIRECTLY
      MArkh = MArksf
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GSMKSC working mode is:bundled.")
      EFlag = 1
   END IF

END SUBROUTINE gsmksc


SUBROUTINE gspmci(Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Coli
   EXTERNAL ckci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set polymarker color index individual

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (WKmode(6) == GINDIV) THEN
      CALL ckci(Coli)
      MColor = CLrtab(1, Coli)
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GSPMCI working mode is:bundled.")
      EFlag = 1
   END IF

END SUBROUTINE gspmci


SUBROUTINE gstxfp(Font, Prec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Font
   INTEGER :: Prec
   EXTERNAL ckfont, ckprec, gstfnt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set text font and precision individual

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (WKmode(7) == GINDIV) THEN
      CALL ckfont(Font)
      CALL ckprec(Prec)
      TXfont = Font
      TXprec = Prec
      CALL gstfnt(TXfont, TXprec)
      WRITE(STderr, 99002)
      99002 FORMAT(/, " WRN:XXX In GSTXFP text precision ignored.  Only the", " font number", /, 5X&
            , &
            &"has meaning in this GKS interface.")
      WFlag = 1
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GSTXFP working mode is:bundled.")
      EFlag = 1
   END IF

END SUBROUTINE gstxfp


SUBROUTINE gschxp(Chxp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Chxp
   EXTERNAL setasp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set character expansion factor individual

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (WKmode(8) == GINDIV) THEN
      TXexpf = Chxp
      CALL setasp(TXexpf)
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GSCHXP working mode is:bundled.")
      EFlag = 1
   END IF

END SUBROUTINE gschxp


SUBROUTINE gschsp(Chsp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Chsp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set character spacing individual. variable character spacing
   !     not supported

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (WKmode(9) == GINDIV) THEN
      TXspcf = Chsp
      WRITE(STderr, 99002)
      WFlag = 1
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GSCHSP working mode is:bundled.")
      WRITE(STderr, 99002)
      EFlag = 1
      WFlag = 1
   END IF
   99002 FORMAT(/, " WRN:XXX In GSCHCP character spacing change not", " supported.")

END SUBROUTINE gschsp


SUBROUTINE gstxci(Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Coli
   EXTERNAL ckci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set text color index individual

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (WKmode(10) == GINDIV) THEN
      CALL ckci(Coli)
      TXcoli = CLrtab(1, Coli)
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GSTXCI working mode is:bundled.")
      EFlag = 1
   END IF

END SUBROUTINE gstxci


SUBROUTINE gsfais(Ints)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ints
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set fill area interior style individual.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (WKmode(11)/=GINDIV) THEN
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GSFAIS working mode is:bundled.")
      EFlag = 1
   ELSE IF (Ints/=HOLLOW .AND. Ints/=HATCHED .AND. Ints/=SOLID .AND. Ints/=XHATCH) THEN
      WRITE(STderr, 99002)
      99002 FORMAT(/, " ERR:XXX Fill area style must be: HOLLOW, HATCHED,", " or SOLID.")
      EFlag = 1
   ELSE
      FStyle = Ints
   END IF

END SUBROUTINE gsfais


SUBROUTINE gsfasi(Styli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Styli
   EXTERNAL ckfasi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set fill area style index individual

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (WKmode(12) == GINDIV) THEN
      CALL ckfasi(Styli)
      IF (OKflag == YES) FSindx = Styli
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GSFASI working mode is:bundled.")
      EFlag = 1
   END IF

END SUBROUTINE gsfasi


SUBROUTINE gsfaci(Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Coli
   EXTERNAL ckci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set fill area color index individual

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (WKmode(13) == GINDIV) THEN
      CALL ckci(Coli)
      IF (OKflag == YES) FColi = CLrtab(1, Coli)
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GSFACI working mode is:bundled.")
      EFlag = 1
   END IF

END SUBROUTINE gsfaci


SUBROUTINE gsfar(Wkid, Fai, Ints, Styli, Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   INTEGER :: Fai
   INTEGER, INTENT(IN) :: Ints
   INTEGER :: Styli
   INTEGER :: Coli
   EXTERNAL ckci, ckfai, ckfasi, ckwkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set fill area representation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL ckwkid(Wkid)
   CALL ckci(Coli)
   CALL ckfasi(Styli)
   CALL ckfai(Fai)

   IF (Ints/=HOLLOW .AND. Ints/=HATCHED .AND. Ints/=SOLID) THEN
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Fill area style must be: HOLLOW, HATCHED,", " or SOLID.")
      EFlag = 1
      FIntsa(Wkid, Fai) = HOLLOW
   ELSE
      FIntsa(Wkid, Fai) = Ints
   END IF

   FSinda(Wkid, Fai) = Styli
   FColia(Wkid, Fai) = Coli

END SUBROUTINE gsfar


SUBROUTINE gsfai(Index)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Index
   EXTERNAL ckfai
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set fill area index bundled

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     aspects that are marked individual are not changed.  no warning
   !     given
   CALL ckfai(Index)
   FAindx = Index
   IF (WKmode(11) == GBUNDL) FStyle = FIntsa(1, Index)
   IF (WKmode(12) == GBUNDL) FSindx = FSinda(1, Index)
   IF (WKmode(13) == GBUNDL) FColi = CLrtab(1, FColia(1, Index))

END SUBROUTINE gsfai


SUBROUTINE gfa(N, Px, Py)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: N
   REAL, DIMENSION(N) :: Px
   REAL, DIMENSION(N) :: Py
   !
   ! Local variable declarations
   !
   INTEGER :: i, npnt
   REAL, EXTERNAL :: xntoxd, xwtoxv, yntoyd, ywtoyv
   EXTERNAL gcoln, gfill, poly
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     fill area

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   !     set the color

   CALL gcoln(FColi)

   !     convert the world co-ordinates to device co-ordinates using
   !     the work space
   IF (N > MXNWRK) THEN
      WRITE(STderr, 99001) N, MXNWRK

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX Work space exceeded in GFA. Space needed=", i5, &
            " space available=", &
            & i5)
   END IF

   !     delay clipping unitl later
   DO i = 1, N
      XWork(i) = xntoxd(xwtoxv(Px(i)))
      YWork(i) = yntoyd(ywtoyv(Py(i)))
   END DO

   !     make sure the shape is closed.
   IF (abs(XWork(1) - XWork(N)) > 1.0E-30 .OR. abs(YWork(1) - YWork(N)) > 1.0E-30) THEN
      !       add a point to close the curve
      npnt = N + 1
      XWork(npnt) = XWork(1)
      YWork(npnt) = YWork(1)
   ELSE
      npnt = N
   END IF

   !     set fill style before drawing polygon
   IF (FStyle == 1) THEN
      !       solid
      CALL gfill(4, 2, 3)
   ELSE IF (FSindx == -1) THEN
      !       horizontal
      CALL gfill(1, 2, 3)
   ELSE IF (FSindx == -2) THEN
      !       vertical
      CALL gfill(1, 2, 4)
   ELSE IF (FSindx == -3) THEN
      !       diagonal
      CALL gfill(1, 2, 2)
   ELSE IF (FSindx == -4) THEN
      !       right diagonal
      CALL gfill(1, 2, 1)
   ELSE IF (FSindx == -5) THEN
      !       box
      CALL gfill(2, 2, 3)
   ELSE IF (FSindx == -6) THEN
      !       diag box
      CALL gfill(2, 2, 1)
   END IF
   !     draw polygonal shape using the current color and the width for
   !     polylines.  interior style does not redraw the outline.

   CALL poly(npnt, XWork, YWork)

END SUBROUTINE gfa


SUBROUTINE poly(N, X, Y)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: N
   REAL, DIMENSION(N) :: X
   REAL, DIMENSION(N) :: Y
   EXTERNAL gpolya
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Draw a polygonal shape in device co-ordinates. Color and
   !     line width used as they are.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     N      - number of points in polygon
   !     X      - array of x values for points being plotted
   !     Y      - array of y values for points being plotted

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     move to the initial point and draw the polygon
   CALL gpolya(X, Y, N)

END SUBROUTINE poly


SUBROUTINE gprec(Il, Ia, Rl, Ra, Ns, Lsa, Ca, Idil, Errind, Idol, Dr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Il
   INTEGER, INTENT(IN) :: Rl
   INTEGER, INTENT(IN) :: Ns
   INTEGER, INTENT(IN) :: Idil
   INTEGER, DIMENSION(Il) :: Ia
   REAL, DIMENSION(Rl) :: Ra
   INTEGER, DIMENSION(Ns) :: Lsa
   CHARACTER(*), DIMENSION(Ns) :: Ca
   INTEGER :: Errind
   INTEGER :: Idol
   CHARACTER(80), DIMENSION(Idil) :: Dr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     pack data record.  not used for PC but needed to satisfy
   !     the linker.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + END SPECIFICATIONS + + +

   !     do nothing

END SUBROUTINE gprec


SUBROUTINE gsasf(Lasf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(13) :: Lasf
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set aspect source flags.  really a bad name.  aspect is confusing.
   !     sets flags for the mode of referencing various attributes.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, 13
      WKmode(i) = Lasf(i)
   END DO

END SUBROUTINE gsasf


SUBROUTINE gqmksc(Errind, Mszsf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   REAL, INTENT(OUT) :: Mszsf
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire marker size scale factor

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (GKsopn == 0) THEN
      Errind = 8
   ELSE
      Errind = 0
   END IF
   Mszsf = MArksf

END SUBROUTINE gqmksc


SUBROUTINE gqtxfp(Errind, Font, Prec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Font
   INTEGER, INTENT(OUT) :: Prec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire text font and precision

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (GKsopn == 0) THEN
      Errind = 8
   ELSE
      Errind = 0
   END IF
   Font = TXfont
   Prec = TXprec

END SUBROUTINE gqtxfp


SUBROUTINE gqwks(Wkid, Errind, State)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wkid
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: State
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire workstation state

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Errind = 0
   State = -1
   IF (GKsopn == 0) THEN
      Errind = 7
   ELSE IF (Wkid < 1 .OR. Wkid > MXNWKS) THEN
      Errind = 20
   ELSE IF (WSstat(Wkid) == 0) THEN
      Errind = 25
   ELSE IF (WSstat(Wkid) == 1) THEN
      State = 0
   ELSE IF (WSstat(Wkid) == 2) THEN
      State = 1
   END IF

END SUBROUTINE gqwks


SUBROUTINE gqops(Opsta)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Opsta
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire operating state value

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (GKsopn == 0) THEN
      !       GKS not opened
      Opsta = 0
   ELSE IF (GKsopn == 1) THEN
      !       GKS opened
      Opsta = 1
   ELSE IF (GKsopn == 2) THEN
      !       workstation open
      Opsta = 2
   ELSE IF (GKsopn == 3) THEN
      !       workstation active
      Opsta = 3
   END IF

END SUBROUTINE gqops


SUBROUTINE gqchh(Errind, Chh)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   REAL, INTENT(OUT) :: Chh
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire character heigth

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (GKsopn == 0) THEN
      Errind = 8
   ELSE
      Errind = 0
   END IF
   Chh = CHarh

END SUBROUTINE gqchh


SUBROUTINE gqchsp(Errind, Chsp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   REAL, INTENT(OUT) :: Chsp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire character spacing

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (GKsopn == 0) THEN
      Errind = 8
   ELSE
      Errind = 0
   END IF
   Chsp = TXspcf

END SUBROUTINE gqchsp


SUBROUTINE gqchxp(Errind, Chxp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   REAL, INTENT(OUT) :: Chxp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire character expansion factor

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (GKsopn == 0) THEN
      Errind = 8
   ELSE
      Errind = 0
   END IF
   Chxp = TXexpf

END SUBROUTINE gqchxp


SUBROUTINE gqcf(Wtype, Errind, Ncoli, Cola, Npci)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wtype
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Ncoli
   INTEGER, INTENT(OUT) :: Cola
   INTEGER, INTENT(OUT) :: Npci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     inquire color facilities

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   !     wtype meaning not clear. input anyway, ignore for now

   IF (GKsopn == 0) THEN
      Errind = 8
   ELSE
      Errind = 0
   END IF

   Ncoli = 16
   Cola = 1
   Npci = 16

END SUBROUTINE gqcf


SUBROUTINE gqtxx(Wkid, Px, Py, Str, Errind, Cpx, Cpy, Txexpx, Txexpy)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Wkid
   REAL :: Px
   REAL :: Py
   CHARACTER(*) :: Str
   INTEGER, INTENT(OUT) :: Errind
   REAL :: Cpx
   REAL :: Cpy
   REAL, INTENT(OUT), DIMENSION(4) :: Txexpx
   REAL, INTENT(OUT), DIMENSION(4) :: Txexpy
   !
   ! Local variable declarations
   !
   REAL, SAVE :: degrad
   REAL :: dxdhgt, dxdlen, dydhgt, dydlen, slen, xd, yd
   INTEGER :: i
   REAL, EXTERNAL :: strsiz, xdtoxn, xntoxd, xvtoxw, xwtoxv, ydtoyn, yntoyd, yvtoyw, ywtoyv
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     INQUIRE TEXT EXTENT- Finds the end point of the given string
   !     and the rectangle that encloses the string.  All points to
   !     be returned in world co-ordinates.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZAQTIONS + + +
   DATA degrad/0.0174533/

   !     + + + END SPECIFICATIONS + + +

   IF (Wkid/=1) THEN
      Errind = 22
      Wkid = 1
   ELSE IF (WSstat(Wkid) < 1) THEN
      Errind = 25
   ELSE IF (GKsopn < 3) THEN
      Errind = 7
   ELSE
      Errind = 0
   END IF

   !     find the device co-ordinates for the given point
   xd = xntoxd(xwtoxv(Px))
   yd = yntoyd(ywtoyv(Py))

   !     find the string length in device co-ordinates- inches
   IF (Str == " ") THEN
      slen = strsiz(CHarhd, "H")
   ELSE
      slen = strsiz(CHarhd, Str)
   END IF

   !     compute the offsets to account for the angle. note the
   !     stored angle is in degrees.
   dxdlen = slen * cos(degrad * TXangl)
   dydlen = slen * sin(degrad * TXangl)
   !     now do it for the current character height
   dxdhgt = CHarhd * sin(degrad * TXangl)
   dydhgt = CHarhd * cos(degrad * TXangl)

   !     now defind the output values in terms of device co-ordinates
   Cpx = xd + dxdlen
   Cpy = yd + dydlen

   !     the test extent rectangle is assumed to go 1/2 character height
   !     below the base line.  approx. true for some of the fonts.
   !     more exact seting must await defined need.  not critical.
   !     usgs graphic package does not currently use these values.
   !     therefore skip for now. clear the vectors to avoid garbage.

   DO i = 1, 4
      Txexpx(i) = 0.0
      Txexpy(i) = 0.0
   END DO

   !     now convert the device co-ordinates to world co-ordinates
   Cpx = xvtoxw(xdtoxn(Cpx))
   Cpy = yvtoyw(ydtoyn(Cpy))

END SUBROUTINE gqtxx


SUBROUTINE setasp(Aspect)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Aspect
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Dummy routine for setting character aspect ratio.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + END SPECIFICATIONS + + +

END SUBROUTINE setasp


SUBROUTINE gqacwk(N, Errind, Ol, Wkid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: N
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Ol
   INTEGER, INTENT(OUT) :: Wkid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire number of active work stations.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     N      - set member requested
   !     ERRIND - error indicator
   !     OL     - number of active workstations
   !     WKID   - nth member of set of active workstations

   !     + + + END SPECIFICATIONS + + +

   !     since only one workstation is allowed, just set id to 1
   Errind = 0
   Ol = 1
   Wkid = 1

END SUBROUTINE gqacwk


SUBROUTINE ginlc(Wkid, Lcdnr, Tnr, Ipx, Ipy, Pet, Xmin, Xmax, Ymin, Ymax, Ldr, Datrec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   INTEGER :: Lcdnr
   INTEGER :: Tnr
   REAL, INTENT(IN) :: Ipx
   REAL, INTENT(IN) :: Ipy
   INTEGER :: Pet
   REAL :: Xmin
   REAL :: Xmax
   REAL :: Ymin
   REAL :: Ymax
   INTEGER :: Ldr
   CHARACTER(80) :: Datrec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Dummy version of routine to initialize logical input locator.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   LCx = Ipx
   LCy = Ipy

END SUBROUTINE ginlc


SUBROUTINE gqli(Wtype, Errind, Nlcd, Nskd, Nvld, Nchd, Npkd, Nstd)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wtype
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Nlcd
   INTEGER, INTENT(OUT) :: Nskd
   INTEGER, INTENT(OUT) :: Nvld
   INTEGER, INTENT(OUT) :: Nchd
   INTEGER, INTENT(OUT) :: Npkd
   INTEGER, INTENT(OUT) :: Nstd
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Dummy version of routine to inquire
   !     number of available logical input devices.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + END SPECIFICATIONS + + +

   Errind = 0
   Nlcd = 1
   Nskd = 0
   Nvld = 0
   Nchd = 0
   Npkd = 0
   Nstd = 0

END SUBROUTINE gqli


SUBROUTINE grqlc(Wkid, Lcdnr, Stat, Tnr, Px, Py)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wkid
   INTEGER :: Lcdnr
   INTEGER, INTENT(OUT) :: Stat
   INTEGER, INTENT(OUT) :: Tnr
   REAL, INTENT(INOUT) :: Px
   REAL, INTENT(INOUT) :: Py
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: xdtoxn, xntoxd, xvtoxw, xwtoxv, ydtoyn, yntoyd, yvtoyw, ywtoyv
   EXTERNAL ginxy
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Dummy version of routine to request locator.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ???

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Stat = 0
   Tnr = 0
   !     convert loc position to dev coord
   Px = xntoxd(xwtoxv(LCx))
   Py = yntoyd(ywtoyv(LCy))
   WRITE(99, *) "loc cursor at :", Px, Py
   CALL ginxy(Px, Py)
   WRITE(99, *) "loc cursor mov:", Px, Py
   !     normalize device coord
   Px = xdtoxn(Px)
   Py = ydtoyn(Py)
   WRITE(99, *) "           ndc:", Px, Py
   !     convert new loc position to world coord
   LCx = xvtoxw(Px)
   LCy = yvtoyw(Py)

END SUBROUTINE grqlc


SUBROUTINE gqln(Errind, Ltype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Ltype
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire linetype.
   !     Dummy routine added by p. duda.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + END SPECIFICATIONS + + +

   Errind = 0
   Ltype = 1

END SUBROUTINE gqln


SUBROUTINE gqlwsc(Errind, Lwidth)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   REAL, INTENT(OUT) :: Lwidth
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire linewidth scale factor.
   !     Dummy routine added by p. duda.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + END SPECIFICATIONS + + +

   Errind = 0
   Lwidth = 1.0

END SUBROUTINE gqlwsc


SUBROUTINE gqpmci(Errind, Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Coli
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire polymarker color index.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   Errind = 0
   Coli = 0
   IF (WKmode(6) == GINDIV) THEN
      DO i = 1, 15
         !           found color in table
         IF (CLrtab(1, i) == MColor) Coli = i
      END DO
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GQPMCI working mode is:bundled.")
      Errind = 1
   END IF

END SUBROUTINE gqpmci


SUBROUTINE gqplci(Errind, Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Coli
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire polyline color index.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   Errind = 0
   Coli = 0
   IF (WKmode(6) == GINDIV) THEN
      DO i = 1, 15
         !           found color in table
         IF (CLrtab(1, i) == LColor) Coli = i
      END DO
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GQPLCI working mode is:bundled.")
      Errind = 1
   END IF

END SUBROUTINE gqplci


SUBROUTINE gqfaci(Errind, Coli)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'GKSPRM.INC'
   INCLUDE 'LKAGKS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Coli
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire fill area color index.
   !     Dummy routine added by p. duda.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   Errind = 0
   Coli = 0
   IF (WKmode(13) == GINDIV) THEN
      DO i = 1, 15
         !           found color in table
         IF (CLrtab(1, i) == FColi) Coli = i
      END DO
   ELSE
      WRITE(STderr, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ERR:XXX In GQFACI working mode is:bundled.")
      Errind = 1
   END IF

END SUBROUTINE gqfaci


SUBROUTINE gqfais(Errind, Ints)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Errind
   INTEGER, INTENT(OUT) :: Ints
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inquire fill area interior style.
   !     Dummy routine added by p. duda.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + END SPECIFICATIONS + + +

   Errind = 0
   Ints = 1

END SUBROUTINE gqfais
