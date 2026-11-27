!

SUBROUTINE gbopen(Fe)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT16, &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGRACM.INC'
   INCLUDE 'CGRAPM.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Fe
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: gratmp
   LOGICAL :: ltf
   EXTERNAL gopks, gperfl, pcgrgt, pcgrst
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine opens the GKS error file, 'error fil', and
   !     opens GKS.  If the error.fil for AIDE has been opened, that
   !     file is used instead of a new file.  Special subroutine calls
   !     for the PC implementation of GKS are also made.  For other
   !     systems, these are dummy subroutines.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FE     - Fortran unit number of GKS error file

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     open the error file, if not already opened by AIDE routines
   Fe = 99
   ltf = .FALSE.
   INQUIRE(UNIT = Fe, OPENED=ltf)
   !       file not already open
   IF (ltf .EQV. .FALSE.) OPEN(UNIT = Fe, FILE="ERROR.FIL")

   !     put unit number in common block
   CALL gperfl(Fe)

   !     get current graphics page/mode for PC
   !     PCGRGT ig null for other systems
   CALL pcgrgt(TPage, TMode)

   !     open GKS
   GRasze = GRADIM
   gratmp = GRasze
   CALL gopks(Fe, gratmp)
   WRITE(Fe, *) "OPEN GKS"

   !     restore above graphics page/mode for PC
   !     PCGRST is null for other systems
   CALL pcgrst(TPage, TMode)

END SUBROUTINE gbopen


SUBROUTINE gpclos(Fe)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Fe
   EXTERNAL gclks
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine closes the GKS error file and closes GKS.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FE     - Fortran unit number for GKS error file

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   WRITE(Fe, *) "CLOSE GKS"
   CLOSE(Fe, ERR=100)

   100 CALL gclks

END SUBROUTINE gpclos


SUBROUTINE dnpltw(Iwait, Wsid, Iclos, Ic, Imet)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CGRAPM.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Iwait
   INTEGER, INTENT(IN) :: Wsid
   INTEGER, INTENT(IN) :: Iclos
   INTEGER, INTENT(IN) :: Ic
   INTEGER, INTENT(IN) :: Imet
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   CHARACTER(1), DIMENSION(48) :: astr
   CHARACTER(1) :: c1
   INTEGER :: hv, len, retcod, state
   REAL :: sizl, xpos, xsiz, ypos
   CHARACTER(48) :: str
   EXTERNAL angtxa, cvarar, gbopen, gclks, gclwk, gdawk, gqwks, gschh, pcgrst, prmeta
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine deactivates and closes the workstation.  For PC's
   !     it resets the graphics mode with a subroutine that does nothing
   !     for other systems.  If IWAIT has a value of 1, the routine waits
   !     for the return(enter) key to be pressed by the user.  This
   !     routine does not need to be called when using the AIDE routines
   !     and DOPLOT.  It is the same as DONPLT, except the workstation
   !     ID is specified and not defaulted to 1.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IWAIT  - flag for waiting for a response from the user
   !              after plot is done
   !              0 - don't wait
   !              1 - wait for computer types pc and prime
   !                  used with aide user interaction
   !              2 - force wait no matter what computer type
   !                  used with programs not using aide
   !     WSID   - workstation id number assigned by the programmer
   !     ICLOS  - flag to close the workstation
   !              0 - keep open
   !              1 - close
   !     IC     - computer type (1=pc,2=prime,3=vax,4=sun,5=dg aviion)
   !     IMET   - flag for DISSPLA meta files on PRIME

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     whats the state of things?
   CALL gqwks(Wsid, retcod, state)

   IF (retcod == 0) THEN
      !       workstation must be open
      IF (Iwait == 2) THEN
         !         force wait if graphics window
         IF (DEvtyp == 1) THEN
            !           write message on top of plot
            len = 48
            sizl = SIzel * 1.5
            CALL gschh(sizl)
            str = "Press Return (Enter) when finished viewing plot."
            CALL cvarar(len, str, len, astr)
            xsiz = anglen(len, astr)
            xpos = 0.5 * (XLen - xsiz)
            IF (xpos < 0) THEN
               !             shrink letter size to fit
               sizl = sizl * XLen / xsiz
               CALL gschh(sizl)
               xpos = 0.0
            END IF
            ypos = YLen + SIzel
            hv = 1
            CALL angtxa(xpos, ypos, len, astr, hv)
            CALL gschh(SIzel)
            !           wait for user to hit any key to continue
            READ(*, FMT = "(A1)") c1
         END IF
      ELSE IF (Iwait == 1) THEN
         !         wait for pc and prime
         IF (Ic <= 2) THEN
            !           write message on top of plot
            len = 48
            sizl = SIzel * 1.5
            CALL gschh(sizl)
            str = "Press Return (Enter) when finished viewing plot."
            CALL cvarar(len, str, len, astr)
            xsiz = anglen(len, astr)
            xpos = 0.5 * (XLen - xsiz)
            IF (xpos < 0) THEN
               !             shrink letter size to fit
               sizl = sizl * XLen / xsiz
               CALL gschh(sizl)
               xpos = 0.0
            END IF
            ypos = YLen + SIzel
            hv = 1
            CALL angtxa(xpos, ypos, len, astr, hv)
            CALL gschh(SIzel)
            !           wait for user to hit any key to continue
            READ(*, FMT = "(A1)") c1
         END IF
      END IF

      IF (state == 1) THEN
         !         deactivate workstation
         CALL gdawk(Wsid)
         WRITE(FE, *) "DEACTIVATE WORKSTATION", Wsid
      END IF

      IF (Iclos == 1 .OR. Ic == 1) THEN
         !         close workstation
         CALL gclwk(Wsid)
         WRITE(FE, *) "CLOSE WORKSTATION", Wsid

         !           reset graphics mode
         IF (Ic == 1) CALL pcgrst(TPage, TMode)

         IF (Ic == 2) THEN
            !           PRIME implementation, so close and reopen GKS
            !           close out GKS
            WRITE(FE, *) "CLOSE GKS for PRIME ERROR"
            CALL gclks

            !             change file name if Disspla meta file on Prime
            IF (Imet == 1) CALL prmeta(retcod)

            !           open GKS and error file and put FE in common block
            CALL gbopen(FE)
            WRITE(FE, *) "REOPEN GKS for PRIME"
         END IF
      END IF
   ELSE
      WRITE(FE, *) "DNPLTW: Workstation", Wsid, " is not open"
   END IF

END SUBROUTINE dnpltw


SUBROUTINE gsetup(Ic, Im, Prec, Font, Chxp, Chsp, Bcr, Bcg, Bcb, Rr, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ic
   INTEGER, INTENT(IN) :: Im
   INTEGER, INTENT(IN) :: Prec
   INTEGER, INTENT(IN) :: Font
   REAL, INTENT(IN) :: Chxp
   REAL, INTENT(IN) :: Chsp
   REAL, INTENT(IN) :: Bcr
   REAL, INTENT(IN) :: Bcg
   REAL, INTENT(IN) :: Bcb
   REAL, INTENT(IN) :: Rr
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: wsid
   EXTERNAL gstupw
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine does the level one and two calls for GKS
   !     to set the scales, establish the plotting space, set the
   !     origin, and allow the axes to be labeled by special routines.
   !     This routine does not need to be called when using AIDE
   !     routines and DOPLOT.

   !     + + + KEYWORDS + + +
   !     GKS

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IC     - computer type (1=pc, 2=prime, 3=dec, 4=sun, 5=aviion)
   !     IM     - meta file flag (0=no, 1=yes)
   !     PREC   - precision code for text
   !     FONT   - font for text
   !     CHXP   - character expansion factor (-1.0 for default)
   !     CHSP   - character spacing (-1.0 for default)
   !     BCR    - fraction of red for background
   !     BCG    - fraction of green for background
   !     BCB    - fraction of blue for background
   !     RR     - symbol size ratio
   !     RETCOD - return code    0 = everything ok,
   !                             1 = device not setup to plot
   !              0 - don't wait
   !              1 - wait for user to use any key to continue

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   wsid = 1

   CALL gstupw(Ic, Im, Prec, Font, Chxp, Chsp, Bcr, Bcg, Bcb, Rr, wsid, Retcod)

END SUBROUTINE gsetup


SUBROUTINE gstupw(Ic, Imet, Prec, Font, Chxp, Chsp, Bcr, Bcg, Bcb, Rr, Wsid, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ic
   INTEGER, INTENT(IN) :: Imet
   INTEGER, INTENT(IN) :: Prec
   INTEGER, INTENT(IN) :: Font
   REAL, INTENT(IN) :: Chxp
   REAL, INTENT(IN) :: Chsp
   REAL, INTENT(IN) :: Bcr
   REAL, INTENT(IN) :: Bcg
   REAL, INTENT(IN) :: Bcb
   REAL, INTENT(IN) :: Rr
   INTEGER, INTENT(IN) :: Wsid
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(5), SAVE :: aconid
   INTEGER :: alh, alv, cola, conid, dcunit, err, errind, ierr, iss, istate, l1, ldr, lodr, lx, &
         & ly, ncoli, npci, vid
   REAL :: chh, rtmp, rtmz, rxdc, rxmin, rxndc, rxwin, rydc, rymin, ryndc, rywin, winx, winy, x1, &
         & x2, xrpge, y1, y2, yrpge, zero
   CHARACTER(80), DIMENSION(10) :: datrec, odr
   INTEGER, DIMENSION(13), SAVE :: i1
   INTEGER, DIMENSION(10) :: ia
   INTEGER, SAVE :: l0
   INTEGER, DIMENSION(5) :: lstr
   REAL, DIMENSION(1) :: ra
   CHARACTER(80) :: str
   EXTERNAL gacwk, gclrwk, gesc, gopwk, gprec, gqcf, gqchh, gqchsp, gqchxp, gqdsp, gqops, gqtxfp, &
         & gqwks, gsasf, gschsp, gschxp, gscr, gselnt, gsmksc, gstxal, gstxfp, gsvp, gswkvp, &
         & gswkwn, gswn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine does the level one and two calls for GKS
   !     to set the scales, establish the plotting space, set the
   !     origin, and allow the axes to be labeled by special routines.
   !     This routine does not need to be called when using AIDE
   !     routines and DOPLOT.  This routine is the same as GSETUP
   !     except the workstation id number set by the programmer is used.

   !     + + + KEYWORDS + + +
   !     GKS

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IC     - computer type (1=pc, 2=prime, 3=dec, 4=sun, 5=aviion)
   !     IMET   - meta file flag (0=no, 1=yes)
   !     PREC   - precision code for text
   !     FONT   - font for text
   !     CHXP   - character expansion factor (-1.0 for default)
   !     CHSP   - character spacing (-1.0 for default)
   !     BCR    - fraction of red for background
   !     BCG    - fraction of green for background
   !     BCB    - fraction of blue for background
   !     RR     - symbol size ratio
   !     WSID   - workstation id number set by programmer
   !     RETCOD - return code    0 = everything ok,
   !                             1 = device not setup to plot

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +
   !kmf $         ,    CHBX,CHBY

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   !                                  pc   prime  vax  unix  aviion
   DATA i1/13*1/, l0/0/, aconid/0, 10, 10, 0, -32768/

   !     + + + END SPECIFICATIONS + + +

   zero = 0.0
   l1 = 1
   vid = 1
   ierr = 0
   Retcod = 0
   conid = aconid(Ic)

   WRITE(FE, *)
   WRITE(FE, *) "-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-"
   !     find state of system
   CALL gqops(iss)
   WRITE(FE, *) "State of system is", iss
   WRITE(FE, *) "WORKSTATION ID IS ", Wsid

   !     check on state of workstation
   CALL gqwks(Wsid, ierr, istate)
   IF (ierr/=0) THEN
      !       workstation must not be open

      !       make all text attributes INDIVIDUAL
      CALL gsasf(i1)
      !       initialize the GKS environment
      IF (Ic == 5) THEN
         !         computer is Aviion with Prior GKS
         IF (DEvcod == 1100 .OR. DEvcod == 1101) THEN
            !           X window size and position
            ia(1) = 1
            ia(2) = 0
            ia(3) = int(XWinlc(1) * 1271.0)
            ia(4) = int(XWinlc(2) * 996.0)
            ia(5) = int(XWinlc(3) * 1271.0)
            ia(6) = int(XWinlc(4) * 996.0)
            str = "GKS WINDOW " // char(Wsid + 48)
            lstr(1) = 13
            CALL gprec(6, ia, 0, ra, 1, lstr, str, 12, errind, ldr, datrec)
            CALL gesc(-9, ldr, datrec, 10, lodr, odr)
         ELSE
            !           not X window, must need a file, so set unit number
            conid = MTplut
         END IF
      END IF
      !       open specific workstation
      vid = 1
      WRITE(FE, *) "ABOUT TO OPEN DEVICE", DEvcod, " WSID=", Wsid
      CALL gopwk(Wsid, conid, DEvcod)
   END IF

   !     Check for meta file for Prime
   IF (Imet == 0) THEN
      !       not a meta file, ok to activate
      WRITE(FE, *) "ACTIVATE WORKSTATION", Wsid
      CALL gacwk(Wsid)
      WRITE(FE, *) "GET WORKSTATION CHARACTERISTICS"
      !       clear the workstation
      l1 = 1
      CALL gclrwk(Wsid, l1)
      CALL gqwks(Wsid, ierr, istate)
      WRITE(FE, *) "  WORKSTATION STATE & ERROR CODE", istate, ierr
   ELSE
      istate = 1
   END IF

   IF (istate == 0 .OR. ierr/=0) THEN
      !       device & not available, can't make plot
      WRITE(FE, *) "  DEVICE", DEvcod, " NOT AVAILABLE"
      Retcod = 1
   ELSE
      !       inquire about workstations whole space
      CALL gqdsp(DEvcod, err, dcunit, rxdc, rydc, lx, ly)
      WRITE(FE, *) "  JUST INQUIRED ABOUT WORKSTATION, ERROR", err
      WRITE(FE, *) "       UNITS,SIZES ARE", dcunit, rxdc, rydc, lx, ly
      IF (Ic/=5) THEN
         !         other platforms, assume nothing special, use whole space
         rxwin = rxdc
         rywin = rydc
         !         DG AViiON, special cases for Prior GKS
      ELSE IF (DEvcod == 1100 .OR. DEvcod == 1101) THEN
         !           X window size within whole space
         winx = (XWinlc(3) - XWinlc(1))
         rxwin = rxdc * winx
         winy = (XWinlc(4) - XWinlc(2))
         rywin = rydc * winy
         WRITE(FE, *) "     WINDOW ADJUSTMENT:", winx, rxwin, winy, rywin
      ELSE IF (DEvcod == 101 .OR. DEvcod == 102) THEN
         !           color or black & white postscript file
         rxwin = rxdc
         rywin = rydc
      ELSE IF (DEvcod == 24 .OR. DEvcod == 25) THEN
         !           binary encoded or clear text cgm file
         rxdc = 1.0
         rydc = 1.0
         rxwin = rxdc
         rywin = rydc
      ELSE
         !           assume plotter, use whole space
         rxwin = rxdc
         rywin = rydc
      END IF
      IF (rxdc > 1.0E-6 .AND. rydc > 1.0E-6) THEN
         !         determine normalized device coordinates
         IF (rxwin > rywin) THEN
            rxndc = 1.0
            ryndc = rywin / rxwin
         ELSE
            ryndc = 1.0
            rxndc = rxwin / rywin
         END IF
         WRITE(FE, *) "  NORMALIZED DEVICE COORDINATES:", rxndc, ryndc
      ELSE
         !         dont know size of device, give warning, make a guess
         WRITE(FE, *) "Warning: could not get size of device"
         rxndc = 1.0
         ryndc = 1.0
         WRITE(FE, *) "  ESTIMATED NORMALIZED DEVICE COORDINATES:", rxndc, ryndc
      END IF

      CALL gqcf(DEvcod, err, ncoli, cola, npci)
      WRITE(FE, *) "  JUST INQUIRED COLOR", err, ncoli, cola, npci

      !       set global window (wc)
      !       find limiting dimension
      rxmin = rxwin / XPage
      rymin = rywin / YPage
      WRITE(FE, *) " X:", XPhys, XPage, rxndc, rxdc, rxwin, rxmin
      WRITE(FE, *) " Y:", YPhys, YPage, ryndc, rydc, rywin, rymin
      IF (rxmin < rymin) THEN
         !         plot wider than screen
         xrpge = XPage
         rtmp = rywin / rxwin
         yrpge = XPage * rtmp
         WRITE(FE, *) " WIDER:", xrpge, yrpge, rtmp
      ELSE
         !         plot taller than screen
         yrpge = YPage
         rtmp = rxwin / rywin
         xrpge = YPage * rtmp
         WRITE(FE, *) " HIGHER:", xrpge, yrpge, rtmp
      END IF
      x2 = xrpge - XPhys
      y2 = yrpge - YPhys
      x1 = -XPhys
      y1 = -YPhys
      CALL gswn(vid, x1, x2, y1, y2)
      WRITE(FE, *) "  JUST SET GLOBAL WINDOW (WC)", x1, x2, y1, y2
      !       set global viewport (ndc)
      CALL gsvp(vid, zero, rxndc, zero, ryndc)
      WRITE(FE, *) "  JUST SET GLOBAL VIEWPORT, (NDC)", rxndc, ryndc
      !       select normalization transformation
      CALL gselnt(vid)
      WRITE(FE, *) "  JUST SELECTED NORMALIZATION TRANSFORMATION", vid

      IF (rxndc < 1.0) THEN
         !         check x axis
         rtmp = XPage / YPage
         IF (rtmp < rxndc) THEN
            rtmz = rxdc
            rxdc = rxdc * rtmp / rxndc
            IF (rxdc > rtmz) rxdc = rtmz
            rxndc = rtmp
         END IF
         !         check y axis
         rtmp = YPage / XPage
         IF (rtmp > rxndc .OR. rtmp < ryndc) THEN
            rtmz = rydc
            rydc = rxdc * rtmp
            IF (rydc > rtmz) rydc = rtmz
            ryndc = rxndc * rtmp
         END IF
      ELSE IF (ryndc < 1.0) THEN
         !         check y axis
         rtmp = YPage / XPage
         IF (rtmp < ryndc) THEN
            rtmz = rydc
            rydc = rydc * rtmp / ryndc
            IF (rydc > rtmz) rydc = rtmz
            ryndc = rtmp
         END IF
         !         check x axis
         rtmp = XPage / YPage
         IF (rtmp > ryndc .OR. rtmp < rxndc) THEN
            rtmz = rxdc
            rxdc = rydc * rtmp
            IF (rxdc > rtmz) rxdc = rtmz
            rxndc = ryndc * rtmp
         END IF
      END IF

      !       set workstation window (ndc)
      CALL gswkwn(Wsid, zero, rxndc, zero, ryndc)
      WRITE(FE, *) "  JUST SET WORKSTATION WINDOW (NDC)", rxndc, ryndc
      !       set workstation viewport
      CALL gswkvp(Wsid, zero, rxdc, zero, rydc)
      WRITE(FE, *) "  JUST SET WORKSTATION VIEWPORT (DC)", rxdc, rydc

      !       set text font and precision
      CALL gstxfp(Font, Prec)
      CALL gqtxfp(err, Font, Prec)
      WRITE(FE, *) "  FONT, PRECISION, ERROR CODE ARE ", Font, Prec, err

      !       set expansion factor
      CALL gschxp(Chxp)
      CALL gqchxp(err, Chxp)
      WRITE(FE, *) "  EXPANSION FACTOR AND ERROR CODE", Chxp, err

      CALL gschsp(Chsp)
      CALL gqchsp(err, Chsp)
      WRITE(FE, *) "  CHARACTER SPACING AND ERROR CODE", Chsp, err

      alh = 0
      alv = 0
      !       write(*,*) '  vertical text alignment (1-6)'
      !       read(*,*) alv
      !       write(*,*) '  horizontal text alignment(1-4)'
      !       read(*,*) alh
      CALL gstxal(alh, alv)
      WRITE(FE, *) "  TEXT ALIGNMENT ", alh, alv

      CALL gqchh(err, chh)
      WRITE(FE, *) "  CHARACTER HEIGHT (WC) AND ERROR CODE", chh, err
      !kmf    removed this informational call, not needed and not found in
      !kmf    some gks implementations (04/30/99)
      !kmf    CALL GQCHB (ERR,CHBX,CHBY)
      !kmf    WRITE (FE,*) '  BASE VECTOR AND ERROR CODE',CHBX,CHBY,ERR

      !       set background color
      CALL gscr(Wsid, l0, Bcr, Bcg, Bcb)

      !       Set symbol size ratio
      CALL gsmksc(Rr)
   END IF

END SUBROUTINE gstupw


SUBROUTINE grvrsn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !     + + + PURPOSE + + +
   !     Dummy routine to include unix what version information for the
   !     graph library.

   !     + + + LOCAL VARIABLES + + +
   CHARACTER(LEN=64) :: versn

   !     + + + END SPECIFICATIONS + + +

   INCLUDE 'FVERSN.INC'

END SUBROUTINE grvrsn
