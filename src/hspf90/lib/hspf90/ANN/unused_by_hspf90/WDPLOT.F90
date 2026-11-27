!

SUBROUTINE wdplot(Messfl, Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   !
   ! Local variable declarations
   !
   INTEGER :: cmptyp, fe, i, i1, iclos, inpfg, iwait, resp, retcod, sclu, sgrp, wndchk, wndflg, &
         & wndopn, wsid
   INTEGER, DIMENSION(7) :: ic
   CHARACTER(8), DIMENSION(2) :: pthnam
   EXTERNAL anprgt, gclks, gpopen, pdnplt, pltone, prntxt, proplt, pstupw, qresp, wdpinp, zipi
   !
   ! End of declarations
   !

   !     This routine contains the calling sequences to get input from the
   !     user and make time-series plots from time-series WDM data sets,
   !     or make x-y plots from table data sets, time-series data sets,
   !     or data-set attributes.

   !     + + + HISTORY + + +
   !     kmf OCT 30, 2000 - set wndchk flag only if wndopn flag already set.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     WDMSFL - Fortran unit number of WDM file

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     INPFG  - data input flag
   !              0 - no input defined
   !              1 - input data is defined
   !     WNDFLG - flag for change in device type, size, or location
   !              0 - no change
   !              1 - changed, need to close and reopen workstation
   !     WNDOPN - open workstation flag
   !              0 - the workstation window is not open
   !              1 - the workstation window is open

   !     + + + EXTERNALS + + +

   99001 FORMAT(23X, "                       wsid =", i6, /, 23X, &
         "                      iclos =", &
         & i6, /, 23X, "                      iwait =", i6)
   99002 FORMAT(23X, "                     wndflg =", i6, /, 23X, &
         "                     wndchk =", &
         & i6, /, 23X, "                     wndopn =", i6)

   !     + + + END SPECIFICATIONS + + +

   sclu = 93

   !     open GKS and set unit number for error file (will be 99)
   CALL gpopen(fe)

   i1 = 1
   i = 7
   CALL zipi(i, i1, ic)
   !     get computer type
   CALL anprgt(i1, cmptyp)

   !     initialize flags
   inpfg = 0
   wndchk = 0
   wndopn = 0
   Loop_1_1: DO
      !       do main graphics menu (input, modify, plot, return)
      sgrp = 1
      CALL qresp(Messfl, sclu, sgrp, resp)
      IF (resp == 1) THEN
         !         specify input data
         CALL wdpinp(Messfl, sclu, Wdmsfl, inpfg)
      ELSE IF (resp == 2) THEN
         !         make desired revisions
         pthnam(1) = "Modify"
         pthnam(2) = "GM"
         IF (inpfg == 1) THEN
            !           ok to do modifications
            CALL proplt(Messfl, ic, pthnam, wndflg)
            !           set flag to close&open if not already set
            !kmf        set wndchk flag only if window is open, Oct 30, 2000, kmf
            !kmf        IF (WNDCHK .EQ. 0) WNDCHK = WNDFLG
            IF (wndchk == 0 .AND. wndopn == 1) wndchk = wndflg
         ELSE
            !           can't modify yet, no input defined
            sgrp = 2
            CALL prntxt(Messfl, sclu, sgrp)
         END IF
      ELSE IF (resp == 3) THEN
         !         generate plot
         IF (inpfg == 1) THEN
            !           ok to do plot, input has been defined
            wsid = 1
            iwait = 0
            IF (wndchk == 1 .AND. wndopn == 1) THEN
               !             device type or code changed or window moved, close & reopen
               iclos = 1
               CALL pdnplt(wsid, iclos, iwait)
               wndchk = 0
               wndopn = 0
            END IF
            CALL pstupw(wsid, retcod)
            wndopn = 1
            IF (retcod == 0) THEN
               CALL pltone
            ELSE
               !             device not opened, no plot, check error.fil for problem
               sgrp = 3
               CALL prntxt(Messfl, sclu, sgrp)
            END IF
            IF (cmptyp == 1) THEN
               !             pc, always close workstation after plot
               iclos = 1
               CALL pdnplt(wsid, iclos, iwait)
               wndopn = 0
            ELSE
               !             for other types, just deactivate workstation
               iclos = 0
               CALL pdnplt(wsid, iclos, iwait)
            END IF
         ELSE
            !           can't plot yet, no input defined
            sgrp = 4
            CALL prntxt(Messfl, sclu, sgrp)
         END IF
      END IF
      !       repeat menu if not return and no data selected
      IF (resp == 4) THEN

         IF (cmptyp/=1) THEN
            !       not pc, need to close workstation
            wsid = 1
            iclos = 1
            iwait = 0
            CALL pdnplt(wsid, iclos, iwait)
         END IF
         !     close GKS
         CALL gclks
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE wdplot


SUBROUTINE wdpinp(Messfl, Sclu, Wdmsfl, Inpfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PWDPLT.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXV13 = 13 * MAXVAR
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(OUT) :: Inpfg
   !
   ! Local variable declarations
   !
   INTEGER :: blnks, devcod, dmax, i, ind, j, mxcrv, namlen, ncrv, nvar, ptype, resp, retc, sgrp, &
         & varmax
   INTEGER, DIMENSION(DSNMAX), SAVE :: dsn
   INTEGER, SAVE :: dsncnt, i13, i6, lptype
   INTEGER, EXTERNAL :: lenstr
   CHARACTER(1), DIMENSION(13, MAXVAR), SAVE :: sanam
   CHARACTER(1), DIMENSION(13, MAXVAR) :: varnam
   EXTERNAL anprgt, chrchr, chrdel, ggncrv, gpdvcd, gpinit, prntxt, qresp, wdatrb, wdpini, wdtime, &
         & wdxypl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Get input data for plotting from WDM file as well as specs
   !     for type of plot, axes, and time period.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number for WDM file
   !     INPFG  - flag to indicate if input data has been defined
   !              0 - no input data yet, 1 - input data defined

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + SAVES + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA dsn, dsncnt, lptype, i6, i13, sanam/DSNMAX*0, 0, 0, 6, 13, MAXV13*" "/

   !     + + + END SPECIFICATIONS + + +

   dmax = DSNMAX
   mxcrv = MAXCRV
   varmax = MAXVAR
   Loop_1_1: DO

      !       do main Input menu:  1) time series, 2) x-y of time series,
      !         3) x-y of table, 4) x-y of attributes, 5) return
      sgrp = 8
      CALL qresp(Messfl, Sclu, sgrp, resp)
      IF (resp < 5) THEN
         !         data type selected
         ptype = resp
         !         get specs for data type
         IF (ptype/=lptype) THEN
            !           different type of plot than last one, initialize graphics common
            lptype = ptype
            CALL gpinit
            !           reset Device to screen
            ind = 40
            CALL anprgt(ind, devcod)
            CALL gpdvcd(devcod)
         END IF
         IF (ptype == 1) THEN
            !           time-series plot
            CALL wdtime(Messfl, Sclu, Wdmsfl, ptype, mxcrv, dsn, retc)
         ELSE IF (ptype == 2) THEN
            !           x-y plot of time-series data
            CALL wdxypl(Messfl, Sclu, Wdmsfl, ptype, varmax, dsn, retc)
         ELSE IF (ptype == 3) THEN
            !           table, not currently implemented
            sgrp = 9
            CALL prntxt(Messfl, Sclu, sgrp)
         ELSE IF (ptype == 4) THEN
            !           attribute plot
            CALL wdatrb(Messfl, Sclu, Wdmsfl, dmax, varmax, dsn, dsncnt, sanam, retc)
         END IF
      END IF
      IF (resp == 5 .OR. retc == 0) THEN

         CALL ggncrv(ncrv, nvar)
         IF (nvar > 0) THEN
            !       input data defined
            Inpfg = 1
            IF (ptype == 4) THEN
               !         attribute plot, pretty up names
               i = 13 * varmax
               CALL chrchr(i, sanam, varnam)
               DO i = 1, nvar
                  namlen = lenstr(i6, varnam(1, i))
                  IF (namlen < i6) THEN
                     !             remove blanks between variable name and the operator (+-*/)
                     blnks = 6 - namlen
                     DO j = namlen + 1, namlen + blnks
                        CALL chrdel(i13, namlen + 1, varnam(1, i))
                     END DO
                  END IF
               END DO
            END IF
            !       set defaults for plot
            CALL wdpini(Wdmsfl, nvar, dsn, varnam, ptype)
         ELSE
            !       no input data defined
            Inpfg = 0
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE wdpinp


SUBROUTINE wdtime(Messfl, Sclu, Wdmsfl, Ptype, Mxcrv, Dsn, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'PWDPLT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxcrv
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Ptype
   INTEGER, INTENT(OUT), DIMENSION(Mxcrv) :: Dsn
   INTEGER, INTENT(OUT) :: Retc
   !
   ! Local variable declarations
   !
   INTEGER :: again, cmdid, i, i0, i1, ipos, iret, mxdsn, n, ncrv, nv, nvar, retcod, sgrp
   INTEGER, DIMENSION(2, TSMAX) :: bufpos
   INTEGER, DIMENSION(MAXCRV) :: dtran, dtype, ival, tstep, tunits
   INTEGER, DIMENSION(6) :: edatim, sdatim
   REAL, DIMENSION(BUFMAX) :: yx
   EXTERNAL gpdatr, gpncrv, gptime, pmxcnw, prntxt, q1edit, q1init, qgeti, qseti, wdpcdt, wdpstm, &
         & wdptdt, zipi, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine prompts the user for the time-series data sets to be
   !     included in a time-series plot.  External routines are called which
   !     check the data sets entered by the user and retrieve the data from
   !     the user's WDM file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - message file cluster number
   !     WDMSFL - Fortran unit number of user's WDM file
   !     PTYPE  - plot type
   !              1- time-series plot
   !              2- x-y plot
   !     MXCRV  - max. no. of curves that can be specified by user
   !              (each dsn specified defines a curve)
   !     DSN    - array containing data-set numbers
   !     RETC   - return code
   !               0 - data successfully selected and retrieved
   !              -1 - data not selected and retrieved

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   nvar = 0
   ncrv = 0
   i = 2 * TSMAX
   CALL zipi(i, i0, bufpos)

   !     turn on Previous command
   cmdid = 4
   CALL zstcma(cmdid, i1)
   mxdsn = Mxcrv
   Loop_1_1: DO
      again = 0
      !       allow user to input dsns/modify dsns previously entered
      sgrp = 12
      CALL q1init(Messfl, Sclu, sgrp)
      CALL qseti(mxdsn, Dsn)
      CALL q1edit(iret)
      IF (iret == 1) THEN
         !         user wants to continue, get data set numbers
         CALL qgeti(mxdsn, ival)
         !         check data sets, get time defaults
         CALL wdpcdt(Messfl, Sclu, Wdmsfl, mxdsn, Ptype, ival, nvar, Dsn, retcod)
         IF (retcod == 0) THEN
            !           get time period, time step/units
            CALL wdpstm(Messfl, Sclu, Wdmsfl, nvar, Dsn, ncrv, sdatim, edatim, tstep, tunits, &
                  & dtran, retcod)
            IF (retcod == 0) THEN
               !             number of curves and variables
               CALL gpncrv(ncrv, nvar)
               !             default DTYPE to mean
               CALL zipi(Mxcrv, i1, dtype)
               !             put in common block
               CALL gptime(tstep, tunits, sdatim, edatim, dtype)
            END IF
         END IF
         IF (retcod == -1) THEN
            !           enter data set numbers again
            again = 1
         ELSE IF (retcod == -2) THEN
            !           return to graphics menu
            again = 0
         END IF
      ELSE IF (iret == -1) THEN
         !         oops, start over
         again = 1
      ELSE IF (iret == 2) THEN
         !         user chose Previous, return to Graphics input menu
         retcod = -2
      END IF
      IF (again/=1) THEN

         !     turn off Previous
         CALL zstcma(cmdid, i0)

         IF (nvar > 0 .AND. retcod == 0) THEN
            !       retrieve data, show message
            sgrp = 19
            i1 = 1
            CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, i1, i)
            CALL wdptdt(Wdmsfl, nvar, Dsn, sdatim, edatim, tstep, tunits, dtran, BUFMAX, yx, &
                  & bufpos, retcod)
            IF (retcod == 0) THEN
               !         put retrieved data in common block
               ipos = 1
               DO n = 1, nvar
                  nv = bufpos(2, n) - bufpos(1, n) + 1
                  CALL gpdatr(n, ipos, nv, yx(ipos), retcod)
                  ipos = ipos + nv
               END DO
               Retc = 0
            ELSE
               !         problem retrieving data, return to input screen
               Retc = -1
               sgrp = 18
               CALL prntxt(Messfl, Sclu, sgrp)
            END IF
         ELSE
            !       return to input screen
            Retc = -1
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE wdtime


SUBROUTINE wdxypl(Messfl, Sclu, Wdmsfl, Ptype, Varmax, Dsn, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PWDPLT.INC'
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'PBFMAX.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Varmax
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Ptype
   INTEGER, INTENT(OUT), DIMENSION(Varmax) :: Dsn
   INTEGER, INTENT(OUT) :: Retc
   !
   ! Local variable declarations
   !
   INTEGER :: again, cmdid, i, i0, i1, ipos, iret, mxdsn, n, ncrv, nv, nvar, retcod, sgrp
   INTEGER, DIMENSION(2, TSMAX) :: bufpos
   INTEGER, DIMENSION(MAXVAR) :: dtran, ival
   INTEGER, DIMENSION(6, MAXCRV) :: edatim, sdatim
   INTEGER, DIMENSION(MAXCRV) :: tstep, tunits
   REAL, DIMENSION(BUFMAX) :: yx
   EXTERNAL gpdatr, gpncrv, pmxcnw, prntxt, q1edit, q1init, qgeti, qseti, wdpcdt, wdpstx, wdptdx, &
         & zipi, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine prompts the user for time-series data sets to be
   !     included in an x-y plot.  External routines are called which
   !     check the data sets entered by the user and retrieve the data
   !     from the user's WDM file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number of message file
   !     WDMSFL - Fortran unit number of user's WDM file
   !     PTYPE  - plot type
   !              1- time-series plot
   !              2- x-y plot
   !     VARMAX - max. no. of variables (dsns) that can be specified by user
   !     DSN    - array of data-set numbers chosen by user
   !     RETC   - return code
   !               0 - data successfully retrieved
   !              -1 - data not retrieved

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   nvar = 0
   ncrv = 0
   i = 2 * TSMAX
   CALL zipi(i, i0, bufpos)
   cmdid = 4

   !     get time-series data sets for x-y plot
   mxdsn = Varmax
   Loop_1_1: DO
      again = 0
      !       turn on Previous command
      CALL zstcma(cmdid, i1)

      !       allow user to input dsns/modify dsns previously entered
      sgrp = 13
      CALL q1init(Messfl, Sclu, sgrp)
      CALL qseti(mxdsn, Dsn)
      CALL q1edit(iret)
      IF (iret == 1) THEN
         !         user wants to continue, check data sets, get time defaults
         CALL qgeti(mxdsn, ival)
         !         check data sets, get time defaults
         CALL wdpcdt(Messfl, Sclu, Wdmsfl, mxdsn, Ptype, ival, nvar, Dsn, retcod)
         IF (retcod == 0) THEN
            !           get time period, time steps and units
            CALL wdpstx(Messfl, Sclu, Wdmsfl, nvar, Dsn, ncrv, sdatim, edatim, tstep, tunits, &
                  & dtran, retcod)
            !             put number of curves and variables
            IF (retcod == 0) CALL gpncrv(ncrv, nvar)
         END IF
         IF (retcod == -1) THEN
            !           enter data set numbers again
            again = 1
         ELSE IF (retcod == -2) THEN
            !           return to graphics menu
            again = 0
         END IF
      ELSE IF (iret == -1) THEN
         !         oops, start over
         again = 1
      ELSE IF (iret == 2) THEN
         !         user chose Previous, return to Graphics input menu
         retcod = -2
      END IF
      IF (again/=1) THEN

         !     turn off Previous
         CALL zstcma(cmdid, i0)

         IF (nvar > 0 .AND. retcod == 0) THEN
            !       retrieve data, show message
            sgrp = 19
            i1 = 1
            CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, i1, i)
            CALL wdptdx(Wdmsfl, nvar, ncrv, Dsn, sdatim, edatim, tstep, tunits, dtran, BUFMAX, yx, &
                  & bufpos, retcod)
            IF (retcod == 0) THEN
               !         put in common block
               ipos = 1
               DO n = 1, nvar
                  nv = bufpos(2, n) - bufpos(1, n) + 1
                  CALL gpdatr(n, ipos, nv, yx(ipos), retcod)
                  ipos = ipos + nv
               END DO
               Retc = 0
            ELSE
               !         problem retrieving data
               Retc = -1
               sgrp = 18
               CALL prntxt(Messfl, Sclu, sgrp)
            END IF
         ELSE
            !       no data to retrieve
            Retc = -1
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE wdxypl


SUBROUTINE wdatrb(Messfl, Sclu, Wdmsfl, Dmax, Varmax, Dsn, Dsncnt, Sanam, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'PBFMAX.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dmax
   INTEGER, INTENT(IN) :: Varmax
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN), DIMENSION(Dmax) :: Dsn
   INTEGER, INTENT(IN) :: Dsncnt
   CHARACTER(1), INTENT(OUT), DIMENSION(13, Varmax) :: Sanam
   INTEGER, INTENT(OUT) :: Retc
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   INTEGER, DIMENSION(2, TSMAX) :: bufpos
   INTEGER :: cnum, i, i0, i1, i6, i7, inum, ipos, iret, j, mxline, n, ncrv, nrow, nv, nvar, &
         & previd, retcod, rnum, scflag, scinit, sgrp, wrtflg
   INTEGER, DIMENSION(6, 3, 5) :: cval
   INTEGER, DIMENSION(5) :: ival, optx, opty, rowarr
   CHARACTER(8) :: pthnam
   REAL :: rval
   INTEGER, DIMENSION(2, 10) :: saind, salen, satyp
   CHARACTER(1), DIMENSION(80, 5) :: tbuff
   INTEGER, DIMENSION(3, TSMAX) :: wchvr
   INTEGER, DIMENSION(TSMAX) :: which
   REAL, DIMENSION(BUFMAX) :: yx
   EXTERNAL chkatr, chrchr, gpdatr, gpncrv, gpvwch, gpwcxy, pmxtxi, pmxtxt, prntxt, prwmse, &
         & qrescx, wdpadt, zgtret, zipc, zipi, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets names of attributes from user to plot an x-y plot
   !     of attribute values for the data sets put in buffer by user.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number of message file
   !     WDMSFL - Fortran unit number of user's WDM file
   !     DMAX   - maximum number of data sets that can be specified by user
   !     VARMAX - max. no. of variables (attributes) that user can specify
   !     DSN    - array of data-set numbers specified by user
   !     DSNCNT - number of data sets specified by user
   !     SANAM  - array of all attribute names entered by user
   !     RETC   - return code
   !               0 - data successfully retrieved
   !              -1 - data not retrieved

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   pthnam = "GIA     "
   i0 = 0
   i1 = 1
   i6 = 6
   i7 = 7
   blnk = " "
   nvar = 0
   ncrv = 0
   i = 2 * TSMAX
   CALL zipi(i, i0, bufpos)
   i = 20
   CALL zipi(i, i0, saind)
   CALL zipi(i, i0, satyp)
   CALL zipi(i, i0, salen)
   rval = 0.0
   previd = 4
   !     define variables for PMXTXI screens
   mxline = 10
   wrtflg = 0
   inum = 1

   !     allow user to select data sets containing attributes
   CALL prwmse(Messfl, Wdmsfl, Dmax, pthnam, Dsn, Dsncnt)
   IF (Dsncnt > 0) THEN
      !       data sets selected
      nrow = 5
      CALL zipi(nrow, i0, rowarr)
      CALL zipc(80 * nrow, blnk, tbuff)
      cnum = 6
      CALL zipi(cnum * nrow * 3, i0, cval)
      DO i = 1, nrow
         ival(i) = i
         !         copy any var. names, operators previously stored in SANAM to TBUFF
         j = 2 * (i - 1) + 1
         CALL chrchr(i6, Sanam(1, j), tbuff(2, i))
         CALL chrchr(i6, Sanam(1, j + 1), tbuff(8, i))
         CALL chrchr(i7, Sanam(7, j), tbuff(14, i))
         CALL chrchr(i7, Sanam(7, j + 1), tbuff(21, i))
      END DO
      !       allow 'Previous' command
      CALL zstcma(previd, i1)
      !       identify attributes to be plotted
      inum = 1
      rnum = 1
      scflag = 1
      sgrp = 14
      CALL qrescx(Messfl, Sclu, sgrp, inum, rnum, cnum, nrow, scflag, ival, [rval], cval, tbuff)
      !       get user exit command
      CALL zgtret(iret)
      !       turn off Previous
      CALL zstcma(previd, i0)
      IF (iret == 1) THEN
         !         user wants to continue, copy user's input into SANAM
         DO i = 1, nrow
            j = 2 * (i - 1) + 1
            CALL chrchr(i6, tbuff(2, i), Sanam(1, j))
            CALL chrchr(i6, tbuff(8, i), Sanam(1, j + 1))
            CALL chrchr(i7, tbuff(14, i), Sanam(7, j))
            CALL chrchr(i7, tbuff(21, i), Sanam(7, j + 1))
         END DO
         !         check attributes specified by user
         CALL chkatr(Messfl, Sclu, nrow, cval, tbuff, Varmax, Sanam, opty, optx, saind, satyp, &
               & salen, rowarr, ncrv, nvar, retcod)
         scinit = retcod
         !           get the data values
         IF (nvar > 0) CALL wdpadt(Messfl, Sclu, Wdmsfl, saind, satyp, salen, BUFMAX, Dsncnt, Dsn, &
               & opty, optx, rowarr, nvar, ncrv, scinit, Sanam, yx, bufpos, &
               & which, wchvr)

         IF (scinit < 0) THEN
            !           had some problems
            Retc = -1
            IF (ncrv > 0) THEN
               !             print error msg.s, show how many valid curves they have
               sgrp = 20
               CALL pmxtxi(Messfl, Sclu, sgrp, mxline, scinit, wrtflg, inum, [ncrv])
            ELSE
               !             print error msg.s, let user know there are no curves to plot
               sgrp = 21
               CALL pmxtxt(Messfl, Sclu, sgrp, mxline, scinit)
            END IF
         ELSE IF (ncrv == 0) THEN
            !           no curves, will need one before plotting
            Retc = -1
            sgrp = 21
            CALL prntxt(Messfl, Sclu, sgrp)
         ELSE
            !           show how many valid curves specified
            !           set screen window name
            Retc = 0
            sgrp = 20
            CALL pmxtxi(Messfl, Sclu, sgrp, mxline, scinit, wrtflg, inum, [ncrv])
            !           put number of curves and number of variables
            CALL gpncrv(ncrv, nvar)
            !           put data in common
            ipos = 1
            DO n = 1, nvar
               nv = bufpos(2, n) - bufpos(1, n) + 1
               CALL gpdatr(n, ipos, nv, yx(ipos), retcod)
               ipos = ipos + nv
            END DO
            CALL gpvwch(i1, nvar, which)
            DO i = 1, ncrv
               CALL gpwcxy(i, wchvr(1, i), wchvr(2, i))
            END DO
         END IF
      ELSE IF (iret == 2) THEN
         !         user chose Previous--drop out of this routine
         !         and return to Graphics input menu
         Retc = -1
      END IF
      !       end if (dsncnt.gt.0)
   ELSE
      !       no data sets selected
      Retc = -1
   END IF

END SUBROUTINE wdatrb


SUBROUTINE chkatr(Messfl, Sclu, Nrow, Cval, Tbuff, Varmax, Sanam, Opty, Optx, Saind, Satyp, Salen, &
      & Rowarr, Ncrv, Nvar, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Varmax
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN), DIMENSION(6, 3, Nrow) :: Cval
   CHARACTER(1), INTENT(IN), DIMENSION(80, Nrow) :: Tbuff
   CHARACTER(1), INTENT(INOUT), DIMENSION(13, Varmax) :: Sanam
   INTEGER, INTENT(INOUT), DIMENSION(Nrow) :: Opty
   INTEGER, INTENT(INOUT), DIMENSION(Nrow) :: Optx
   INTEGER, INTENT(OUT), DIMENSION(2, 10) :: Saind
   INTEGER, INTENT(OUT), DIMENSION(2, 10) :: Satyp
   INTEGER, INTENT(OUT), DIMENSION(2, 10) :: Salen
   INTEGER, INTENT(OUT), DIMENSION(Nrow) :: Rowarr
   INTEGER, INTENT(OUT) :: Ncrv
   INTEGER, INTENT(OUT) :: Nvar
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: atrln1, atrln2, crvnum, i, i0, i6, ind1, ind2, ind3, ind4, init, inum, mxline, &
         & salen1, salen2, salen3, salen4, satyp1, satyp2, satyp3, satyp4, sgrp, wrtflg
   CHARACTER(1) :: blnk
   INTEGER, EXTERNAL :: lenstr
   EXTERNAL chkatx, chrchr, pmxtxi, zipc, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine checks the names of attributes to be plotted,
   !     along with the names of any attributes to be arithmetically
   !     combined (+-/or*) with each pair of attributes.  Index number,
   !     type, and length of each attribute is returned.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number of message file
   !     NROW   - number of rows of input allowed to user; a pair of
   !              attributes can be specified on each row to define
   !              a curve on the x-y plot
   !     CVAL   - array containing information about char. responses from
   !              attribute input screen
   !     TBUFF  - array of all attribute names, arithmetic operators
   !              entered by user
   !     VARMAX - max. no. of variables (attr.s) that can be specified by user
   !              (an attr. which is arithmetically combined w/ another is
   !               considered to be 1 variable)
   !     SANAM  - array of all attribute names entered by user
   !     OPTY   - array of response sequence numbers of arithmetic operators
   !              for y-axis
   !     OPTX   - array of response sequence numbers of arithmetic operators
   !              for x-axis
   !     **Note:  For the following 3 arrays, the 1st row is used to store
   !              values pertaining to the pairs of attributes specified
   !              for each curve.  The 2nd row is used to store the values
   !              pertaining to the optional attributes which can be
   !              specified to modify the pairs.  Each column corresponds
   !              to a variable number.
   !     SAIND  - array of attribute index numbers
   !     SATYP  - array of attribute data types
   !     SALEN  - array of attribute lengths
   !     ROWARR - array containing no. of input screen row on which user
   !              specified each curve
   !     NCRV   - number of curves specified by user
   !     NVAR   - no. of variables (atributes) specified by user; 2 attrib.s
   !              (which may be combined arithmetically w/ other attrib.s)
   !              must be specified to define a curve
   !     RETCOD - return code
   !              0 - all ok
   !             -1 - problem in user's specification of attributes

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i6 = 6
   blnk = " "
   CALL zipi(Nrow, i0, Opty)
   CALL zipi(Nrow, i0, Optx)
   i = 130
   CALL zipc(i, blnk, Sanam)
   init = 1
   wrtflg = 1
   mxline = 10

   DO i = 1, Nrow
      atrln1 = lenstr(i6, Tbuff(2, i))
      atrln2 = lenstr(i6, Tbuff(8, i))
      !       set curve number for PMXTXM screens
      IF ((atrln1 == 0 .AND. atrln2 > 0) .OR. (atrln1 > 0 .AND. atrln2 == 0)) THEN
         !         only 1 attribute specified, need a pair for x-y plot
         inum = 1
         crvnum = i
         sgrp = 25
         CALL pmxtxi(Messfl, Sclu, sgrp, mxline, init, wrtflg, inum, [crvnum])
         init = -1
      ELSE IF (atrln1 > 0 .AND. atrln2 > 0) THEN
         !         pair of attributes specified, check first one
         CALL chkatx(Messfl, Sclu, i, init, Tbuff(2, i), ind1, satyp1, salen1)
         !         check second attribute of pair
         CALL chkatx(Messfl, Sclu, i, init, Tbuff(8, i), ind2, satyp2, salen2)
         IF (ind1 > 0 .AND. ind2 > 0) THEN
            !           both pairs are good
            Ncrv = Ncrv + 1
            !           store no. of row of input screen on which curve specified by user
            Rowarr(Ncrv) = i
            Nvar = 2 * (Ncrv - 1) + 1
            CALL chrchr(i6, Tbuff(2, i), Sanam(1, Nvar))
            Saind(1, Nvar) = ind1
            Satyp(1, Nvar) = satyp1
            Salen(1, Nvar) = salen1
            Nvar = Nvar + 1
            CALL chrchr(i6, Tbuff(8, i), Sanam(1, Nvar))
            Saind(1, Nvar) = ind2
            Satyp(1, Nvar) = satyp2
            Salen(1, Nvar) = salen2

            IF (lenstr(i6, Tbuff(15, i)) > 0) THEN
               !             user selected optional attribute for y-axis
               CALL chkatx(Messfl, Sclu, i, init, Tbuff(15, i), ind3, satyp3, salen3)
               IF (ind3 > 0) THEN
                  !               add operator and attribute name to y-axis attr. name in SANAM
                  Sanam(7, Nvar - 1) = Tbuff(14, i)
                  CALL chrchr(i6, Tbuff(15, i), Sanam(8, Nvar - 1))
                  Saind(2, Nvar - 1) = ind3
                  Satyp(2, Nvar - 1) = satyp3
                  Salen(2, Nvar - 1) = salen3
                  Opty(i) = Cval(3, 1, i)
               ELSE
                  Opty(i) = 0
               END IF
            END IF
            IF (lenstr(i6, Tbuff(22, i)) > 0) THEN
               !             user selected optional attribute for x-axis
               CALL chkatx(Messfl, Sclu, i, init, Tbuff(22, i), ind4, satyp4, salen4)
               IF (ind4 > 0) THEN
                  !               add operator and attribute name to x-axis attr. name in SANAM
                  Sanam(7, Nvar) = Tbuff(21, i)
                  CALL chrchr(i6, Tbuff(22, i), Sanam(8, Nvar))
                  Saind(2, Nvar) = ind4
                  Satyp(2, Nvar) = satyp4
                  Salen(2, Nvar) = salen4
                  Optx(i) = Cval(5, 1, i)
               ELSE
                  Optx(i) = 0
               END IF
            END IF
            !           end if (ind1.gt.0 .and. ind2.gt.0)
         END IF
         !         end else if (atrln1.gt.0 .and. atrln2.gt.0)
      END IF
   END DO

   Retcod = init

END SUBROUTINE chkatr


SUBROUTINE wdpcdt(Messfl, Sclu, Wdmsfl, Mxvar, Ptype, Ival, Nvar, Dsn, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxvar
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Ptype
   INTEGER, INTENT(IN), DIMENSION(Mxvar) :: Ival
   INTEGER, INTENT(INOUT) :: Nvar
   INTEGER, INTENT(OUT), DIMENSION(Mxvar) :: Dsn
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: i, i0, icrv, init, inum, iret, iwrt, j, kind, kount, lpth, mxln, sgrp
   CHARACTER(8), DIMENSION(2) :: pthnam
   INTEGER, EXTERNAL :: wdckdt
   EXTERNAL pmxtxi, qresp, zipi, zmnsst, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Check data set existence, type, and time period
   !     for data sets entered by user to be plotted.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number for WDM file
   !     MXVAR  - maximum number of data sets for plotting
   !     PTYPE  - plot type, 1 - time series, 2 - X-Y
   !     IVAL   - array of input data-set numbers
   !     NVAR   - number of data sets
   !     DSN    - buffer of data-set numbers for plotting
   !     RETCOD - return code
   !               0 - everything is ok
   !              -1 - return to data set selection screen
   !              -2 - return to input screen

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     make sure data set buffer is empty
   i0 = 0
   CALL zipi(Mxvar, i0, Dsn)

   !     set window names for messages
   lpth = 2
   IF (Ptype == 1) THEN
      !       time series
      pthnam(1) = "Time    "
      pthnam(2) = "T       "
   ELSE
      !       x-y plot
      pthnam(1) = "X-Y     "
      pthnam(2) = "X       "
   END IF
   CALL zwnsop(lpth, pthnam)

   !     define variables for PMXTXI screens
   inum = 1
   mxln = 10
   init = 1
   iwrt = -1
   icrv = 0
   Nvar = 0
   i = 0
   Loop_1_1: DO
      !       check each curve
      icrv = icrv + 1
      kount = 0
      DO j = 1, Ptype
         !         check each variable for the curve
         i = i + 1
         IF (Ival(i) > 0) THEN
            !           is it the correct kind of data set?
            kind = wdckdt(Wdmsfl, Ival(i))
            IF (kind == 1) THEN
               !             time-series data set, as required
               kount = kount + 1
            ELSE
               !             some problem with data set
               IF (kind == 0) THEN
                  !               data set does not exist
                  sgrp = 45
               ELSE IF (kind > 1) THEN
                  !               data set exists but is not time series
                  sgrp = 46
               END IF
               !             print message
               CALL pmxtxi(Messfl, Sclu, sgrp, mxln, init, iwrt, inum, Ival(i))
               CALL zmnsst
               init = 0
            END IF
         END IF
      END DO
      IF (Ptype == 1 .AND. kount == 1) THEN
         !         good data set for time series plot
         Nvar = Nvar + 1
         Dsn(Nvar) = Ival(i)
      ELSE IF (Ptype == 2 .AND. kount == 2) THEN
         !         good data sets for x-y plot
         Nvar = Nvar + 1
         Dsn(Nvar) = Ival(i - 1)
         Nvar = Nvar + 1
         Dsn(Nvar) = Ival(i)
      ELSE IF (Ptype == 2 .AND. kount == 1) THEN
         !         x-y plot requires a pair of time series
         sgrp = 47
         CALL pmxtxi(Messfl, Sclu, sgrp, mxln, init, iwrt, inum, [icrv])
         CALL zmnsst
         init = 0
      END IF
      IF (i >= Mxvar) THEN

         IF (init == 1) THEN
            !       all data sets are valid
            Retcod = 0
         ELSE
            !       some problems with data sets
            IF (Nvar == 0) THEN
               !         no valid data sets, return to: 1-Select,2-Input
               sgrp = 48
               iret = 1
            ELSE
               !         at least one data set: 1-Select,2-Input,3-Continue
               sgrp = 49
               iret = 3
            END IF
            CALL zwnsop(lpth, pthnam)
            CALL qresp(Messfl, Sclu, sgrp, iret)
            IF (iret == 3) THEN
               !         use remaining data sets
               Retcod = 0
            ELSE
               !         Select data sets or return to Input
               Retcod = -iret
            END IF
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE wdpcdt


SUBROUTINE wdpstn(Messfl, Sclu, Wdmsfl, Ptype, Nvar, Dsn, Bufmax, Sdatim, Edatim, Ts, Tu, Dtran, &
      & Ncrv, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Nvar
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Ptype
   INTEGER, INTENT(IN), DIMENSION(Nvar) :: Dsn
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, INTENT(OUT), DIMENSION(6) :: Sdatim
   INTEGER, INTENT(OUT), DIMENSION(6) :: Edatim
   INTEGER, INTENT(OUT), DIMENSION(5) :: Ts
   INTEGER, INTENT(OUT), DIMENSION(5) :: Tu
   INTEGER, INTENT(OUT), DIMENSION(5) :: Dtran
   INTEGER, INTENT(OUT) :: Ncrv
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(160) :: buff
   INTEGER :: corm, flag, i, i0, i1, i6, ic, ii, ilen, init, iret, iwrt, j, lpth, npts, retc, &
         & saind, sgrp, totpts
   INTEGER, DIMENSION(10, 3) :: cval
   REAL(KIND=REAL64), DIMENSION(1) :: ddum
   INTEGER, DIMENSION(2) :: inum
   INTEGER, DIMENSION(17) :: ival
   CHARACTER(8), DIMENSION(2) :: pthnam
   REAL, DIMENSION(1) :: rdum
   EXTERNAL copyi, pmxtxi, qrescz, qresp, timdif, wdbsgi, wtdate, zgtret, zipc, zipi, zmnsst, &
         & zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine finds start and end dates of each data set and
   !     asks user to pick start and end dates, time step and
   !     time units.  Non-zero return code if data set doesn't exist
   !     or if there is no common time period.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     MESSFL - Fortran unit number of ANNIEQ message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number of users WDM file
   !     PTYPE  - plot type, 1 - time series, 2 - X-Y
   !     NVAR   - number of data sets to use
   !     DSN    - buffer of data set numbers
   !     BUFMAX - total number of data points possible
   !     SDATIM - starting date yr/mo/dy/hr/min/sec
   !     EDATIM - ending date yr/mo/dy/hr/min/sec
   !     TS     - array of number of time units in time interval
   !     TU     - array of time units
   !              (1-sec, 2-min, 3-hour, 4-day, 5-mon, 6-yr)
   !     DTRAN  - array of data transformations for time-series data
   !     NCRV   - number of curves
   !     RETCOD - return code,
   !              0 - all ok,
   !             -1 - go back to data set specification screen
   !             -2 - go back to graphics menu

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i6 = 6
   blnk = " "

   i = 5
   CALL zipi(i, i0, Ts)
   CALL zipi(i, i0, Tu)
   CALL zipi(i, i0, Dtran)

   !     set window name
   lpth = 2
   IF (Ptype == 1) THEN
      !       time-series plot
      pthnam(1) = "Time    "
      pthnam(2) = "T       "
   ELSE IF (Ptype == 2) THEN
      !       x-y plot
      pthnam(1) = "X-Y     "
      pthnam(2) = "X       "
   END IF

   !     get common time period
   corm = 1
   CALL wtdate(Wdmsfl, Nvar, Dsn, corm, Sdatim, Edatim, Retcod)
   Ncrv = 0
   IF (Retcod == 0) THEN
      !       dates retrieved ok
      DO i = 1, Nvar, Ptype
         !         get time step and units for each curve
         Ncrv = Ncrv + 1
         saind = 33
         CALL wdbsgi(Wdmsfl, Dsn(i), saind, i1, Ts(Ncrv), retc)
         IF (retc/=0) Retcod = retc
         saind = 17
         CALL wdbsgi(Wdmsfl, Dsn(i), saind, i1, Tu(Ncrv), Retcod)
         IF (retc/=0) Retcod = retc
      END DO
   END IF

   IF (Retcod/=0) THEN
      !       problem with at least one data set
      IF (Retcod == -6) THEN
         !         not all data sets have data
         sgrp = 12
      ELSE IF (Retcod == 2) THEN
         !         no common period found
         sgrp = 25
      ELSE
         !         some other problem, (should be caught above, but just in case)
         sgrp = 13
         WRITE(99, *) "In WDPSTN, retcod =", Retcod
      END IF
      !       return to : 1-dsn menu, 2-graphics menu
      CALL zwnsop(lpth, pthnam)
      CALL qresp(Messfl, Sclu, sgrp, iret)
      Retcod = -iret
   ELSE
      Loop_1_1: DO
         !       get info from user about curves
         flag = 0
         ii = Ncrv + 12
         ic = 2 * Ncrv
         CALL copyi(i6, Sdatim, ival(1))
         CALL copyi(i6, Edatim, ival(7))
         DO i = 1, Ncrv
            ival(12 + i) = Ts(i)
            j = 2 * (i - 1) + 1
            cval(j, 1) = Tu(i)
            cval(j + 1, 1) = Dtran(i) + 1
         END DO
         CALL zwnsop(lpth, pthnam)
         sgrp = 14 + Ncrv
         ilen = 20 * Ncrv + 60
         CALL zipc(ilen, blnk, buff)
         CALL qrescz(Messfl, Sclu, sgrp, ii, i1, i1, ic, i1, i1, ilen, ival, rdum, ddum, cval, &
               & buff)
         !         get user exit command value
         CALL zgtret(iret)
         IF (iret == 1) THEN
            !           user wants to continue
            CALL copyi(i6, ival(1), Sdatim)
            CALL copyi(i6, ival(7), Edatim)
            totpts = 0
            DO i = 1, Ncrv
               Ts(i) = ival(12 + i)
               j = 2 * (i - 1) + 1
               Tu(i) = cval(j, 1)
               Dtran(i) = cval(j + 1, 1) - 1
               !             compute number of points
               CALL timdif(Sdatim, Edatim, Tu(i), Ts(i), npts)
               totpts = totpts + Ptype * npts
            END DO

            IF (totpts > Bufmax) THEN
               !             Too many data points to plot, current is &, max is &.
               init = 1
               iwrt = -1
               ii = 2
               inum(1) = totpts
               inum(2) = Bufmax
               IF (Ncrv == 1) THEN
                  !               don't include line about reduceing # of curves
                  sgrp = 41
               ELSE
                  !               include line about reduceing # of curves
                  sgrp = 42
               END IF
               CALL zmnsst
               CALL zwnsop(lpth, pthnam)
               CALL pmxtxi(Messfl, Sclu, sgrp, i1, init, iwrt, ii, inum)
               !             return to: 1-select dsn, 2-graphics, 3-change time
               sgrp = 43
               CALL zmnsst
               CALL qresp(Messfl, Sclu, sgrp, iret)
               IF (iret == 3) THEN
                  !               change the time period and/or time step
                  flag = 1
               ELSE
                  !               abandon these curves
                  Retcod = -iret
                  flag = 0
               END IF
            END IF
         ELSE
            !           back to data set specification screen
            Retcod = -1
         END IF
         IF (flag/=1) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   IF (Retcod/=0) THEN
      !       user chose to return to dsn specification screen or graphics screen
      !       reset number of variables and curves back to zero
      Nvar = 0
      Ncrv = 0
   END IF

END SUBROUTINE wdpstn


SUBROUTINE wdptdt(Wdmsfl, Nvar, Dsn, Sdatim, Edatim, Ts, Tu, Dtran, Bufmax, Yx, Bufpos, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nvar
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN), DIMENSION(Nvar) :: Dsn
   INTEGER, INTENT(IN), DIMENSION(6) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(6) :: Edatim
   INTEGER, INTENT(IN), DIMENSION(Nvar) :: Ts
   INTEGER, INTENT(IN), DIMENSION(Nvar) :: Tu
   INTEGER, INTENT(IN), DIMENSION(Nvar) :: Dtran
   REAL, INTENT(OUT), DIMENSION(Bufmax) :: Yx
   INTEGER, INTENT(OUT), DIMENSION(2, Nvar) :: Bufpos
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: i, ipos, npts, qflag
   EXTERNAL timdif, tsbget, tsbtim, tsbwds
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Gets time-series data from a WDM file for the specified
   !     data sets and time period and puts it in the YX array for
   !     a time series plot.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - Fortran unit number of WDM file
   !     NVAR   - number of data sets
   !     DSN    - data set numbers to use
   !     SDATIM - starting date yr,mo,dy,hr,min,sec
   !     EDATIM - ending date yr,mo,dy,hr,min,sec
   !     TS     - array of time steps
   !     TU     - array of time units (1-sec,2-min,3-hr,4-dy,5-mo,-6-yr)
   !     DTRAN  - array of data transformations for time-series data
   !     BUFMAX - size of YX array
   !     YX     - array of values to plot
   !     BUFPOS - array of positions in YX buffer for start/end of data
   !     RETCOD - return code from time-series get, 0 if OK

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   ipos = 1
   qflag = 30
   i = 1
   Loop_1_1: DO
      !       determine number of points for this curve
      CALL timdif(Sdatim, Edatim, Tu(i), Ts(i), npts)
      !       get the data from the WDM file
      IF (npts <= 0) THEN
         !         problem here, can't get data
         Retcod = -1
      ELSE
         !         everything a-okay
         CALL tsbwds(Wdmsfl, Dsn(i))
         CALL tsbtim(Tu(i), Ts(i), Dtran(i), qflag)
         CALL tsbget(Sdatim, npts, Yx(ipos), Retcod)
      END IF
      IF (Retcod == 0) THEN
         !         set start/ending positions in buffer
         Bufpos(1, i) = ipos
         Bufpos(2, i) = ipos + npts - 1
         !         write (99,*)'Set BUFPOS,NVAR,BUFPOS',I,BUFPOS(1,I),BUFPOS(2,I)
         !         WRITE (99,*) 'In WDPTDT:  get dsn,retc=', DSN(I), RETCOD
         ipos = ipos + npts
      ELSE
         !         problem retrieving time series data
         WRITE(99, *) "In WDPTDT:  error retrieving data"
         WRITE(99, *) "          dsn, retcod=", Dsn(i), Retcod
      END IF
      !       increment variable counter
      i = i + 1
      IF (i > Nvar .OR. Retcod/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wdptdt


SUBROUTINE wdptdx(Wdmsfl, Nvar, Ncrv, Dsn, Sdatim, Edatim, Ts, Tu, Dtran, Bufmax, Yx, Bufpos, &
      & Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nvar
   INTEGER, INTENT(IN) :: Ncrv
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN), DIMENSION(Nvar) :: Dsn
   INTEGER, INTENT(IN), DIMENSION(6, Ncrv) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(6, Ncrv) :: Edatim
   INTEGER, INTENT(IN), DIMENSION(Ncrv) :: Ts
   INTEGER, INTENT(IN), DIMENSION(Ncrv) :: Tu
   INTEGER, INTENT(IN), DIMENSION(Nvar) :: Dtran
   REAL, INTENT(OUT), DIMENSION(Bufmax) :: Yx
   INTEGER, INTENT(OUT), DIMENSION(2, Nvar) :: Bufpos
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: i, ipos, j, npts, qflag
   EXTERNAL timdif, tsbget, tsbtim, tsbwds
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Gets time-series data from a WDM file for the specified
   !     data set and time period and puts it in the YX array for
   !     an X-Y time plot.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - Fortran unit number of WDM file
   !     PTYPE  - plot type, 1 - time series, 2 - X-Y
   !     NVAR   - number of variables
   !     NCRV   - number of curves (should be half NVAR)
   !     DSN    - data set numbers to use
   !     SDATIM - starting date yr,mo,dy,hr,min,sec
   !     EDATIM - ending date yr,mo,dy,hr,min,sec
   !     TS     - array of time steps
   !     TU     - array of time units (1-sec,2-min,3-hr,4-dy,5-mo,-6-yr)
   !     DTRAN  - array of data transformations for time-series data
   !     BUFMAX - size of YX array
   !     YX     - array of values to plot
   !     BUFPOS - array of positions in YX buffer for start/end of data
   !     RETCOD - return code from time-series get, 0 if OK

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   ipos = 1
   qflag = 30
   i = 1
   j = 0
   Loop_1_1: DO
      IF (mod(i, 2) == 1) THEN
         !         first of two variables for this curve, increment curve counter
         j = j + 1
         !         how many points for the curve
         CALL timdif(Sdatim(1, j), Edatim(1, j), Tu(j), Ts(j), npts)
      END IF
      !       get the data from the WDM file
      IF (npts <= 0) THEN
         !         problem here, can't get data
         Retcod = -1
      ELSE
         !         everything a-okay
         CALL tsbwds(Wdmsfl, Dsn(i))
         CALL tsbtim(Tu(j), Ts(j), Dtran(i), qflag)
         CALL tsbget(Sdatim(1, j), npts, Yx(ipos), Retcod)
      END IF
      IF (Retcod == 0) THEN
         !         set start/ending positions in buffer
         Bufpos(1, i) = ipos
         Bufpos(2, i) = ipos + npts - 1
         !         write (99,*)'Set BUFPOS,NVAR,BUFPOS',I,BUFPOS(1,I),BUFPOS(2,I)
         !         WRITE (99,*) 'In WDPTDX:  get dsn,retc=', DSN(I), RETCOD
         ipos = ipos + npts
      ELSE
         !         problem retrieving time series data
         WRITE(99, *) "In WDPTDX:  error retrieving data"
         WRITE(99, *) "          dsn, retcod=", Dsn(i), Retcod
      END IF
      !       increment variable counter
      i = i + 1
      IF (i > Nvar .OR. Retcod/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wdptdx


SUBROUTINE wdpadt(Messfl, Sclu, Wdmsfl, Saind, Satyp, Salen, Bufmax, Dsncnt, Dsn, Opty, Optx, &
      & Rowarr, Nvar, Ncrv, Init, Sanam, Yx, Bufpos, Which, Wchvr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(INOUT) :: Nvar
   INTEGER, INTENT(INOUT) :: Ncrv
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN), DIMENSION(2, Nvar) :: Saind
   INTEGER, INTENT(IN), DIMENSION(2, Nvar) :: Satyp
   INTEGER, INTENT(IN), DIMENSION(2, Nvar) :: Salen
   INTEGER, INTENT(IN), DIMENSION(Dsncnt) :: Dsn
   INTEGER, INTENT(IN), DIMENSION(5) :: Opty
   INTEGER, INTENT(IN), DIMENSION(5) :: Optx
   INTEGER, INTENT(IN), DIMENSION(5) :: Rowarr
   INTEGER, INTENT(IN) :: Init
   CHARACTER(1), INTENT(IN), DIMENSION(13, Nvar) :: Sanam
   REAL, INTENT(OUT), DIMENSION(Bufmax) :: Yx
   INTEGER, INTENT(OUT), DIMENSION(2, Nvar) :: Bufpos
   INTEGER, INTENT(OUT), DIMENSION(Nvar) :: Which
   INTEGER, INTENT(OUT), DIMENSION(3, Ncrv) :: Wchvr
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   INTEGER :: currvr, errflg, i, i13, icrv, igdcrv, ipos, ivar, length, option, totvls, var1
   REAL, DIMENSION(600, 2) :: tempyx
   CHARACTER(1), DIMENSION(13, 20) :: tmpnam
   EXTERNAL chrchr, filtmp, movtmp, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Gets attribute values from a WDM file for the specified
   !     data sets and puts them in the YX array.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number of message file
   !     WDMSFL - Fortran unit number of WDM file
   !     **Note:  For the following 3 arrays, the 1st row is used to store
   !              values pertaining to the pairs of attributes specified
   !              for each curve.  The 2nd row is used to store the values
   !              pertaining to the optional attributes which can be
   !              specified to modify the pairs.  Each column corresponds
   !              to a variable number.
   !     SAIND  - array of attribute indices being plotted
   !     SATYP  - array of attribute types being plotted
   !     SALEN  - array of attribute lengths being plotted
   !     BUFMAX - size of YX array
   !     DSNCNT - count of data sets
   !     DSN    - array of data-set numbers containing attributes
   !     OPTY   - array of operators specified by user for y-axis attr. combinations
   !     OPTX   - array of operators specified by user for x-axis attr. combinations
   !     ROWARR - array containing no. of input screen row on which user
   !              entered attributes for each curve
   !     NVAR   - number of attributes (2 per curve)
   !     NCRV   - number of curves defined by user
   !     INIT   - flag signaling problems encountered; used in screen
   !              drawing--> if INIT passed in as 0, no prob.s encountered
   !              so far, screen must be cleared before writing out any
   !              error messages in this routine; if INIT passed in as -1,
   !              prob.s already encountered so don't clear screen if write
   !              out error messages (add error msg.s to previous ones)
   !     SANAM  - array of all valid attribute names entered by user
   !     YX     - array of values to plot
   !     BUFPOS - array of positions in YX buffer for start/end of data
   !     WHICH  - ?????
   !     WCHVAR - ?????

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i13 = 13
   blnk = " "

   !     use CURRVR to store order no. of 1st var. in all pairs spec'd. by user
   currvr = 1
   !     use VAR1 to store order no. of 1st var. in good pairs of variables
   var1 = 1
   igdcrv = 0
   ipos = 1
   ivar = 0

   DO icrv = 1, Ncrv
      !       fill temporary buffer w/ attribute values for curve ICRV
      CALL filtmp(Messfl, Sclu, Wdmsfl, Dsncnt, Dsn, Rowarr(icrv), Nvar, Sanam, Saind, Satyp, &
            & Salen, currvr, Init, tempyx, totvls, errflg)

      IF (errflg == 0) THEN
         !         increment number of good curves
         igdcrv = igdcrv + 1
         !         write out variable names to TMPNAM
         CALL chrchr(i13, Sanam(1, currvr), tmpnam(1, var1))
         CALL chrchr(i13, Sanam(1, currvr + 1), tmpnam(1, var1 + 1))

         !         set y-axis parameters
         ivar = ivar + 1
         Wchvr(1, icrv) = ivar
         Which(ivar) = 1
         Bufpos(1, ivar) = ipos
         Bufpos(2, ivar) = ipos + totvls - 1
         !         set y-axis plotting values
         option = Opty(Rowarr(icrv))
         CALL movtmp(option, tempyx(1, 1), totvls, Dsncnt, ipos, Yx)

         !         set x-axis parameters
         ivar = ivar + 1
         Wchvr(2, icrv) = ivar
         Which(ivar) = 4
         Bufpos(1, ivar) = ipos
         Bufpos(2, ivar) = ipos + totvls - 1
         !         set x-axis plotting values
         option = Optx(Rowarr(icrv))
         CALL movtmp(option, tempyx(1, 2), totvls, Dsncnt, ipos, Yx)
         !         increment var1 to equal order no of 1st variable in next pair
         var1 = var1 + 2
      END IF
      currvr = currvr + 2
   END DO

   !     get length of SANAM to be blanked out before SANAM is rewritten
   length = Nvar * 13

   !     reset NCRV and NVAR based on no. of curves that can be plotted
   Ncrv = igdcrv
   Nvar = igdcrv * 2

   !     copy TMPNAM to SANAM; TMPNAM holds only var. names of good curves
   CALL zipc(length, blnk, Sanam)
   DO i = 1, Nvar
      CALL chrchr(i13, tmpnam(1, i), Sanam(1, i))
   END DO

END SUBROUTINE wdpadt


SUBROUTINE filtmp(Messfl, Sclu, Wdmsfl, Dsncnt, Dsn, Crvnum, Nvar, Sanam, Saind, Satyp, Salen, &
      & Vrindx, Scinit, Tempyx, Totvls, Errflg)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(IN) :: Nvar
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   INTEGER, DIMENSION(Dsncnt) :: Dsn
   INTEGER, INTENT(IN) :: Crvnum
   CHARACTER(1), DIMENSION(13, Nvar) :: Sanam
   INTEGER, DIMENSION(2, Nvar) :: Saind
   INTEGER, DIMENSION(2, Nvar) :: Satyp
   INTEGER, DIMENSION(2, Nvar) :: Salen
   INTEGER, INTENT(IN) :: Vrindx
   INTEGER :: Scinit
   REAL, DIMENSION(600, 2) :: Tempyx
   INTEGER, INTENT(INOUT) :: Totvls
   INTEGER, INTENT(OUT) :: Errflg
   !
   ! Local variable declarations
   !
   INTEGER :: atrln1, atrln2, cnum, count, dsno, errcd1, errcd2, i, i6, inum, mxline, nulvl1, &
         & nulvl2, numvar, operr1, operr2, optln1, optln2, pos, sgrp, wrtflg
   CHARACTER(1), DIMENSION(6) :: atrnm1, atrnm2, optnm1, optnm2
   REAL :: atrvl1, atrvl2, optvl1, optvl2, r0, rval
   CHARACTER(1) :: blnk
   INTEGER, DIMENSION(4) :: clen, vartyp
   CHARACTER(1), DIMENSION(24) :: cval
   REAL(KIND=REAL64) :: dval
   INTEGER, DIMENSION(2) :: ival
   INTEGER, EXTERNAL :: lenstr
   EXTERNAL chrchr, getval, pmxtxa, pmxtxi, pmxtxm, zipc, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine fills the temporary buffer TEMPYX with the values of
   !     the attribute pair that defines curve CRVNUM.  The structure of
   !     TEMPYX is as follows:  the 1st column stores values corresponding to
   !     the 1st attribute in the pair; the first 1...DSNCNT rows are filled
   !     with the values found for the attribute on each data set; the
   !     following DSNCNT+1...(DSNCNT*2) rows are filled with the values for
   !     any optional attribute that is to be arithmetically combined with the
   !     1st attribute.  Values for the 2nd attribute in the pair, along with
   !     the values of any optional attribute to be combined with it, are
   !     stored in the 2nd column of TEMPYX following the same format.  If any
   !     data set does not have a value for one of the attributes, the row in
   !     TEMPYX corresponding to that data set is not filled.  Error messages
   !     are written if data sets were specified by the user which did not
   !     have values for one or both of the attributes in the pair or for the
   !     optional attributes to be combined with the attributes in the pair.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number of message file
   !     WDMSFL - Fortran unit number of WDM file
   !     DSNCNT - count of data sets
   !     DSN    - array of data-set numbers specified by user
   !     CRVNUM - no. of curve to which current variable belongs
   !              note:  this is the number of the row of the input screen on
   !                     which user entered the attrib.s defining the curve
   !     NVAR   - no. of variables that user has specified (includes only
   !              the var.s from the main pairs, i.e. opt. attrib.s not
   !              included in this total)
   !     SANAM  - array of all valid attribute names entered by user
   !     **Note:  For the following 3 arrays, the 1st row is used to store
   !              values pertaining to the pairs of attributes specified
   !              for each curve.  The 2nd row is used to store the values
   !              pertaining to the optional attributes which can be
   !              specified to modify the pairs. Each column corresponds
   !              to a variable number.
   !     SAIND  - array of attribute indices being plotted
   !     SATYP  - array of attribute types being plotted
   !     SALEN  - array of attribute lengths being plotted
   !     VRINDX - index of first variable (attribute) in pair which is
   !              currently being processed
   !     SCINIT - flag signaling problems encountered; used in screen
   !              drawing--> if INIT passed in as 0, no prob.s encountered
   !              so far, screen must be cleared before writing out any
   !              error messages in this routine; if INIT passed in as -1,
   !              prob.s already encountered so don't clear screen if write
   !              out error messages (add error msg.s to previous ones)
   !     TEMPYX - temporary buffer which holds attribute values in addition
   !              to the values of any attributes they are to be arithme-
   !              tically combined with
   !     TOTVLS - total no. of values put in TEMPYX; will be equal to DSNCNT
   !              unless there was no value on 1 or more data sets for one
   !              or both of the attributes in the current pair or no value
   !              for the optional attributes they were to be combined with
   !     ERRFLG - error flag
   !              0-TEMPYX loaded ok
   !             -1-all dsns specified did not have a value for one or both
   !                of the attributes in the pair; TEMPYX could not be filled
   !                for curve CRVNUM

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i6 = 6
   r0 = 0
   rval = 0
   dval = 0
   mxline = 10
   wrtflg = -1
   blnk = " "
   i = 24
   CALL zipc(i, blnk, cval)
   i = 1200
   CALL zipr(i, r0, Tempyx)

   !     get names of attributes in case there are error msg.s to be written
   CALL chrchr(i6, Sanam(1, Vrindx), atrnm1(1))
   CALL chrchr(i6, Sanam(1, Vrindx + 1), atrnm2(1))
   !     get length of names
   atrln1 = lenstr(i6, atrnm1(1))
   atrln2 = lenstr(i6, atrnm2(1))
   IF (Saind(2, Vrindx)/=0) THEN
      !       get name of optional attrib. to be combined w/ 1st attrib.
      CALL chrchr(i6, Sanam(8, Vrindx), optnm1(1))
      !       get length of name
      optln1 = lenstr(i6, optnm1(1))
   ELSE
      optln1 = 0
   END IF
   IF (Saind(2, Vrindx + 1)/=0) THEN
      !       get name of optional attrib. to be combined w/ 2nd attrib.
      CALL chrchr(i6, Sanam(8, Vrindx + 1), optnm2(1))
      !       get length of name
      optln2 = lenstr(i6, optnm2(1))
   ELSE
      optln2 = 0
   END IF

   nulvl1 = 0
   nulvl2 = 0
   count = 0
   DO dsno = 1, Dsncnt
      !       get value for 1st attrib. in pair
      CALL getval(Wdmsfl, Dsn(dsno), Saind(1, Vrindx), Satyp(1, Vrindx), Salen(1, Vrindx), atrvl1, &
            & errcd1)
      !       get value for 2nd attrib. in pair
      CALL getval(Wdmsfl, Dsn(dsno), Saind(1, Vrindx + 1), Satyp(1, Vrindx + 1), Salen(1, Vrindx + &
            1), &
            & atrvl2, errcd2)
      IF (errcd1 == 0 .AND. errcd2 == 0) THEN
         !         get values for optional attributes, if any
         IF (Saind(2, Vrindx)/=0) THEN
            !           optional attribute to be combined w/ 1st attrib. in pair
            CALL getval(Wdmsfl, Dsn(dsno), Saind(2, Vrindx), Satyp(2, Vrindx), Salen(2, Vrindx), &
                  & optvl1, operr1)
            IF (operr1/=0) operr1 = -10
         ELSE
            !           set OPERR1 to undefined value
            operr1 = -99
         END IF
         IF (Saind(2, Vrindx + 1)/=0) THEN
            !           optional attribute to be combined w/ 2nd attrib. in pair
            CALL getval(Wdmsfl, Dsn(dsno), Saind(2, Vrindx + 1), Satyp(2, Vrindx + 1), Salen(2, &
                  Vrindx + 1) &
                  & , optvl2, operr2)
            IF (operr2/=0) operr2 = -10
         ELSE
            !           set OPERR2 to undefined value
            operr2 = -99
         END IF

         IF (operr1 == -10 .OR. operr2 == -10) THEN
            !           1 or both optional attr. values do not exist for this data set
            nulvl2 = nulvl2 + 1
         ELSE
            count = count + 1
            Tempyx(count, 1) = atrvl1
            Tempyx(count, 2) = atrvl2
            IF (operr1 == 0 .AND. operr2 == 0) THEN
               !             both var.s in pair have valid optional attrib. values
               Tempyx(Dsncnt + count, 1) = optvl1
               Tempyx(Dsncnt + count, 2) = optvl2
            ELSE IF (operr1 == 0) THEN
               !             only 1st var. has a valid opt. attrib. to be combined with
               Tempyx(Dsncnt + count, 1) = optvl1
            ELSE IF (operr2 == 0) THEN
               !             only 2nd var. has a valid opt. attrib. to be combined with
               Tempyx(Dsncnt + count, 2) = optvl2
            END IF
         END IF

      ELSE
         !         1 or both attrib. values do not exist for this data set
         nulvl1 = nulvl1 + 1
      END IF
   END DO

   Totvls = Dsncnt - (nulvl1 + nulvl2)

   IF (Totvls == 0) THEN
      !       no values to plot
      IF (nulvl1 == Dsncnt) THEN
         !         y-axis and/or x-axis attribute not on data sets specified
         cnum = 2
         clen(1) = atrln1
         clen(2) = atrln2
         CALL chrchr(atrln1, atrnm1, cval)
         CALL chrchr(atrln2, atrnm2, cval(atrln1 + 1))
         sgrp = 31
         CALL pmxtxa(Messfl, Sclu, sgrp, mxline, Scinit, wrtflg, cnum, clen, cval)
         Scinit = -1
         !         let user know which curve won't be plotted
         inum = 1
         sgrp = 39
         CALL pmxtxi(Messfl, Sclu, sgrp, mxline, Scinit, wrtflg, inum, [Crvnum])
      ELSE IF (nulvl2 == Dsncnt) THEN
         !         y-axis and/or x-axis optional attrib. not on data sets specified
         IF (optln1 > 0 .AND. optln2 > 0) THEN
            !           both y-axis and x-axis optional attrib.s were specified
            cnum = 2
            clen(1) = optln1
            clen(2) = optln2
            CALL chrchr(optln1, optnm1, cval)
            CALL chrchr(optln2, optnm2, cval(optln1 + 1))
            sgrp = 31
         ELSE IF (optln1 > 0) THEN
            !           only y-axis optional attrib. specified
            cnum = 1
            clen(1) = optln1
            CALL chrchr(optln1, optnm1, cval)
            sgrp = 32
         ELSE IF (optln2 > 0) THEN
            !           only x-axis optional attrib. specified
            cnum = 1
            clen(1) = optln2
            CALL chrchr(optln2, optnm2, cval)
            sgrp = 32
         END IF
         CALL pmxtxa(Messfl, Sclu, sgrp, mxline, Scinit, wrtflg, cnum, clen, cval)
         Scinit = -1
         !         let user know which curve won't be plotted
         inum = 1
         sgrp = 39
         CALL pmxtxi(Messfl, Sclu, sgrp, mxline, Scinit, wrtflg, inum, [Crvnum])
      ELSE
         !         no valid combo.s of 1 or both attr.s w/ opt. attr.s can be plotted
         !         due to non-existent values of each attribute on data sets specified
         IF (optln1 > 0 .AND. optln2 > 0) THEN
            !           both attrib.s in pair had optional attrib. specified
            cnum = 4
            clen(1) = atrln1
            clen(2) = optln1
            clen(3) = atrln2
            clen(4) = optln2
            CALL chrchr(atrln1, atrnm1(1), cval(1))
            pos = atrln1 + 1
            CALL chrchr(optln1, optnm1(1), cval(pos))
            pos = pos + optln1
            CALL chrchr(atrln2, atrnm2(1), cval(pos))
            pos = pos + atrln2
            CALL chrchr(optln2, optnm2(2), cval(pos))
            sgrp = 35
         ELSE IF (optln1 > 0) THEN
            !           only 1st (y-axis) attrib. had optional attrib. specified
            cnum = 2
            clen(1) = atrln1
            clen(2) = optln1
            CALL chrchr(atrln1, atrnm1, cval)
            CALL chrchr(optln1, optnm1, cval(atrln1 + 1))
            sgrp = 36
         ELSE IF (optln2 > 0) THEN
            !           only 2nd (x-axis) attrib. had optional attrib. specified
            cnum = 2
            clen(1) = atrln2
            clen(2) = optln2
            CALL chrchr(atrln2, atrnm2, cval)
            CALL chrchr(optln2, optnm2, cval(atrln2 + 1))
            sgrp = 36
         END IF
         CALL pmxtxa(Messfl, Sclu, sgrp, mxline, Scinit, wrtflg, cnum, clen, cval)
         Scinit = -1
         !         let user know which curve won't be plotted
         inum = 1
         sgrp = 39
         CALL pmxtxi(Messfl, Sclu, sgrp, mxline, Scinit, wrtflg, inum, [Crvnum])
      END IF
      Errflg = -1
   ELSE
      !       have points to plot
      !       define PMXTXM variables for next possible screen
      numvar = 4
      vartyp(1) = 4
      vartyp(2) = 4
      vartyp(3) = 1
      vartyp(4) = 1
      ival(2) = Crvnum
      sgrp = 37
      IF (nulvl1 > 0) THEN
         !         some pt.s can't be plotted due to missing attrib. values
         ival(1) = nulvl1
         clen(1) = atrln1
         clen(2) = atrln2
         CALL chrchr(atrln1, atrnm1(1), cval(1))
         CALL chrchr(atrln2, atrnm2(1), cval(atrln1 + 1))
         CALL pmxtxm(Messfl, Sclu, sgrp, mxline, Scinit, numvar, vartyp, wrtflg, ival, rval, dval, &
               & clen, cval)
         Scinit = -1
      END IF

      IF (nulvl2 > 0) THEN
         !         some pt.s can't be plotted due to missing opt. attrib. values
         ival(1) = nulvl2
         IF (optln1 > 0 .AND. optln2 > 0) THEN
            !           both attrib.s in pair had optional attrib. specified
            clen(1) = optln1
            clen(2) = optln2
            CALL chrchr(optln1, optnm1(1), cval(1))
            CALL chrchr(optln2, optnm2(1), cval(optln1 + 1))
            sgrp = 37
         ELSE IF (optln1 > 0) THEN
            !           only 1st (y-axis) attrib. had optional attrib. specified
            numvar = 3
            vartyp(1) = 4
            vartyp(2) = 1
            vartyp(3) = 1
            clen(1) = optln1
            CALL chrchr(optln1, optnm1, cval)
            sgrp = 38
         ELSE IF (optln2 > 0) THEN
            !           only 2nd (x-axis) attrib. had optional attrib. specified
            numvar = 3
            vartyp(1) = 4
            vartyp(2) = 1
            vartyp(3) = 1
            clen(1) = optln2
            CALL chrchr(optln2, optnm2, cval)
            sgrp = 38
         END IF
         CALL pmxtxm(Messfl, Sclu, sgrp, mxline, Scinit, numvar, vartyp, wrtflg, ival, rval, dval, &
               & clen, cval)
         Scinit = -1
      END IF

      Errflg = 0
   END IF

END SUBROUTINE filtmp


SUBROUTINE getval(Wdmsfl, Datset, Atrind, Atrtyp, Atrlen, Val, Errcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Datset
   INTEGER :: Atrind
   INTEGER, INTENT(IN) :: Atrtyp
   INTEGER :: Atrlen
   REAL, INTENT(OUT) :: Val
   INTEGER, INTENT(INOUT) :: Errcod
   !
   ! Local variable declarations
   !
   INTEGER :: ival
   REAL :: rval
   EXTERNAL wdbsgi, wdbsgr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This function returns the attribute value corresponding to the
   !     attribute index passed in for data set DATSET.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - Fortran unit number of WDM file
   !     DATSET - data-set number
   !     ATRIND - attribute index number
   !     ATRTYP - attribute type
   !     ATRLEN - attribute length
   !     VAL    - attribute value
   !     ERRCOD - return code; value assigned w/in external routines WDBSGI or WDBSGR
   !              0 - all ok
   !             <0 - no attribute value for dsn DATSET

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   Errcod = 0

   IF (Atrtyp == 1) THEN
      !       get integer value
      CALL wdbsgi(Wdmsfl, Datset, Atrind, Atrlen, ival, Errcod)
      IF (Errcod == 0) Val = ival
   ELSE IF (Atrtyp == 2) THEN
      !       get real value
      CALL wdbsgr(Wdmsfl, Datset, Atrind, Atrlen, rval, Errcod)
      IF (Errcod == 0) Val = rval
   END IF

END SUBROUTINE getval


SUBROUTINE wdpini(Wdmsfl, Lnvar, Dsn, Sanam, Ptype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'PBFMAX.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lnvar
   INTEGER :: Wdmsfl
   INTEGER, DIMENSION(Lnvar) :: Dsn
   CHARACTER(1), DIMENSION(13, Lnvar) :: Sanam
   INTEGER, INTENT(IN) :: Ptype
   !
   ! Local variable declarations
   !
   INTEGER :: adsnln, anext, baspos, i, i0, i1, i13, i20, i4, i80, iflg1, iflg2, iflg3, iv, ivar, &
         & j, k, len, loc, ncrv, numaux, nvar, olen, rest, stlen, typind, typlen, typret, &
         & xdsnln, xnamln, xnext, xtype, ydsnln, ynamln, ynext
   REAL :: alen, amax, amin, large, lmax, lmin, rmax, rmin, small, xmax, xmin
   CHARACTER(1) :: blnk, comma
   INTEGER, DIMENSION(2, TSMAX) :: bufpos
   INTEGER, DIMENSION(4) :: bvalfg, tics
   CHARACTER(20), DIMENSION(2), SAVE :: clab
   INTEGER, DIMENSION(TSMAX) :: color, ctype, lntyp, pattrn, symbl, transf, which
   CHARACTER(1), DIMENSION(20, TSMAX) :: lbc, lbv
   INTEGER, EXTERNAL :: lenstr
   REAL, DIMENSION(4) :: plmn, plmx
   CHARACTER(1), DIMENSION(240) :: titl
   CHARACTER(1), DIMENSION(4) :: tstyp
   INTEGER, DIMENSION(3, TSMAX) :: wchvr
   CHARACTER(1), DIMENSION(80) :: xlabl, yalabl, ylabl, yxlabl
   REAL, DIMENSION(TSMAX) :: ymax, ymin
   INTEGER, DIMENSION(2) :: ytype
   REAL, DIMENSION(BUFMAX) :: yx
   EXTERNAL chrchr, cvarar, ggatxb, ggatyl, ggatyr, ggbvfg, ggcolr, ggctyp, ggdatx, gglnty, &
         & ggncrv, ggpatn, ggsymb, ggtran, ggvwch, ggwcxy, gpcurv, gplabl, gplbxb, gpscle, gpvar, &
         & gpwcxs, intchr, scalit, wdbsgc, zipc, zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Set plotting parameters to default values based on plot type.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - Fortran unit number of user's WDM file
   !     LNVAR  - for time-series plot or x-y plot of data sets, LNVAR
   !              is the number of data sets; for an attribute x-y plot,
   !              LNVAR is the number of variables (attributes).
   !     DSN    - array of data-set numbers
   !     SANAM  - array of attribute names being plotted
   !     PTYPE  - type of plot
   !              1 - time-series plot of one or more data sets
   !              2 - x-y plot of pairs of time-series data sets
   !              3 - column plot of pairs of columns in table data sets
   !              4 - attribute plot of pairs of attributes of many data sets

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA clab/"Data set            ", "Data sets           "/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i4 = 4
   i13 = 13
   i20 = 20
   i80 = 80
   len = 5
   small = -1.0E10
   large = 1.0E10
   comma = ","
   typind = 1
   typlen = 4
   !     get number of curves and variables
   CALL ggncrv(ncrv, nvar)

   !     initialize plot text
   blnk = " "
   i = 360
   CALL zipc(i, blnk, lbc)
   CALL zipc(i, blnk, lbv)
   i = 240
   CALL zipc(i, blnk, titl)
   CALL zipc(i80, blnk, ylabl)
   CALL zipc(i80, blnk, yxlabl)
   CALL zipc(i80, blnk, yalabl)
   CALL zipc(i80, blnk, xlabl)

   i = 4
   CALL zipr(i, small, plmx)
   CALL zipr(i, large, plmn)

   !     get current values
   CALL ggatxb(xtype)
   CALL ggatyl(ytype(1))
   CALL ggatyr(ytype(2))
   CALL ggbvfg(bvalfg)
   i = 1
   CALL ggctyp(i, ncrv, ctype)
   CALL ggvwch(i, nvar, which)
   CALL ggtran(i, nvar, transf)
   DO i = 1, ncrv
      CALL gglnty(i, lntyp(i))
      CALL ggsymb(i, symbl(i))
      CALL ggpatn(i, pattrn(i))
      CALL ggcolr(i, color(i))
   END DO

   IF (Ptype == 1) THEN
      !       time-series plot
      CALL zipi(ncrv, i0, symbl)
      xtype = 0
   ELSE
      !       X-Y plot
      CALL zipi(ncrv, i0, lntyp)
      !         set to valid value
      IF (xtype < 0) xtype = 1
   END IF
   !       set to valid value
   IF (ytype(1) < 0) ytype(1) = 1
   !       set to default value (no right axis)
   IF (ytype(2) < 0 .OR. ncrv == 1) ytype(2) = 0

   !     init data ranges: left, right, aux, and x
   lmin = 1.0E30
   lmax = -1.0E30
   rmin = 1.0E30
   rmax = -1.0E30
   amin = 1.0E30
   amax = -1.0E30
   xmin = 1.0E30
   xmax = -1.0E30
   iflg1 = 0
   iflg2 = 0
   iflg3 = 0
   i = BUFMAX
   CALL ggdatx(i, bufpos, yx)

   DO i = 1, ncrv
      IF (Ptype == 1) THEN
         !         time-series plot, use lines
         !           set to valid value (default to left y-axis)
         IF (which(i) == 0) which(i) = 1
         !           initialized value, set for varying line types
         IF (lntyp(i) == 1) lntyp(i) = i
         !         which axis for each variable
         wchvr(1, i) = i
         !         put data set number in curve label
         CALL cvarar(i20, clab(1), i20, lbc(1, i))
         CALL intchr(Dsn(i), len, i1, olen, lbc(10, i))
         !         put data set number in variable label
         CALL cvarar(i20, clab(1), i20, lbv(1, i))
         CALL intchr(Dsn(i), len, i1, olen, lbv(10, i))
         !           currently set for x-y plot, set to default for time series
         IF (ctype(i) >= 6) ctype(i) = 1
         ymin(i) = 1.0E30
         ymax(i) = -1.0E30
         !         write (99,*) 'B4 10 loop, BUFPOS',BUFPOS(1,I),BUFPOS(2,I)
         DO j = bufpos(1, i), bufpos(2, i)
            !             new max value for this variable
            IF (yx(j) > ymax(i)) ymax(i) = yx(j)
            !             new min value
            IF (yx(j) < ymin(i)) ymin(i) = yx(j)
         END DO
         IF (which(i) == 1) THEN
            !           left axis
            IF (ymax(i) > lmax) lmax = ymax(i)
            IF (ymin(i) < lmin) lmin = ymin(i)
            iflg1 = 1
         ELSE IF (which(i) == 2) THEN
            !           right axis
            IF (ymax(i) > rmax) rmax = ymax(i)
            IF (ymin(i) < rmin) rmin = ymin(i)
            iflg2 = 1
         ELSE IF (which(i) == 3) THEN
            !           aux axis
            IF (ymax(i) > amax) amax = ymax(i)
            IF (ymin(i) < amin) amin = ymin(i)
            iflg3 = 1
         END IF

         !         define axes labels
         IF (which(i) == 1 .OR. which(i) == 2) THEN
            !           left y- or right y-axis variable, get TSTYPE
            CALL wdbsgc(Wdmsfl, Dsn(i), typind, typlen, tstyp, typret)
            IF (which(i) == 1 .AND. typret == 0) THEN
               !             put TSTYPE in left y-axis label
               IF (lenstr(i80, ylabl) == 0) THEN
                  loc = 1
               ELSE
                  loc = lenstr(i80, ylabl) + 1
                  ylabl(loc) = comma
                  loc = loc + 2
               END IF
               CALL chrchr(i4, tstyp, ylabl(loc))
            END IF
            IF (which(i) == 2 .AND. typret == 0) THEN
               !             put TSTYPE in right y-axis label
               IF (lenstr(i80, yxlabl) == 0) THEN
                  loc = 1
               ELSE
                  loc = lenstr(i80, yxlabl) + 1
                  yxlabl(loc) = comma
                  loc = loc + 2
               END IF
               CALL chrchr(i4, tstyp, yxlabl(loc))
            END IF
         ELSE IF (which(i) == 3) THEN
            !           put dsn in aux axis label
            IF (lenstr(i80, yalabl) == 0) THEN
               !             1st curve, put 'Data set(s)' in label, add dsns
               !             determine if there's >1 aux axis curve
               numaux = 0
               DO k = 1, ncrv
                  IF (which(k) == 3) numaux = numaux + 1
               END DO
               IF (numaux > 1) THEN
                  CALL cvarar(i20, clab(2), i80, yalabl)
                  baspos = 11
               ELSE
                  CALL cvarar(i20, clab(1), i80, yalabl)
                  baspos = 10
               END IF
               CALL intchr(Dsn(i), len, i1, adsnln, yalabl(baspos))
               !             set ANEXT to next available character in YALABL
               anext = baspos + adsnln
            ELSE
               yalabl(anext) = comma
               CALL intchr(Dsn(i), len, i1, adsnln, yalabl(anext + 2))
               anext = (anext + 2) + adsnln
            END IF
         END IF
      ELSE
         !         X-Y plot, use symbols
         IF (ncrv > 1) THEN
            !           more than 1 curve, vary symbol:  . + * O X ? ?
            symbl(i) = i
         ELSE
            !           one curve, use a symbol you can see: O
            symbl(i) = 4
         END IF
         !           currently set for time series, set to standard X-Y
         IF (ctype(i) < 6) ctype(i) = 6
         ivar = 2 * (i - 1) + 1
         !         define curve label
         IF (Ptype == 2) THEN
            !           put pair of data set numbers in label
            CALL cvarar(i20, clab(2), i20, lbc(1, i))
            CALL intchr(Dsn(ivar), len, i1, olen, lbc(11, i))
            CALL intchr(Dsn(ivar + 1), len, i1, olen, lbc(12 + olen, i))
            !           put first data set number in variable label
            CALL cvarar(i20, clab(1), i20, lbv(1, ivar))
            CALL intchr(Dsn(i), len, i1, olen, lbv(10, ivar))
            !           put second data set number in variable label
            CALL cvarar(i20, clab(1), i20, lbv(1, ivar + 1))
            CALL intchr(Dsn(ivar + 1), len, i1, olen, lbv(10, ivar + 1))
            !           put data-set numbers in axes labels
            IF (i == 1) THEN
               !             1st curve, put 'Data set(s)' in label, add dsns
               IF (ncrv > 1) THEN
                  CALL cvarar(i20, clab(2), i80, ylabl)
                  CALL cvarar(i20, clab(2), i80, xlabl)
                  baspos = 11
               ELSE
                  CALL cvarar(i20, clab(1), i80, ylabl)
                  CALL cvarar(i20, clab(1), i80, xlabl)
                  baspos = 10
               END IF
               CALL intchr(Dsn(ivar), len, i1, ydsnln, ylabl(baspos))
               !             set YNEXT to next available character in YLABL
               ynext = baspos + ydsnln
               CALL intchr(Dsn(ivar + 1), len, i1, xdsnln, xlabl(baspos))
               !             set XNEXT to next available character in XLABL
               xnext = baspos + xdsnln
            ELSE
               ylabl(ynext) = comma
               CALL intchr(Dsn(ivar), len, i1, ydsnln, ylabl(ynext + 2))
               ynext = (ynext + 2) + ydsnln
               xlabl(xnext) = comma
               CALL intchr(Dsn(ivar + 1), len, i1, xdsnln, xlabl(xnext + 2))
               xnext = (xnext + 2) + xdsnln
            END IF
         ELSE IF (Ptype == 4) THEN
            !           put attribute names in label
            stlen = lenstr(i13, Sanam(1, ivar))
            CALL chrchr(stlen, Sanam(1, ivar), lbc(1, i))
            rest = 20 - stlen
            IF (rest > 14) rest = 14
            CALL chrchr(rest - 1, Sanam(1, ivar + 1), lbc(stlen + 2, i))
            !           put first attribute name in variable label
            CALL chrchr(i13, Sanam(1, ivar), lbv(1, ivar))
            !           put second attribute name in variable label
            CALL chrchr(i13, Sanam(1, ivar + 1), lbv(1, ivar + 1))
            !           put attribute names in axes labels
            IF (i == 1) THEN
               !             1st curve, don't need to precede name with comma
               ynamln = lenstr(i13, Sanam(1, ivar))
               CALL chrchr(ynamln, Sanam(1, ivar), ylabl)
               xnamln = lenstr(i13, Sanam(1, ivar + 1))
               CALL chrchr(xnamln, Sanam(1, ivar + 1), xlabl)
            ELSE
               ylabl(ynamln + 1) = comma
               CALL chrchr(i13, Sanam(1, ivar), ylabl(ynamln + 3))
               !             redefine YNAMLN so know where to write next attr. name
               ynamln = lenstr(i80, ylabl)
               xlabl(xnamln + 1) = comma
               CALL chrchr(i13, Sanam(1, ivar + 1), xlabl(xnamln + 3))
               !             redefine XNAMLN so know where to write next attr. name
               xnamln = lenstr(i80, xlabl)
            END IF
         END IF

         IF (Ptype == 4) THEN
            !           get values from common set in WDATRB
            CALL ggwcxy(i, wchvr(1, i), wchvr(2, i))
         ELSE
            !           set values
            which(ivar) = 1
            which(ivar + 1) = 4
            wchvr(1, i) = ivar
            wchvr(2, i) = ivar + 1
         END IF
         ymin(ivar) = 1.0E30
         ymax(ivar) = -1.0E30
         !         write (99,*) 'B4 20 loop, BUFPOS',BUFPOS(1,I),BUFPOS(2,I)
         iv = wchvr(1, i)
         DO j = bufpos(1, iv), bufpos(2, iv)
            !             write (99,*) 'new Y max',YX(J),' at index',J
            IF (yx(j) > ymax(ivar)) ymax(ivar) = yx(j)
            !             write (99,*) 'new Y min',YX(J),' at index',J
            IF (yx(j) < ymin(ivar)) ymin(ivar) = yx(j)
         END DO
         IF (ymax(ivar) > lmax) lmax = ymax(ivar)
         IF (ymin(ivar) < lmin) lmin = ymin(ivar)
         !         set flag to determine default scale for y-axis
         iflg1 = 1
         ivar = ivar + 1
         ymin(ivar) = 1.0E30
         ymax(ivar) = -1.0E30
         !         write (99,*) 'B4 30 loop, BUFPOS',BUFPOS(1,IV),BUFPOS(2,IV)
         iv = wchvr(2, i)
         DO j = bufpos(1, iv), bufpos(2, iv)
            !             write (99,*) 'new X max',YX(J),' at index',J
            IF (yx(j) > ymax(ivar)) ymax(ivar) = yx(j)
            !             write (99,*) 'new X min',YX(J),' at index',J
            IF (yx(j) < ymin(ivar)) ymin(ivar) = yx(j)
         END DO
         IF (ymax(ivar) > xmax) xmax = ymax(ivar)
         IF (ymin(ivar) < xmin) xmin = ymin(ivar)
      END IF
   END DO

   !     generate axis scaling
   IF (iflg1 == 1) THEN
      !       left y-axis being used
      CALL scalit(ytype(1), lmin, lmax, plmn(1), plmx(1))
      !         too small a difference
      IF (plmx(1) - plmn(1) < 1.0E-15) plmx(1) = plmx(1) + 1.0E-15
   END IF
   IF (iflg2 == 1) THEN
      !       right y-axis being used
      CALL scalit(ytype(2), rmin, rmax, plmn(2), plmx(2))
      !         too small a difference
      IF (plmx(2) - plmn(2) < 1.0E-15) plmx(2) = plmx(2) + 1.0E-15
   END IF
   IF (iflg3 == 1) THEN
      !       aux axis being used
      CALL scalit(i1, amin, amax, plmn(3), plmx(3))
      !         too small a difference
      IF (plmx(3) - plmn(3) < 1.0E-15) plmx(3) = plmx(3) + 1.0E-15
   END IF
   IF (Ptype > 1) THEN
      !       x-axis being used
      CALL scalit(xtype, xmin, xmax, plmn(4), plmx(4))
      !         too small a difference
      IF (plmx(4) - plmn(4) < 1.0E-15) plmx(4) = plmx(4) + 1.0E-15
   END IF

   !     get defaults that were not set
   CALL ggtran(i1, nvar, transf)
   !     put values in common block
   DO i = 1, ncrv
      CALL gpwcxs(i, wchvr(1, i), wchvr(2, i), wchvr(3, i))
   END DO
   alen = 0.0
   CALL gplabl(xtype, ytype, alen, ylabl, yxlabl, yalabl, titl)
   CALL gplbxb(xlabl)
   CALL gpvar(ymin, ymax, which, transf, lbv)
   CALL gpcurv(ctype, lntyp, symbl, color, pattrn, lbc)
   i = 10
   CALL zipi(i4, i, tics)
   tics(3) = 2
   CALL gpscle(plmn, plmx, tics, bvalfg)

END SUBROUTINE wdpini


SUBROUTINE chkatx(Messfl, Sclu, Curve, Init, Name, Indx, Type, Length)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Curve
   INTEGER :: Init
   CHARACTER(1), DIMENSION(6) :: Name
   INTEGER, INTENT(INOUT) :: Indx
   INTEGER, INTENT(INOUT) :: Type
   INTEGER :: Length
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64), SAVE :: ddum
   INTEGER, SAVE :: i6, iwrt, mxline, onum
   INTEGER :: len, sgrp
   INTEGER, EXTERNAL :: lenstr
   INTEGER, DIMENSION(2), SAVE :: otyp
   REAL, SAVE :: rdum
   EXTERNAL pmxtxm, wdbsgx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Verify, and expand if necessary, the attribute name.  Gets the
   !     index number, type, and length of the attribute.  If the name is
   !     not a valid attribute or the attribute type is not real or integer,
   !     a message is written to the screen and the index number, type, and
   !     length are set to 0.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of the message file
   !     SCLU   - cluster number in message file
   !     CURVE  - order number of the curve being processed, used in
   !              error messages
   !     INIT   - screen initialization flag, set to -1 if an error
   !              message is written
   !               1 - clear screen before message written
   !              -1 - don't clear screen, add message to existing screen
   !     NAME   - name of search attribute, requires enough characters to
   !              uniquely identify the attribute, the complete attribute
   !              name will be returned
   !     INDX   - the index number of attribute NAME
   !              returns as 0 if attribute is not valid
   !     TYPE   - type of attribute
   !              1 - integer attribute
   !              2 - real attribute
   !              0 - invalid attribute
   !     LENGTH - size of the attribute

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA onum, otyp, iwrt, mxline, rdum, ddum, i6/2, 4, 1, 1, 10, 0.0, 0.0, 6/

   !     + + + END SPECIFICATIONS + + +

   !     get full attribute name and information about attribute
   CALL wdbsgx(Messfl, Name, Indx, Type, Length)

   IF (Indx < 0) THEN
      !       input value &a for the curve &i is not know as a valid attrib
      sgrp = 40
      len = lenstr(i6, Name)
      CALL pmxtxm(Messfl, Sclu, sgrp, mxline, Init, onum, otyp, iwrt, [Curve], rdum, ddum, [len], &
            & Name)
      Init = -1
   ELSE IF (Type > 2) THEN
      !       attrib &a for curve &i cannot be plotted, must be real or integer
      sgrp = 41
      len = lenstr(i6, Name)
      CALL pmxtxm(Messfl, Sclu, sgrp, mxline, Init, onum, otyp, iwrt, [Curve], rdum, ddum, [len], &
            & Name)
      Init = -1
      Indx = 0
      Type = 0
      Length = 0
   END IF

END SUBROUTINE chkatx


SUBROUTINE movtmp(Option, Tempyx, Totvls, Dsncnt, Ipos, Yx)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Option
   REAL, INTENT(IN), DIMENSION(600) :: Tempyx
   INTEGER, INTENT(IN) :: Totvls
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(INOUT) :: Ipos
   REAL, INTENT(OUT), DIMENSION(*) :: Yx
   !
   ! Local variable declarations
   !
   REAL, SAVE :: bad, zero
   INTEGER :: n
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Move data values from the temporary buffer to the yx array.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OPTION - indicator flag for math operation
   !              0 - no math
   !              1 - add 2 attributes together
   !              2 - subtract one attribute from another
   !              3 - divide one attribute by another
   !              4 - multiply 2 attributes together
   !     TEMPYX - temporary buffer containig attribute values
   !     TOTVLS - number of values to be moved into yx array
   !     DSNCNT - number of data sets values retrieved from
   !     IPOS   - input as starting location in yx array for data
   !              output as next available location in yx array
   !     YX     - array of values to be plotted

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA zero, bad/0.00000001, -99999.0/

   !     + + + END SPECIFICATIONS + + +

   IF (Option == 0) THEN
      !       no arithmetic
      DO n = 1, Totvls
         Yx(Ipos) = Tempyx(n)
         Ipos = Ipos + 1
      END DO
   ELSE IF (Option == 1) THEN
      !       add attributes together
      DO n = 1, Totvls
         Yx(Ipos) = Tempyx(n) + Tempyx(Dsncnt + n)
         Ipos = Ipos + 1
      END DO
   ELSE IF (Option == 2) THEN
      !       subtract one attribute from another
      DO n = 1, Totvls
         Yx(Ipos) = Tempyx(n) - Tempyx(Dsncnt + n)
         Ipos = Ipos + 1
      END DO
   ELSE IF (Option == 3) THEN
      !       divide one attribute by another
      DO n = 1, Totvls
         IF (abs(Tempyx(Dsncnt + n)) > zero) THEN
            Yx(Ipos) = Tempyx(n) / Tempyx(Dsncnt + n)
         ELSE
            !           can't divide by zero
            Yx(Ipos) = bad
         END IF
         Ipos = Ipos + 1
      END DO
   ELSE IF (Option == 4) THEN
      !       multiply attributes
      DO n = 1, Totvls
         Yx(Ipos) = Tempyx(n) * Tempyx(Dsncnt + n)
         Ipos = Ipos + 1
      END DO
   END IF

END SUBROUTINE movtmp


SUBROUTINE wdpstx(Messfl, Sclu, Wdmsfl, Nvar, Dsn, Ncrv, Sdatim, Edatim, Ts, Tu, Dtran, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PWDPLT.INC'
   INCLUDE 'PBFMAX.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Nvar
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   INTEGER, DIMENSION(Nvar) :: Dsn
   INTEGER, INTENT(INOUT) :: Ncrv
   INTEGER, DIMENSION(6, *) :: Sdatim
   INTEGER, DIMENSION(6, *) :: Edatim
   INTEGER, DIMENSION(*) :: Ts
   INTEGER, DIMENSION(*) :: Tu
   INTEGER, INTENT(OUT), DIMENSION(Nvar) :: Dtran
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: again, init, iret, len, nc, nd, npts, nv, resp, retc, retc1, retc2, sgrp, totpts
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(80, MAXCRV) :: buff
   INTEGER, SAVE :: cmdid, cnum, inum, iwrt, maxl, ndsn, off, rnum, scnf
   INTEGER, DIMENSION(3, 3, MAXCRV) :: cval
   INTEGER, DIMENSION(MAXVAR) :: dsnt
   INTEGER, DIMENSION(6, 2) :: edat, sdat
   INTEGER, DIMENSION(2) :: itmp, tcode, tstep
   INTEGER, DIMENSION(14, MAXCRV) :: ival
   REAL, DIMENSION(1, 1) :: rval
   EXTERNAL copyi, dtmcmn, pmxtxi, qrescx, qresp, timdif, wdatim, zgtret, zipc, zipi, zmnsst, &
         & zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine finds the common time step and period of record for
   !     each pair of data sets to be plotted.  The user may than modify
   !     these values.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     MESSFL - Fortran unit number of the message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number of users WDM file
   !     NVAR   - number of data sets to use
   !     DSN    - buffer of data set numbers
   !              comes in with pairs of requested data sets
   !              goes out with pairs of valid data sets
   !     NCRV   - number of curves to be drawn
   !     SDATIM - array of starting dates for each curve
   !     EDATIM - array of ending dates for each curve
   !     TS     - array of time steps, in TU units, for each curve
   !     TU     - array of time units for each curve
   !     DTRAN  - array of type of transformation for each data set
   !     RETCOD - return code
   !               0 - everything is ok
   !              -1 - problem with data sets, return to data set selection
   !              -2 - problem with data sets, return to input menu

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA ndsn, iwrt, maxl, inum, rnum, cnum, scnf, blnk, cmdid, off/2, -1, 10, 14, 1, 3, 1, " ", &
         & 4, 0/

   !     + + + END SPECIFICATIONS + + +

   init = 1
   nv = 1
   nc = 0
   nd = 1
   CALL copyi(Nvar, Dsn, dsnt)
   CALL zipi(Nvar, nc, Dsn)
   Loop_1_2: DO
      !       get periods of record and time steps for curve variables
      CALL wdatim(Wdmsfl, dsnt(nv), sdat(1, 1), edat(1, 1), tstep(1), tcode(1), retc1)
      CALL wdatim(Wdmsfl, dsnt(nv + 1), sdat(1, 2), edat(1, 2), tstep(2), tcode(2), retc2)
      IF (retc1 == 0 .AND. retc2 == 0) THEN
         !         get common time period and time step
         nc = nc + 1
         CALL dtmcmn(ndsn, sdat, edat, tstep, tcode, ival(2, nc), ival(8, nc), ival(14, nc), &
               & cval(1, 1, nc), retc)
         IF (retc == 0) THEN
            !           good curve, save data set numbers & initialize transformation
            Dsn(nd) = dsnt(nv)
            Dsn(nd + 1) = dsnt(nv + 1)
            cval(2, 1, nc) = 1
            cval(3, 1, nc) = 1
            ival(1, nc) = nc
            nd = nd + 2
         ELSE
            !           problem with dates or time step for this curve
            IF (retc == -1) THEN
               !             no common time period
               sgrp = 50
            ELSE IF (retc == -2) THEN
               !             time steps and units are not compatible
               sgrp = 51
            ELSE
               !             unknown problem
               sgrp = 52
            END IF
            CALL pmxtxi(Messfl, Sclu, sgrp, maxl, init, iwrt, ndsn, dsnt(nv))
            CALL zmnsst
            init = 0
            nc = nc - 1
         END IF
      ELSE
         !         problem retrieving dates and/or time steps
         IF (retc1 == -6 .OR. retc2 == -6) THEN
            !           no data in one of the data sets
            sgrp = 53
         ELSE IF (retc1 == -82 .OR. retc2 == -82) THEN
            !           at least one of the date sets is not a time series data set
            sgrp = 54
         ELSE
            !           unknown problem
            sgrp = 52
         END IF
         CALL pmxtxi(Messfl, Sclu, sgrp, maxl, init, iwrt, ndsn, dsnt(nv))
         CALL zmnsst
         init = 0
      END IF
      !       next pair of data sets
      nv = nv + 2
      IF (nv >= Nvar) THEN
         Ncrv = nc

         Retcod = 0
         IF (init == 0) THEN
            !       problem with at least one curve
            IF (nc == 0) THEN
               !         no valid curves, return to: 1-dsn menu, 2-input
               sgrp = 48
               resp = 1
            ELSE
               !         at least one curve: 1-dsn menu, 2-input, 3-continue
               sgrp = 49
               resp = 3
            END IF
            CALL qresp(Messfl, Sclu, sgrp, resp)
            IF (resp < 3) Retcod = -resp
         END IF

         IF (Retcod == 0) THEN
            !       at least one valid curve
            !         previous is ambiguous, turn it off
            IF (init == 0) CALL zstcma(cmdid, off)
            len = 80 * Ncrv
            CALL zipc(len, blnk, buff)
            Loop_2_1: DO
               !         get dates, time step, and transformation
               again = 0
               sgrp = 59
               CALL qrescx(Messfl, Sclu, sgrp, inum, rnum, cnum, Ncrv, scnf, ival, rval, cval, &
                     & buff)
               CALL zgtret(iret)
               IF (iret == 1) THEN
                  !           accepted, get values
                  totpts = 0
                  nv = 1
                  DO nc = 1, Ncrv
                     !             get period of record and time step for each curve
                     len = 6
                     CALL copyi(len, ival(2, nc), Sdatim(1, nc))
                     CALL copyi(len, ival(8, nc), Edatim(1, nc))
                     Ts(nc) = ival(14, nc)
                     Tu(nc) = cval(1, 1, nc)
                     !             transformation for each time series
                     Dtran(nv) = cval(2, 1, nc) - 1
                     Dtran(nv + 1) = cval(3, 1, nc) - 1
                     !             number of points for each time series
                     nv = nv + 2
                     CALL timdif(Sdatim(1, nc), Edatim(1, nc), Tu(nc), Ts(nc), npts)
                     totpts = totpts + 2 * npts
                  END DO
                  IF (totpts > BUFMAX) THEN
                     !             Too many data points to plot, current is &, max is &.
                     init = 1
                     len = 2
                     itmp(1) = totpts
                     itmp(2) = BUFMAX
                     IF (Ncrv == 1) THEN
                        !               shorten the time step
                        sgrp = 55
                     ELSE
                        !               shorten the time step and/or reduce number of curves
                        sgrp = 56
                     END IF
                     CALL pmxtxi(Messfl, Sclu, sgrp, maxl, init, iwrt, len, itmp)
                     CALL zmnsst
                     !             return to: 1-select dsn, 2-input, 3-change time
                     sgrp = 57
                     resp = 3
                     CALL qresp(Messfl, Sclu, sgrp, iret)
                     IF (iret == 3) THEN
                        !               change the time period and/or time step
                        again = 1
                     ELSE
                        !               abandon these curves
                        Retcod = -iret
                     END IF
                  END IF
               ELSE
                  !           assume Previous, back to data set specification screen
                  Retcod = -1
               END IF
               IF (again/=1) EXIT Loop_2_1
            END DO Loop_2_1
         END IF

         !       user chose to return to dsn specification screen or input screen
         !       reset number of curves back to zero
         IF (Retcod/=0) Ncrv = 0
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE wdpstx


SUBROUTINE wdpstm(Messfl, Sclu, Wdmsfl, Nvar, Dsn, Ncrv, Sdatim, Edatim, Ts, Tu, Dtran, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PWDPLT.INC'
   INCLUDE 'PBFMAX.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Nvar
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   INTEGER, DIMENSION(Nvar) :: Dsn
   INTEGER, INTENT(INOUT) :: Ncrv
   INTEGER, DIMENSION(6) :: Sdatim
   INTEGER, DIMENSION(6) :: Edatim
   INTEGER, DIMENSION(Nvar) :: Ts
   INTEGER, INTENT(OUT), DIMENSION(Nvar) :: Tu
   INTEGER, INTENT(OUT), DIMENSION(Nvar) :: Dtran
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: again, init, iret, len, nc, npts, nv, resp, retc, sgrp, totpts
   INTEGER, SAVE :: cmdid, iwrt, maxl, off
   INTEGER, DIMENSION(2, MAXCRV) :: cval
   INTEGER, DIMENSION(MAXVAR) :: dsnt
   INTEGER, DIMENSION(6, MAXCRV) :: edat, sdat
   INTEGER, DIMENSION(MAXCRV) :: itmp
   INTEGER, DIMENSION(1) :: itmp1
   INTEGER, DIMENSION(20) :: ival
   EXTERNAL copyi, datcmn, pmxtxi, q1edit, q1init, qgetco, qgeti, qresp, qsetco, qseti, timdif, &
         & wdatim, zipi, zmnsst, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine finds the common period of record for each data set
   !     to be plotted on a time series plot and the time step for each of
   !     the time series.  The user may than modify these values.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     MESSFL - Fortran unit number of the message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number of users WDM file
   !     NVAR   - number of data sets to use
   !     DSN    - buffer of data set numbers
   !              comes in with requested data sets
   !              goes out with valid data sets
   !     NCRV   - number of curves to be drawn
   !     SDATIM - starting date for the curves
   !     EDATIM - ending date for the curves
   !     TS     - array of time steps, in TU units, for each curve
   !     TU     - array of time units for each curve
   !     DTRAN  - array of type of transformation for each data set
   !     RETCOD - return code
   !               0 - everything is ok
   !              -1 - problem with data sets, return to data set selection
   !              -2 - problem with data sets, return to input menu

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA iwrt, maxl, cmdid, off/ -1, 10, 4, 0/

   !     + + + END SPECIFICATIONS + + +

   init = 1
   nc = 0
   CALL copyi(Nvar, Dsn, dsnt)
   CALL zipi(Nvar, nc, Dsn)
   DO nv = 1, Nvar
      !       get period of record and time step for curve
      nc = nc + 1
      CALL wdatim(Wdmsfl, dsnt(nv), sdat(1, nc), edat(1, nc), ival(nc + 12), cval(1, nc), retc)
      IF (retc == 0) THEN
         !         good curve, save dsn and initialize transformation
         Dsn(nc) = dsnt(nv)
         cval(2, nc) = 1
      ELSE
         !         problem with date or time step for this time series
         IF (retc == -6) THEN
            !           no data in the data set
            sgrp = 60
         ELSE IF (retc == -82) THEN
            !           the date set is not a time series data set
            sgrp = 61
         ELSE
            !           unknown problem
            sgrp = 62
         END IF
         len = 1
         CALL pmxtxi(Messfl, Sclu, sgrp, maxl, init, iwrt, len, dsnt(nv))
         CALL zmnsst
         init = 0
         nc = nc - 1
      END IF
   END DO

   Ncrv = nc
   IF (Ncrv > 1) THEN
      !       at least one curve to plot, get common period
      CALL datcmn(Ncrv, sdat, edat, ival(1), ival(7), retc)
      IF (retc/=0) THEN
         !         no common period for the NC curves
         sgrp = 63
         len = 1
         itmp1(1) = Ncrv
         CALL pmxtxi(Messfl, Sclu, sgrp, maxl, init, iwrt, len, itmp1)
         CALL zmnsst
         init = 0
         Ncrv = 0
      END IF
   ELSE IF (Ncrv == 1) THEN
      !       only one curve, set period of record
      len = 6
      CALL copyi(len, sdat, ival(1))
      CALL copyi(len, edat, ival(7))
   END IF

   Retcod = 0
   IF (init == 0) THEN
      !       some problem with at least one data set
      IF (Ncrv == 0) THEN
         !         no valid curves, return to: 1-dsn menu, 2-input
         sgrp = 48
         resp = 1
      ELSE
         !         at least one curve: 1-dsn menu, 2-input, 3-continue
         sgrp = 49
         resp = 3
      END IF
      CALL qresp(Messfl, Sclu, sgrp, resp)
      IF (resp < 3) Retcod = -resp
   END IF

   IF (Retcod == 0) THEN
      !       at least one valid curve
      !         previous is ambiguous, turn it off
      IF (init == 0) CALL zstcma(cmdid, off)
      !         modify date, time steps, and transformations
      50 IF (Ncrv <= 6) THEN
         Loop_1_1: DO
            !           date, time steps, and tranformations on one screen
            again = 0
            sgrp = 70 + Ncrv
            CALL q1init(Messfl, Sclu, sgrp)
            !             set dates and time step
            len = 12 + Ncrv
            CALL qseti(len, ival)
            !             set time unit and transformation
            len = 2 * Ncrv
            CALL qsetco(len, cval)
            CALL q1edit(iret)
            IF (iret == 1) THEN
               !               accepted, get values
               len = 12 + Ncrv
               CALL qgeti(len, ival)
               !               time units and transformatin
               len = 2 * Ncrv
               CALL qgetco(len, cval)
            ELSE IF (iret == -1) THEN
               !               oops, try again
               again = 1
            ELSE
               !               assume previous
               Retcod = -1
            END IF
            IF (again/=1) EXIT Loop_1_1
         END DO Loop_1_1
      ELSE
         Loop_1_3: DO
            !           date on one screen, time steps and transformations on second
            again = 0
            sgrp = 70
            CALL q1init(Messfl, Sclu, sgrp)
            !               set dates
            len = 12
            CALL qseti(len, ival)
            CALL q1edit(iret)
            IF (iret == 1) THEN
               !                 accepted, get values
               len = 12
               CALL qgeti(len, ival)
            ELSE IF (iret == -1) THEN
               !                 oops, try again
               again = 1
            ELSE
               !                 assume previous
               Retcod = -1
            END IF
            IF (again/=1) THEN
               IF (Retcod == 0) THEN
                  Loop_2_2: DO
                     !               time steps and transformations
                     again = 0
                     sgrp = 70 + Ncrv
                     CALL q1init(Messfl, Sclu, sgrp)
                     !                 set time steps and transformation
                     len = Ncrv
                     CALL qseti(len, ival(13))
                     len = Ncrv * 2
                     CALL qsetco(len, cval)
                     CALL q1edit(iret)
                     IF (iret == 1) THEN
                        !                   accepted values
                        len = Ncrv
                        CALL qgeti(len, ival(13))
                        len = Ncrv * 2
                        CALL qgetco(len, cval)
                     ELSE IF (iret == -1) THEN
                        !                   oops, try again
                        again = 1
                     ELSE
                        !                   assume previous, turn off ambiguous previous
                        CALL zstcma(cmdid, off)
                        again = 2
                     END IF
                     !                 repeat time steps and transformations?
                     IF (again/=1) THEN
                        !               repeat dates and time steps and transfomations?
                        IF (again/=2) EXIT Loop_2_2
                        CYCLE Loop_1_3
                     END IF
                  END DO Loop_2_2
               END IF
               EXIT Loop_1_3
            END IF
         END DO Loop_1_3
      END IF

      IF (Retcod == 0) THEN
         !           check total number of points to be retrieved
         totpts = 0
         nv = 1
         DO nc = 1, Ncrv
            !             save time units and data transformation
            CALL timdif(ival(1), ival(7), cval(1, nc), ival(nc + 12), npts)
            totpts = totpts + npts
         END DO
         IF (totpts <= BUFMAX) THEN
            !             good set of curves, set time period, time steps, trans
            len = 6
            CALL copyi(len, ival(1), Sdatim)
            CALL copyi(len, ival(7), Edatim)
            CALL copyi(Ncrv, ival(13), Ts)
            DO nc = 1, Ncrv
               Tu(nc) = cval(1, nc)
               Dtran(nc) = cval(2, nc) - 1
            END DO
         ELSE
            !             Too many data points to plot, current is &, max is &.
            init = 1
            len = 2
            itmp(1) = totpts
            itmp(2) = BUFMAX
            IF (Ncrv == 1) THEN
               !               shorten the time step
               sgrp = 55
            ELSE
               !               shorten the time step and/or reduce number of curves
               sgrp = 56
            END IF
            CALL pmxtxi(Messfl, Sclu, sgrp, maxl, init, iwrt, len, itmp)
            CALL zmnsst
            !             return to: 1-select dsn, 2-input, 3-change time
            sgrp = 57
            resp = 3
            CALL qresp(Messfl, Sclu, sgrp, iret)
            IF (iret == 3) THEN
               !               change the time period and/or time step
               again = 1
            ELSE
               !               abandon these curves
               Retcod = -iret
            END IF
         END IF
      ELSE IF (iret == -1) THEN
         !           oops, try again
         again = 1
      ELSE
         !           assume Previous, back to data set specification screen
         Retcod = -1
      END IF
      IF (again == 1) GOTO 50
   END IF

   !       user chose to return to dsn specification screen or input screen
   !       reset number of curves back to zero
   IF (Retcod/=0) Ncrv = 0

END SUBROUTINE wdpstm
