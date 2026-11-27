!

SUBROUTINE lpwdo1(Wdmfl, Messfl, Sclu, Ot, Dsn, Logarh, Xbar, Std, Skew, Nzi, Nparm, Atrsav, Tcnt, &
      & Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Ot
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Logarh
   REAL, INTENT(IN) :: Xbar
   REAL, INTENT(IN) :: Std
   REAL, INTENT(IN) :: Skew
   INTEGER, INTENT(IN) :: Nzi
   INTEGER, INTENT(IN) :: Nparm
   CHARACTER(6), INTENT(OUT), DIMENSION(6) :: Atrsav
   INTEGER, INTENT(INOUT) :: Tcnt
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(6), DIMENSION(3), SAVE :: atname
   CHARACTER(6), DIMENSION(3, 2), SAVE :: atnamr
   INTEGER :: cntdsn, retc, sgrp
   CHARACTER(1), DIMENSION(4, 2), SAVE :: distr
   INTEGER, DIMENSION(3), SAVE :: index
   INTEGER, DIMENSION(3, 2), SAVE :: indxr
   INTEGER, SAVE :: len4
   EXTERNAL svatc1, svati2, svatr3
   !
   ! End of declarations
   !
   !     + + + PURPOSE + + +
   !     This routine stores six computed statistics as attributes on
   !     the WDM file for the Pearson and Log-Pearson Type III
   !     distributions.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of users WDM file
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number for AIDE subroutines
   !     OT     - Fortran unit number for error messages
   !     DSN    - WDM data set number for analysis
   !     LOGARH - log transformation flag, 1-yes, 2-no
   !     XBAR   - mean of annual series
   !     STD    - standard deviation of annual series
   !     SKEW   - skew coefficient of annual series
   !     NZI    - number of years of zero events
   !     NPARM  - number of non-zero years
   !     ATRSAV - character array of attribute names added to
   !              data set on users WDM file
   !     TCNT   - count of attributes added to users WDM file
   !     RETCOD - return code
   !               0 - attributes put on WDM file successfully
   !              -1 - problem adding attributes to wdm.
   !                   see file opened on unit 99 for details
   !                   (usually error.fil)

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   !kmf                  mean    st dev     skew  (log/no log) transforms
   DATA atnamr/"MEANND", "SDND  ", "SKWND ", "MEANVL", "STDDEV", "SKEWCF"/
   DATA indxr/280, 281, 282, 14, 15, 16/
   !                     zero     non zero  distrib
   DATA atname/"NUMZRO", "NONZRO", "LDIST "/
   DATA index/287, 286, 326/
   DATA distr/"L", "P", "3", " ", "L", "P", " ", " "/
   DATA len4/4/

   !     + + + END SPECIFICATIONS + + +

   Retcod = 0
   cntdsn = 1
   Tcnt = 0
   !     write mean, standard deviation, and skew to data set
   sgrp = 51
   IF (Logarh == 2) sgrp = 52
   CALL svatr3(Messfl, Sclu, sgrp, Wdmfl, Ot, cntdsn, Dsn, indxr(1, Logarh), atnamr(1, Logarh), &
         & Xbar, Std, Skew, retc)
   IF (retc == 0) THEN
      !       attributes successfully saved
      Atrsav(1) = atnamr(1, Logarh)
      Atrsav(2) = atnamr(2, Logarh)
      Atrsav(3) = atnamr(3, Logarh)
      Tcnt = Tcnt + 3
   ELSE
      !       problem with attribute(s)
      Retcod = -1
   END IF
   !     write number of zero and number of non-zero events to data set
   sgrp = 53
   CALL svati2(Messfl, Sclu, sgrp, Wdmfl, Ot, cntdsn, Dsn, index, atname, Nzi, Nparm, retc)
   IF (retc == 0) THEN
      Atrsav(Tcnt + 1) = atname(1)
      Atrsav(Tcnt + 2) = atname(2)
      Tcnt = Tcnt + 2
   ELSE
      !       problem with attribute(s)
      Retcod = -1
   END IF
   !     write distribution type to data set
   sgrp = 54
   CALL svatc1(Messfl, Sclu, sgrp, Wdmfl, Ot, cntdsn, Dsn, index(3), atname(3), distr(1, Logarh), &
         & len4, retc)
   IF (retc == 0) THEN
      Atrsav(Tcnt + 1) = atname(3)
      Tcnt = Tcnt + 1
   ELSE
      !       problem with attribute(s)
      Retcod = -1
   END IF

END SUBROUTINE lpwdo1


SUBROUTINE lpwdo2(Wdmfl, Messfl, Sclu, Ot, Dsn, Ilh, Nmdays, Nzi, Ri, Qnew, Q, Scnout, Tcnt, &
      & Atrsav)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Ot
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Ilh
   INTEGER, INTENT(IN) :: Nmdays
   INTEGER, INTENT(IN) :: Nzi
   REAL, INTENT(IN), DIMENSION(13) :: Ri
   REAL, INTENT(IN), DIMENSION(13) :: Qnew
   REAL, INTENT(IN), DIMENSION(13) :: Q
   INTEGER, INTENT(IN) :: Scnout
   INTEGER, INTENT(INOUT) :: Tcnt
   CHARACTER(6), INTENT(IN), DIMENSION(19) :: Atrsav
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk, z0
   INTEGER :: i, k, n, olen, retc, riint, salen, satyp, scluio, sgrp
   INTEGER, SAVE :: justr, l2, l3, l6
   REAL, DIMENSION(11) :: qtemp
   INTEGER, DIMENSION(11) :: saind
   CHARACTER(1), DIMENSION(6, 11) :: sanam
   CHARACTER(1), DIMENSION(3) :: sanamk
   EXTERNAL carvar, intchr, svatrm, wdbsgx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine stores values of events for pre-selected recurrence
   !     intervals as attributes on a WDM file for the Pearson and
   !     Log-Pearson Type III distribution.

   !     + + + HISTORY + + +
   !     wrk 01/12/12  number of table entries increased from 11 to 12 for
   !                   0.3333 recurrence interval.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of users WDM file
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number for AIDE subroutines
   !     OT     - Fortran unit number for error messages
   !     DSN    - WDM data set number for analysis
   !     ILH    - flag for statistic
   !              1 - n-day high flow
   !              2 - n-day low flow
   !              3 - month
   !     NMDAYS - number of days for flow statistic
   !     NZI    - number of years of zero events
   !     RI     - recurrence interval
   !     QNEW   - statistic adjusted for zero flow
   !     Q      - statistics for each specified recurrence interval
   !     SCNOUT - flag for screen output (1-no, 2-yes)
   !     TCNT   - count of number of attributes placed on WDM file
   !     ATRSAV - character array of attribute names added to
   !              data set on users WDM file

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA z0, blnk, justr, l2, l3, l6/"0", " ", 0, 2, 3, 6/

   !     + + + END SPECIFICATIONS + + +

   !     low or high flows
   IF (Ilh == 2) THEN
      !       low flow
      sanamk(1) = "L"
   ELSE
      !      assume high flow
      sanamk(1) = "H"
   END IF
   !     duration
   CALL intchr(Nmdays, l2, justr, olen, sanamk(2))
   IF (sanamk(2) == blnk) sanamk(2) = z0

   n = 1
   !     Dec 01 - increased from 11 to 12 to add .3333 recurrence interval
   DO i = 1, 12
      !       build possible attribute name for each recurrence interval
      riint = int(Ri(i) + 0.001)
      IF (riint >= 2) THEN
         !         recurrence interval >= 2 years, may be an attribute
         sanam(1, n) = sanamk(1)
         sanam(2, n) = sanamk(2)
         sanam(3, n) = sanamk(3)
         CALL intchr(riint, l3, justr, olen, sanam(4, n))
         DO k = 4, 6
            !           replace blanks with zero
            IF (sanam(k, n) == blnk) sanam(k, n) = z0
         END DO
         !         find attribute index number for attribute sanam
         !         sanam returns as all blanks if no match
         CALL wdbsgx(Messfl, sanam(1, n), saind(n), satyp, salen)
         IF (saind(n) > 0) THEN
            !           found index number
            IF (Nzi > 0) THEN
               !             adjusted for zero flows
               qtemp(n) = Qnew(i)
            ELSE
               !             no adjustments
               qtemp(n) = Q(i)
            END IF
            n = n + 1
         END IF
      END IF
   END DO
   IF (n > 1) THEN
      !       found at least one recurrence interval attribute
      n = n - 1
      sgrp = 60
      IF (Scnout == 2) THEN
         !         screen io
         scluio = Sclu
      ELSE
         !         no screen io
         scluio = 0
      END IF
      CALL svatrm(Messfl, scluio, sgrp, Wdmfl, Ot, n, Dsn, saind, sanam, qtemp, retc)
      IF (retc == 0) THEN
         !         attributes successfully saved
         DO i = 1, n
            Tcnt = Tcnt + 1
            CALL carvar(l6, sanam(1, i), l6, Atrsav(Tcnt))
         END DO
      END IF
   END IF

END SUBROUTINE lpwdo2


SUBROUTINE lpwdo3(Wdmfl, Messfl, Sclu, Ot, Dsn, Nzi, Nqs, Ri, Qnew, Q, Scnout, Tcnt, Atrsav)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Ot
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Nzi
   INTEGER, INTENT(IN) :: Nqs
   REAL, INTENT(IN), DIMENSION(13) :: Ri
   REAL, INTENT(IN), DIMENSION(13) :: Qnew
   REAL, INTENT(IN), DIMENSION(13) :: Q
   INTEGER, INTENT(IN) :: Scnout
   INTEGER, INTENT(INOUT) :: Tcnt
   CHARACTER(1), INTENT(IN), DIMENSION(19) :: Atrsav
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk, z0
   INTEGER :: i, ipct, k, n, olen, retc, salen, satyp, scluio, sgrp
   INTEGER, SAVE :: justr, l3, l6
   REAL, DIMENSION(13) :: qtemp
   INTEGER, DIMENSION(13) :: saind
   CHARACTER(1), DIMENSION(6, 13) :: sanam
   EXTERNAL carvar, intchr, svatrm, wdbsgx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine stores values of events for pre-selected recurrence
   !     intervals as attributes on a WDM file for the Pearson and
   !     Log-Pearson Type III distribution.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of users WDM file
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number for AIDE subroutines
   !     OT     - Fortran unit number for error messages
   !     DSN    - WDM data set number for analysis
   !     NMDAYS - number of days for flow statistic
   !     NZI    - number of years of zero events
   !     NQS    - number of quantiles
   !     RI     - recurrence interval
   !     QNEW   - statistic adjusted for zero flow
   !     Q      - statistics for each specified recurrence interval
   !     SCNOUT - flag for screen output (1-no, 2-yes)
   !     TCNT   - count of number of attributes placed on WDM file
   !     CBUF   - character string of attribute names added to
   !              data set on users WDM file

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA z0, blnk, justr, l3, l6/"0", " ", 0, 3, 6/

   !     + + + END SPECIFICATIONS + + +

   n = 1
   DO i = 1, Nqs
      sanam(1, n) = "L"
      sanam(2, n) = "Q"
      sanam(3, n) = "U"
      ipct = int(0.1 + 1000.0 / Ri(i))
      CALL intchr(ipct, l3, justr, olen, sanam(4, n))
      DO k = 4, 6
         !         replace blanks with zero
         IF (sanam(k, n) == blnk) sanam(k, n) = z0
      END DO
      !       find attribute index number for attribute sanam
      !       sanam returns as all blanks if no match
      CALL wdbsgx(Messfl, sanam(1, n), saind(n), satyp, salen)
      IF (saind(n) > 0) THEN
         !         found index number
         IF (Nzi > 0) THEN
            !           adjusted for zero flows
            qtemp(n) = Qnew(i)
         ELSE
            !           no adjustments
            qtemp(n) = Q(i)
         END IF
         n = n + 1
      END IF
   END DO
   IF (n > 1) THEN
      !       found at least one recurrence interval attribute
      n = n - 1
      sgrp = 60
      IF (Scnout == 2) THEN
         !         screen io possible
         scluio = Sclu
      ELSE
         !         no screen io
         scluio = 0
      END IF
      CALL svatrm(Messfl, scluio, sgrp, Wdmfl, Ot, n, Dsn, saind, sanam, qtemp, retc)
      IF (retc == 0) THEN
         !         attributes successfully saved
         DO i = 1, n
            Tcnt = Tcnt + 1
            CALL carvar(l6, sanam(1, i), l6, Atrsav(Tcnt))
         END DO
      END IF
   END IF

END SUBROUTINE lpwdo3


SUBROUTINE praopt(Messfl, Sclu, Wdmfl, Dsncnt, Dsnbuf, Igr, Flname, Fprt, Iplot, Wout, Scnout, &
      & Chgdat, Nbyr, Neyr, Logarh)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN), DIMENSION(Dsncnt) :: Dsnbuf
   INTEGER, INTENT(IN) :: Igr
   CHARACTER(64), INTENT(INOUT) :: Flname
   INTEGER, INTENT(INOUT) :: Fprt
   INTEGER, INTENT(INOUT) :: Iplot
   INTEGER, INTENT(INOUT) :: Wout
   INTEGER, INTENT(INOUT) :: Scnout
   INTEGER, INTENT(INOUT) :: Chgdat
   INTEGER, INTENT(INOUT) :: Nbyr
   INTEGER, INTENT(INOUT) :: Neyr
   INTEGER, INTENT(INOUT) :: Logarh
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(80) :: buff
   INTEGER :: cbas, cind, clen, cnum, corm, i, i0, i1, i64, i80, inum, iret, retcod, sgrp
   INTEGER, DIMENSION(5) :: cval
   REAL(KIND=REAL64) :: ddum
   INTEGER, DIMENSION(6) :: edate, sdate
   INTEGER, DIMENSION(2) :: idef, imax, imin, ival
   REAL :: rval
   EXTERNAL prntxt, q1edit, q1init, qgtcob, qgtctf, qrespm, qscset, qstcob, qstctf, stflop, &
         & wtdate, zgtret, zipc, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Modify parameters for output and options for
   !     A193 Log-Pearson Frequency analysis.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WDMFL  - Fortran unit number for WDM file
   !     DSNCNT - number of data sets in buffer
   !     DSNBUF - array of data-set numbers in buffer
   !     IGR    - graphics available flag
   !              1 - graphics available, 2 - graphics not available
   !     FLNAME - output file name
   !     FPRT   - Fortran unit number for output file
   !     IPLOT  - generate frequency plot flag,
   !              0 - dont generate, 1 - generate frequency plot
   !     WOUT   - output stats to WDM file flag (1 - NO, 2 - YES)
   !     SCNOUT - output stats to screen (1 - no,  2 - yes)
   !              1 - dont output to WDM, 2 - output to WDM
   !     CHGDAT - change data period flag
   !              1 - use Full period for each data set
   !              2 - use Common period for all data sets
   !              3 - Specify period for each data set
   !     NBYR   - beginning year for analysis
   !     NEYR   - ending year for analysis
   !     LOGARH - log transformation flag, 1-yes, 2-no

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i64 = 64
   i80 = 80
   blnk = " "

   !     allow previous command
   i = 4
   CALL zstcma(i, i1)

   !       output options screen
   !     write (99,*) ' ****'
   !     write (99,*) ' ****'
   !     write (99,*) ' **** --> q1edit: flname = ', flname
   100 sgrp = 2
   CALL q1init(Messfl, Sclu, sgrp)
   !       set default values
   cind = 1
   clen = 64
   CALL qstctf(cind, clen, Flname)
   cnum = 5
   cbas = 2
   cval(1) = Iplot + 1
   cval(2) = Wout
   cval(3) = Scnout
   cval(4) = Chgdat
   cval(5) = Logarh
   CALL qstcob(cnum, cbas, cval)
   !       allow user to edit screen
   CALL q1edit(iret)
   IF (iret == 1) THEN
      !         user wants to continue
      !         get values from screen
      CALL qgtcob(cnum, cbas, cval)
      Iplot = cval(1) - 1
      Wout = cval(2)
      Scnout = cval(3)
      Chgdat = cval(4)
      Logarh = cval(5)
      CALL qgtctf(cind, clen, Flname)
      !     write (99,*) ' **** --> stflop: flname = ', flname
      sgrp = 3
      CALL stflop(Messfl, Sclu, sgrp, Fprt, Flname, retcod)
      !     write (99,*) ' **** <-- stflop: flname = ', flname
      !     write (99,*) ' ****               fprt = ', fprt
      !     write (99,*) ' ****             retcod = ', retcod
      !     write (99,*) ' ****'
      !     write (99,*) ' ****'
      IF (Chgdat == 2 .AND. iret == 1) THEN
         !           user wants common period
         IF (Dsncnt == 0) THEN
            !             no data sets to determine common period for
            sgrp = 6
            CALL prntxt(Messfl, Sclu, sgrp)
         ELSE
            !             determine common period
            corm = 1
            CALL wtdate(Wdmfl, Dsncnt, Dsnbuf, corm, sdate, edate, retcod)
            IF (retcod == 0) THEN
               !               common period found, modify as desired
               Nbyr = sdate(1)
               Neyr = edate(1)
               Loop_1_1: DO
                  !                 set default year bounds
                  inum = 2
                  imin(1) = Nbyr
                  imax(1) = Neyr
                  idef(1) = Nbyr
                  imin(2) = Nbyr
                  imax(2) = Neyr
                  idef(2) = Neyr
                  ival(1) = 0
                  ival(2) = 0
                  CALL qscset(inum, i1, i1, i1, inum, imin, imax, idef, rval, rval, rval, ddum, &
                        & ddum, ddum, ival, i1, i1, i1, blnk)
                  !                 get starting and ending year
                  ival(1) = Nbyr
                  ival(2) = Neyr
                  CALL zipc(i80, blnk, buff)
                  sgrp = 5
                  CALL qrespm(Messfl, Sclu, sgrp, inum, i1, i1, ival, rval, cval, buff)
                  !                 get user exit command value
                  CALL zgtret(iret)
                  IF (iret == 1) THEN
                     !                   user wants to continue
                     Nbyr = ival(1)
                     Neyr = ival(2)
                     IF (Nbyr >= Neyr) THEN
                        !                     start year must preceed end year
                        sgrp = 7
                        CALL prntxt(Messfl, Sclu, sgrp)
                     END IF
                  END IF
                  IF (Nbyr < Neyr) EXIT Loop_1_1
               END DO Loop_1_1
            ELSE
               !               no common period found, problem
               sgrp = 8
               CALL prntxt(Messfl, Sclu, sgrp)
            END IF
         END IF
      END IF
   ELSE
      !         user wants back to main Frequency menu
      iret = 1
   END IF
   IF (iret == 2) GOTO 100

   !     turn off previous command
   i = 4
   CALL zstcma(i, i0)

   IF (Iplot == 1 .AND. Igr == 2) THEN
      !       user wants graphics, but it is not available
      sgrp = 26
      CALL prntxt(Messfl, Sclu, sgrp)
      Iplot = 0
   END IF

END SUBROUTINE praopt


SUBROUTINE lpinpt(Messfl, Sclu, Wdmfl, Ot, Dsn, Scnout, Chgdat, Mxyrs, Nbyr, Neyr, Statn, Nmo, &
      & Nsm, Nsd, Nem, Ned, Npos, Nneg, Nmdays, Numons, Nzi, Ilh, Y, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxyrs
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Ot
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Scnout
   INTEGER, INTENT(IN) :: Chgdat
   INTEGER, INTENT(INOUT) :: Nbyr
   INTEGER, INTENT(INOUT) :: Neyr
   CHARACTER(1), INTENT(OUT), DIMENSION(80) :: Statn
   INTEGER, INTENT(OUT) :: Nmo
   INTEGER, INTENT(OUT) :: Nsm
   INTEGER, INTENT(OUT) :: Nsd
   INTEGER, INTENT(OUT) :: Nem
   INTEGER, INTENT(OUT) :: Ned
   INTEGER, INTENT(OUT) :: Npos
   INTEGER, INTENT(OUT) :: Nneg
   INTEGER, INTENT(OUT) :: Nmdays
   INTEGER, INTENT(OUT) :: Numons
   INTEGER, INTENT(OUT) :: Nzi
   INTEGER, INTENT(OUT) :: Ilh
   REAL, INTENT(OUT), DIMENSION(Mxyrs) :: Y
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(6), DIMENSION(4), SAVE :: atname
   CHARACTER(1), SAVE :: blank
   INTEGER, EXTERNAL :: chrint
   INTEGER, DIMENSION(12), SAVE :: day
   INTEGER, SAVE :: dtran, l1, l2, l3, l4, l5, l80, qflg
   INTEGER, DIMENSION(6) :: edate, lval, sdate
   INTEGER :: i, iret, itstep, itunit, n, retc, retc1, retc2, scluio, sgrp, tsstep, tunits
   INTEGER, DIMENSION(4), SAVE :: index
   INTEGER, DIMENSION(3) :: itmp
   REAL :: tsfill
   CHARACTER(1), DIMENSION(4) :: tstype
   EXTERNAL cmptim, dsinfo, lpdate, prntxt, q1edit, q1init, qgetco, qgeti, qsetco, qseti, svati4, &
         & wdbsgc, wdbsgi, wdgttm, wdtget, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine retrieves data for frequency analysis from a
   !     WDM file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number on message file
   !     WDMFL  - Fortran unit number of users WDM file
   !     OT     - Fortran unit number for error messages
   !     DSN    - WDM dataset number for analysis
   !     SCNOUT - flag for screen output (1-no, 2-yes)
   !     CHGDAT - change data period flag
   !              1 - use Full period for each data set
   !              2 - use Common period for all data sets
   !              3 - Specify period for each data set
   !     NBYR   - begin year for analysis
   !     NEYR   - end year for analysis
   !     STATN  - station number and name, if they are available
   !               1-16 - station number
   !              17-64 - station name
   !     STANAM - station name
   !     STAID  - station number
   !     NMO    - number of months in season or period
   !     NSM    - start month of season
   !     NEM    - end month of season
   !     NPOS   - number of non-zero years
   !     NNEG   - number of negative years
   !     NMDAYS - number of days for flow statistic
   !     NUMONS - number of months for statistic
   !     NZI    - number of years of zero events
   !     ILH    - flag for statistic
   !              1 - n-day high flow
   !              2 - n-day low flow
   !              3 - month
   !     Y      - array of n-day hi or lo flows
   !     RETCOD - return code
   !               -1 - problem and user wants to stop all analysis
   !                0 - ok
   !                1 - error, couldn't get all input, skip data set
   !                2 - problem with tsstep/tcode, not annual, skip data set
   !               -6 - no data present in data set, skip data set
   !               -7 - too many years of data to analyze
   !              -81 - data set does not exist
   !              -82 - data set exists but is not time series
   !              -85 - trying to write to a read-only data set

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA l1, l2, l3, l4, l5, l80, dtran, qflg, blank/1, 2, 3, 4, 5, 80, 0, 30, " "/
   DATA atname/"SEASBG", "SEADBG", "SEASND", "SEADND"/
   DATA index/256, 446, 257, 447/
   DATA day/31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31/

   !     + + + END SPECIFICATIONS + + +

   tunits = 6
   tsstep = 1
   Npos = 0
   Nneg = 0
   Nzi = 0

   !     get statin id and name
   CALL zipc(l80, blank, Statn)
   CALL dsinfo(Wdmfl, Dsn, l80, Statn)

   !     get tstype
   CALL wdbsgc(Wdmfl, Dsn, l1, l4, tstype, Retcod)
   IF (Retcod/=0) CALL zipc(l4, blank, tstype)

   !     get period of record and tsstep & tcode
   !     (returns 1 day if attributes are missing from dsn)
   CALL wdgttm(Wdmfl, Dsn, sdate, edate, itstep, itunit, tsfill, Retcod)
   IF (Retcod == 0) THEN
      IF (edate(1) - sdate(1) > 3) THEN
         !         check for annual time step
         CALL cmptim(itunit, itstep, tunits, tsstep, retc1, retc2)
         !           not an annual time step
         IF (retc2/=0) Retcod = 2
      ELSE
         !         not enough data
         Retcod = 1
         sgrp = 29
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
   END IF

   IF (Retcod == 0) THEN
      !       dates look ok so far
      IF (Chgdat == 1) THEN
         !         use full period of record for each dsn
         Nbyr = sdate(1)
         Neyr = edate(1)
      ELSE IF (Chgdat == 2) THEN
         !         use common period for all dsn,
         !         nbyr & neyr are input
      ELSE IF (Chgdat == 3) THEN
         !         user specifying period of analysis for each dsn
         CALL lpdate(Messfl, Sclu, Dsn, sdate(1), edate(1), Nbyr, Neyr, Retcod)
      ELSE
         !         chgdat should be 1, 2, or 3, force to 1 (full)
         Nbyr = sdate(1)
         Neyr = edate(1)
      END IF
      n = Neyr - Nbyr + 1
      !         too many years
      IF (n > Mxyrs) Retcod = -7
   END IF

   IF (Retcod == 0) THEN
      !       continue, get annual time series
      sdate(1) = Nbyr
      edate(1) = Neyr
      CALL wdtget(Wdmfl, Dsn, tsstep, sdate, n, dtran, qflg, tunits, Y, Retcod)
      IF (Retcod == 0) THEN
         !         get number of good years and non-zero years
         DO i = 1, n
            IF (Y(i) >= 1.0E-9) THEN
               Npos = Npos + 1
               Y(Npos) = Y(i)
            ELSE IF (Y(i) > -1.0E-9) THEN
               !             zero defined as between -1.0E-9 and 1.0E-9
               Nzi = Nzi + 1
            ELSE
               !             negative values ignored
               Nneg = Nneg + 1
            END IF
         END DO
      END IF
   END IF

   IF (Retcod == 0) THEN
      !       get statistic type and duration
      Numons = 0
      Nmdays = 0
      IF (tstype(1) == "H") THEN
         !         high flow
         Ilh = 1
         Nmdays = chrint(l3, tstype(2))
      ELSE IF (tstype(1) == "L") THEN
         !         low flow
         Ilh = 2
         Nmdays = chrint(l3, tstype(2))
      ELSE IF (tstype(1) == "P" .AND. tstype(2) == "E" .AND. tstype(3) == "A" .AND. tstype(4) == &
               "K") &
               & THEN
         !         annual peak, assume 1-day high (added 11/15 - kmf)
         Ilh = 1
         Nmdays = 1
      ELSE IF (tstype(1) == "M") THEN
         !         monthly statistics
         Ilh = 3
         Numons = chrint(l2, tstype(3))
      ELSE
         Loop_1_1: DO
            !         tstype does not contain expected information
            !                statistic: 1-high,2-low
            !                duration
            sgrp = 10
            itmp(1) = -999
            itmp(2) = Dsn
            itmp(3) = 1
            i = 2
            CALL q1init(Messfl, Sclu, sgrp)
            CALL qseti(i, itmp)
            i = 1
            CALL qsetco(i, itmp(3))
            CALL q1edit(iret)
            IF (iret/=-1) THEN
               !         assume Accept (iret=1), get duration and low/high
               CALL qgeti(i, [Nmdays])
               CALL qgetco(i, Ilh)
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1
      END IF

      !       Get beg and end month of season
      CALL wdbsgi(Wdmfl, Dsn, index(1), l1, Nsm, retc)
      IF (retc/=0) Nsm = -999
      CALL wdbsgi(Wdmfl, Dsn, index(2), l1, Nsd, retc)
      IF (retc/=0) Nsd = -999
      CALL wdbsgi(Wdmfl, Dsn, index(3), l1, Nem, retc)
      IF (retc/=0) Nem = -999
      CALL wdbsgi(Wdmfl, Dsn, index(4), l1, Ned, retc)
      IF (retc/=0) Ned = -999
      IF (tstype(1)/="M") THEN
         !         expect high or low
         IF (Nsm <= 0 .OR. Nem <= 0) THEN
            Loop_1_2: DO
               !           attributes seasnd and seasbg missing, get values
               !           add to wdm? lval(4): 1-yes, 2-no
               !             seasbg, seasnd, add to wdm: 1-yes, 2-no
               lval(1) = Nsm
               lval(2) = Nem
               lval(3) = 2
               !             seadbg, seadnd, dsn
               lval(4) = Nsd
               lval(5) = Ned
               lval(6) = Dsn
               sgrp = 31
               CALL q1init(Messfl, Sclu, sgrp)
               CALL qseti(l3, lval(4))
               CALL qsetco(l3, lval(1))
               CALL q1edit(iret)
               IF (iret/=-1) THEN
                  !           assume Accept (iret=1)
                  CALL qgeti(l2, lval(4))
                  CALL qgetco(l3, lval(1))
                  Nsm = lval(1)
                  Nsd = lval(4)
                  Nem = lval(2)
                  Ned = lval(5)
                  IF (lval(3) == 1) THEN
                     !             add missing seasbg, seadbg, seasnd and seadnd  to dsn
                     IF (Scnout == 2) THEN
                        !               screen io possible
                        scluio = Sclu
                     ELSE
                        !               no screen io
                        scluio = 0
                     END IF
                     sgrp = 55
                     CALL svati4(Messfl, scluio, sgrp, Wdmfl, Ot, l1, Dsn, index, atname, Nsm, &
                           & Nem, Nsd, Ned, retc)
                  END IF
                  EXIT Loop_1_2
               END IF
            END DO Loop_1_2
         ELSE IF (Nsd <= 0 .OR. Ned <= 0) THEN
            !           assume full months, don't save to wdm
            IF (Nsd <= 0) Nsd = 1
            IF (Ned <= 0) Ned = day(Nem)
         END IF
      END IF

      IF (tstype(1) == "M") THEN
         !         special case of monthly statistic
         Nem = Nsm + Numons - 1
         IF (Nem > 12) Nem = Nem - 12
         Nmo = Numons
      ELSE
         !         compute length of season in months for other cases
         Nmo = Nem
         IF (Nem >= Nsm) THEN
            Nmo = Nmo + 1 - Nsm
         ELSE
            Nmo = Nmo + 13 - Nsm
         END IF
      END IF
   END IF

END SUBROUTINE lpinpt


SUBROUTINE lpdate(Messfl, Sclu, Dsn, Sdate, Edate, Nbyr, Neyr, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Sdate
   INTEGER, INTENT(IN) :: Edate
   INTEGER, INTENT(INOUT) :: Nbyr
   INTEGER, INTENT(INOUT) :: Neyr
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: again, iret, sgrp, sgrpt
   INTEGER, SAVE :: i1, i5, intr, off, prev
   INTEGER, DIMENSION(5) :: itmp
   EXTERNAL q1edit, q1init, qgetco, qgeti, qsetco, qseti, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Get time period for analysis.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number for AIDE subroutines
   !     DSN    - WDM data set number for analysis
   !     SDATE  - year available date starts
   !     EDATE  - year available data ends
   !     NBYR   - year to begin analyzing data
   !     NEYR   - year to end analyzing data
   !     RETCOD - return code
   !               0 - valid dates specified
   !               1 - problem selecting dates, skip this data set
   !              -1 - problem selecting dates, abandon this and
   !                   remaining data sets.

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA i1, i5, prev, intr, off/1, 5, 4, 6, 0/

   !     + + + END SPECIFICATIONS + + +

   !     make sure Prev and Intrpt are off
   CALL zstcma(prev, off)
   CALL zstcma(intr, off)
   Loop_1_2: DO

      !       save default start and end years for data set
      itmp(1) = Sdate
      itmp(2) = Edate
      itmp(3) = Dsn
      itmp(4) = Sdate
      itmp(5) = Edate
      sgrp = 9
      CALL q1init(Messfl, Sclu, sgrp)
      CALL qseti(i5, itmp)
      CALL q1edit(iret)
      IF (iret == -1) THEN
         !         Oops, start again
         again = 1
      ELSE
         !         assume Accept (iret=1), get period of analysis
         CALL qgeti(i5, itmp)
         Nbyr = itmp(1)
         Neyr = itmp(2)
         again = 0
         IF (Nbyr < Sdate .OR. Neyr > Edate) THEN
            !           requested date before/after actual start/end date
            sgrpt = 27
            again = 1
         ELSE IF (Neyr < Nbyr + 3) THEN
            !           requested period of analysis too short
            sgrpt = 28
            again = 1
         END IF
         IF (again == 1) THEN
            Loop_2_1: DO
               !           problem with dates, 1-Reenter, 2-Skip, 3-Abandon
               itmp(1) = Sdate
               itmp(2) = Edate
               itmp(3) = Dsn
               itmp(4) = Nbyr
               itmp(5) = Neyr
               sgrp = sgrpt
               CALL q1init(Messfl, Sclu, sgrp)
               CALL qseti(i5, itmp)
               CALL qsetco(i1, again)
               CALL q1edit(iret)
               IF (iret/=-1) THEN
                  !           assume Accept (iret=1)
                  CALL qgetco(i1, again)
                  EXIT Loop_2_1
               END IF
            END DO Loop_2_1
         END IF
      END IF
      IF (again/=1) THEN

         !     assume continue processing
         Retcod = 0
         IF (again == 2) THEN
            !       Skip processing this station
            Retcod = 1
         ELSE IF (again == 3) THEN
            !       Abandon processing this and remaining data sets
            Retcod = -1
         END IF
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE lpdate
