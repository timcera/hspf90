SUBROUTINE ztsint(Ifltab, Ca, Na, Cb, Nb, Cc, Nc, Cf, Nf, Julis, Isitim, Jule, Ietime, Intin, &
      & Intout, Ihead, Nh, Wrkspc, Values, Nvals, Cunits, Ctype, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*), INTENT(INOUT) :: Ca
   INTEGER, INTENT(INOUT) :: Na
   CHARACTER(*), INTENT(INOUT) :: Cb
   INTEGER, INTENT(INOUT) :: Nb
   CHARACTER(*), INTENT(INOUT) :: Cc
   INTEGER, INTENT(INOUT) :: Nc
   CHARACTER(*), INTENT(INOUT) :: Cf
   INTEGER, INTENT(INOUT) :: Nf
   INTEGER(KIND=INT32), INTENT(IN) :: Julis
   INTEGER, INTENT(IN) :: Isitim
   INTEGER(KIND=INT32), INTENT(OUT) :: Jule
   INTEGER, INTENT(OUT) :: Ietime
   INTEGER(KIND=INT32), INTENT(INOUT) :: Intin
   INTEGER(KIND=INT32), INTENT(INOUT) :: Intout
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ihead
   INTEGER, INTENT(INOUT) :: Nh
   REAL, INTENT(OUT), DIMENSION(*) :: Wrkspc
   REAL, INTENT(INOUT), DIMENSION(*) :: Values
   INTEGER, INTENT(OUT) :: Nvals
   CHARACTER(*), INTENT(INOUT) :: Cunits
   CHARACTER(*), INTENT(INOUT) :: Ctype
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(20) :: cdate
   CHARACTER(16) :: ce
   CHARACTER(8), DIMENSION(4), SAVE :: cjtype
   CHARACTER(4) :: ctime
   INTEGER :: i, idummy, ifirst, iflag, istim, istime, j, k, n, nd, ndw, ned, npath, nsd, numdat
   INTEGER(KIND=INT32) :: ilarge, incbak, incfwd, iofs, iwofs, jul, juls, julsd
   INTEGER, EXTERNAL :: inctim, m2ihm, nopers
   REAL :: ofsetw
   CHARACTER(87) :: path
   EXTERNAL juldat, zfpn, zgintl, zintbk, zofset, zrrts
   !
   ! End of declarations
   !

   !     Given pathname components, a date/time window and time
   !     interval, return interpolated data in users array.
   !                      ------------

   !     Time window may cross the data blocks actually stored.

   !     Input:
   !        IFLTAB:  Working DSS array used in ZOPEN call.  Must be
   !                 be dimensioned as INTEGER with 1200 words
   !        CA-CF :  Pathname parts ins array form (for harris integer*6).
   !        NA-NF :  Respective pathname part lenghts.
   !        JULIS :  The julian startin date of the time window.
   !        ISITIM:  The starting time of the time window, in minutes.
   !        JULE  :  The julian ending date of the time window.
   !        IETIME:  The ending time of the time window, in minutes
   !        INTIN :  The interval of the data in the array  WRKSPC, in min
   !                 5 minutes is the minimum interval.
   !        IHEAD :  This is not currently being used.
   !        NH    :  This is also not used.
   !        WRKSPC:  Work space - area used to actually read data from dss.
   !                 Dimension WRKSPC to be at least as large as the number
   !                 of data in the time window specified.
   !        NVALS :  Dimension limit of array  VALUES.

   !     Output:
   !        NVALS:   The number of interpolated data retrieved.  Note that
   !                 this is also and input argument.
   !        VALUES:  The interpolated data retrieved.
   !        CUNITS:  Character string returning the units of the data.
   !                 CUNITS must be declared CHARACTER*8
   !        CTYPE:   Character string returning the type of the data
   !                 (e.g., PER-AVER).  CTYPE must be declared CHARACTER*8
   !        ISTAT:   Integer status parameter, indicating the
   !                 successfullness of the retrieval.
   !                 ISTAT = 0  All ok.
   !                 ISTAT = 1  Some missing data (still ok)
   !                 ISTAT = 2  Missing data blocks, but some data found
   !                 ISTAT = 3  Combination of 1 and 2 (some data found)
   !                 ISTAT = 4  No data found, although a pathname was read
   !                 ISTAT = 5  No pathname(s) found
   !                 ISTAT > 9  Illegal call to ZRRTS

   !ADD C.ZDSSMZ

   !        Parameters ----------------------------------------------------

   !     INTEGER*6 IFLTAB(*), IHEAD(*)

   !     INTEGER IFLTAB(*), IHEAD(*)

   !       Local Variables -----------------------------------------------

   DATA cjtype/"PER-AVER", "PER-CUM ", "INST-VAL", "INST-CUM"/

   ! ----------------------------------------------------------------------

   !     Copy starting date and time so they can be changed.
   juls = Julis
   istime = Isitim

   IF (MLevel >= 9) THEN
      WRITE(MUnit, 99001) juls, istime, Jule, Ietime, Intin, Intout
      99001 FORMAT(t20, "----- ENTERING ZTSINT-----------------", /, t10, &
            &"STARTING JULIAN DATE, TIME = ", 3X, 2I8, /, t10, "ENDING   JULIAN DATE, TIME = ", &
            & 3X, 2I8, /, t10, "TIME INTERVAL IN, OUT = ", 2I7)
      WRITE(MUnit, 99002) Ca(1:4), Cb(1:4), Cc(1:4), Cf(1:4), Na, Nb, Nc, Nf
      99002 FORMAT(t10, "FIRST 4 CHARS AND CHAR LENGTH OF CA, CB, CC, CF", /, t15, 4(a4, 4X), /, &
            t15, &
            & 4(i4, 4X))
   END IF

   !     Check that time does not start or end on 00 mins (illegal time).
   IF (istime == 0) THEN
      istime = 1440
      juls = juls - 1
   END IF
   IF (Ietime == 0) THEN
      Ietime = 1440
      Jule = Jule - 1
   END IF

   !     Initialize work space.
   DO i = 1, 35
      Wrkspc(i) = -901.0
   END DO

   nsd = 1
   Istat = 0

   !     Calculate the number of periods asked for.
   ned = nopers(Intout, 0, juls, istime, Jule, Ietime) + 1
   IF (ned > Nvals) THEN

      WRITE(MUnit, 99003) ned, Nvals
      99003 FORMAT(//, "*****  ERROR - ZTSINT - NO PERIODS.GT.NVALS ", /, "NO OF PERIODS = ", i6, &
            &"   NVALS = ", i6)
      Istat = 11
   ELSE

      !     Get alpha value of interval.
      i = 2
      CALL zgintl(Intin, ce, numdat, i)
      IF (i < 0) THEN

         !     --- Error Statements ---

         WRITE(MUnit, 99004) Intin
         99004 FORMAT(/, "*****  ERROR-ZTSINT-INTERVAL NON-STANDARD", i10/)
         Istat = 12
      ELSE

         !     Get start date and time of first data to be read.

         incbak = max(Intout, Intin)
         ilarge = 1440
         incbak = max(incbak, ilarge)
         idummy = inctim(incbak, 0, -2, juls, istime, julsd, istim)

         CALL zofset(julsd, istim, incbak, 1, iofs)
         IF (MLevel >= 8) WRITE(MUnit, 99005) julsd, istim, incbak, iofs
         99005 FORMAT(t8, "ZTSINT: After ZOFSET, JULSD:", i8, ",  ISTIM:", i8, /, t10, &
               "INCBAK:", &
               i8, &
               &",  IOFS:", i8)
         incfwd = min(Intout, Intin)
         idummy = inctim(incfwd, 0, 1, julsd, 0, jul, istim)
         IF ((istim == 1440) .AND. (incfwd/=1440)) THEN
            jul = jul + 1
            istim = 5
         END IF

         !     Determine the number of periods (a block may have an
         !     incorrect amount of data.)
         !     NDW = Number in WRKSPC, ND = number in VALUES array.
         ndw = nopers(Intin, 0, julsd, 0, Jule, Ietime) + 2
         nd = nopers(Intout, 0, julsd, 0, Jule, Ietime)

         i = m2ihm(istim, ctime)
         CALL juldat(jul, 104, cdate, n)
         !     Form pathname.
         CALL zfpn(Ca, Na, Cb, Nb, Cc, Nc, cdate, 9, ce, 8, Cf, Nf, path, npath)
         !     Read data from DSS file.
         CALL zrrts(Ifltab, path(1:npath), cdate, ctime, ndw, Wrkspc(36), Cunits, Ctype, iwofs, &
               & Istat)

         IF (Istat >= 9) GOTO 200
         IF (Istat < 4) THEN

            !     Determine data type.

            DO i = 1, 4
               iflag = i
               IF (Ctype == cjtype(iflag)) GOTO 20

               !     Could not recognize type - Fatal Error.
            END DO

            WRITE(MUnit, 99006) path, Cunits, Ctype
            99006 FORMAT(//" ***** ERROR - ZTSINT;  COULD NOT RECOGNIZE DATA TYPE", /, &
                  " PATHNAME = ", &
                  & a, /, " UNITS = ", a, "  TYPE = ", a, /)
            Istat = 35
         END IF
         GOTO 100

         20 ofsetw = float(iwofs) / float(Intin)

         IF (MLevel >= 8) WRITE(MUnit, 99007) Ctype, iflag, iwofs, Intin, ofsetw
         99007 FORMAT("  ZTSINT:  Data Type -", a, "-   Flag:", i4, /, t10, "IWOFS:", i8, ", " // &
               " INTIN:", &
               & i8, ",   OFSETW:", f12.5)

         CALL zintbk(Values, nsd, ned, juls, istime, Intout, nd, Wrkspc, ndw, julsd, Intin, &
               & ofsetw, Istat, iflag)
         IF (Istat >= 9) GOTO 200

         Nvals = ned

         !     Locate any missing data, and indicate in istat.
         DO i = 1, Nvals
            IF (Values(i)/=-901.0 .AND. Values(i)/=-902.0) GOTO 40
         END DO
         Istat = 4
         GOTO 100

         !     Locate first and last data.
         40 ifirst = i

         DO j = 1, Nvals
            i = Nvals - j + 1
         END DO

         IF (Values(i)/=-901.0 .AND. Values(i)/=-902.0) k = ifirst

         DO i = k, Nvals
            IF (Values(i) == -901.0) GOTO 60
         END DO
         GOTO 100

         60 IF (Istat == 2) Istat = 3
         IF (Istat == 0) Istat = 1
      END IF
   END IF

   100 IF (MLevel >= 9) WRITE(MUnit, 99008) Nvals
   99008 FORMAT(t20, "----- EXITING ZTSINT, NO DATA READ =", i6)

   RETURN

   200 WRITE(MUnit, 99009) Istat
   99009 FORMAT("***** - ZTSINT - ERROR.  UNABLE TO", " RETRIEVE DATA - STATUS = ", i3)
   GOTO 100

END SUBROUTINE ztsint
