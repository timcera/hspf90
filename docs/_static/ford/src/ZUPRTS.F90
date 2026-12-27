SUBROUTINE zuprts(Ifltab, Juls, Istime, Intl, Julsd, Nstart, Ndata, Nvals, Values, Jqual, Lqual, &
      Iplan, Lerr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: &
         kunit, &
         kperm, &
         klwdat, &
         klwtim, &
         kfilew, &
         kbainf, &
         kiadat, &
         kiver, &
         kiprog, &
         kidate, &
         kitime, &
         kiprec
   USE hec_zdsscz_state, ONLY: ctime, &
         cdate, &
         cprog
   USE hec_zdssnz_state, ONLY: nprogc, &
         ndatec, &
         ntimec, &
         nperm, &
         ninfo
   USE hec_zdsslz_state, ONLY: ltol, &
         tol
   USE hec_zdssiz_state, ONLY: ipnbin, &
         info, &
         jpnbin, &
         nppwrd, &
         iprec
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   USE hec_zdssts_state, ONLY: ilbuff, &
         buff, &
         int32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   INTEGER(KIND=INT32), INTENT(IN) :: Juls
   INTEGER, INTENT(INOUT) :: Istime
   INTEGER(KIND=INT32), INTENT(INOUT) :: Intl
   INTEGER(KIND=INT32), INTENT(IN) :: Julsd
   INTEGER, INTENT(INOUT) :: Nstart
   INTEGER, INTENT(IN) :: Ndata
   INTEGER, INTENT(IN) :: Nvals
   REAL, INTENT(IN), DIMENSION(*) :: Values
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Jqual
   LOGICAL, INTENT(INOUT) :: Lqual
   INTEGER, INTENT(INOUT) :: Iplan
   LOGICAL, INTENT(OUT) :: Lerr
   !
   ! Local variable declarations
   !
   CHARACTER(9) :: cdate1, cdate2
   INTEGER :: i, istore, j, k, n, npos, nstore
   INTEGER(KIND=INT32) :: iadd
   LOGICAL, EXTERNAL :: leqner
   INTEGER, EXTERNAL :: nopers
   EXTERNAL chrhol, juldat, zgtrec, zptrec
   !
   ! End of declarations
   !

   !     Update Regular Interval Time-Series Data
   !     Accomplishes essentially a ZWRITE

   !     This is an internal subroutine called by ZSRTS and ZPTDTS

   !     Written by Bill Charley at HEC, 1988.

   !     Passed arguments
   !     INTEGER*6 IFLTAB(*), IOFF, IADD, JQUAL(*)
   !     INTEGER IFLTAB(*), JQUAL(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   !ADD C.ZDSSTS

   IF (MLevel >= 9) WRITE(MUnit, 99001) Ifltab(KUnit)
   99001 FORMAT(t8, "----DSS---Debug:  Enter ZUPRTS;  Unit:", i4)

   Lerr = .FALSE.

   !     This record has already been checked, and there is no
   !     increase in the size of the data.

   !     Update last written date, time, version, and program
   CALL chrhol(CDate, 1, NDatec, INfo(NPpwrd + KIdate), 1)
   CALL chrhol(CTime, 1, NTimec, INfo(NPpwrd + KItime), 1)
   INfo(NPpwrd + KIver) = INfo(NPpwrd + KIver) + 1
   INfo(NPpwrd + KIprec) = IPrec
   CALL chrhol(CProg, 1, NProgc, INfo(NPpwrd + KIprog), 1)

   !     Now store the updated information block
   CALL zptrec(Ifltab, INfo, NPpwrd + NInfo, IPnbin(JPnbin + NPpwrd + KBainf), .TRUE.)

   !     Read the first word of the header array to check
   !     for the same time offset
   !?    CALL ZGTREC (IFLTAB, IOFF, 1, INFO(NPPWRD+KIAIHE))
   !?    IF ((IOFF.NE.ISOFF).AND.(MLEVEL.GE.3))
   !?   * WRITE (MUNIT,50) IOFF, ISOFF
   !50   FORMAT (' -----DSS--- ZSRTS:  Caution - Writing to a'
   !?   * ' Record with a different time offset',/,
   !?   * ' Current Offset:',I8,'  minutes;  New Offset:',I8,' minutes')

   !     Compute the location of the data that we need to store

   !     Obtain the number of periods from the start of the stored
   !     record to the current data position
   npos = nopers(Intl, 0, Julsd, 0, Juls, Istime) + Nstart - 1
   IF (npos < 1) THEN

      !     Probably will never get here - a terse error message is ok
      !     (This error will be picked up by ZMOVBK!)
      WRITE(MUnit, 99002) Juls, Istime
      99002 FORMAT(/, " ****ERROR - ZUPRTS:  Illegal starting date/time", /, " Julian date:", i8, &
            "  Time:", i8, /)
      Lerr = .TRUE.
   ELSE

      !     Find number of data to store for this record (NSTORE)

      !     End of stored record controling
      nstore = Ndata - npos + 1
      !     End of data to store controling
      j = Nvals - Nstart + 1
      IF (j < nstore) nstore = j

      IF (MLevel >= 9) THEN
         CALL juldat(Juls, 114, cdate1, n)
         CALL juldat(Julsd, 114, cdate2, n)
         WRITE(MUnit, 99003) Nstart, Nvals, Juls, Istime, Ndata, Julsd, cdate1, cdate2, Lqual, &
               LTol, Iplan
         99003 FORMAT(t10, "NSTART:", i5, t25, "NVALS:", i5, t40, "JULS:", i8, t55, "ISTIME:", i6, &
               /, &
               t10, "NDATA:", i5, t25, "JULSD:", i8, /, t10, "JULS: ", a, t30, "JULSD: ", a, /, &
               t10, "Quality Flag: ", l1, "   Tol: ", l1, "   Plan:", i3)

         WRITE(MUnit, 99004) npos, Ndata, nstore
         99004 FORMAT(t10, " --- ZUPRTS Calculations:   ", "NPOS:", i5, "   NDATA:", i5, "  " // &
               " NSTORE:", &
               i5)
      END IF

      !     If we don't have data quality flags, store data directly

      IF (.NOT.Lqual) THEN
         !     Compute starting address of data to store
         iadd = INfo(NPpwrd + KIadat) + npos - 1

         !     Does IPLAN require us the read the current data first?
         IF (((Iplan == 0) .OR. (Iplan == 2)) .AND. (.NOT.LTol)) THEN
            !     No - just store the data
            DO i = 1, nstore
               BUff(i) = Values(Nstart + i - 1)
            END DO
            CALL zptrec(Ifltab, ilbuff, nstore, iadd, .FALSE.)
         ELSE
            CALL zgtrec(Ifltab, BUff, nstore, iadd, .TRUE.)
            j = Nstart - 1
            IF (Iplan == 1) THEN
               DO i = 1, nstore
                  j = j + 1
                  IF (BUff(i) == -901.0) BUff(i) = Values(j)
               END DO
            ELSE IF (Iplan == 4) THEN
               DO i = 1, nstore
                  j = j + 1
                  IF (Values(j)/=-901.0) BUff(i) = Values(j)
               END DO
            ELSE IF (LTol) THEN
               DO i = 1, nstore
                  j = j + 1
                  IF (.NOT.(leqner(BUff(i), Values(j), TOl))) BUff(i) = Values(j)
               END DO
            ELSE
               DO i = 1, nstore
                  j = j + 1
                  BUff(i) = Values(j)
               END DO
            END IF
            CALL zptrec(Ifltab, ilbuff, nstore, iadd, .FALSE.)
         END IF

      ELSE

         !     We have data quality flags
         !     Compute starting address of data to store
         iadd = INfo(NPpwrd + KIadat) + ((npos - 1) * 2)
         istore = nstore * 2

         !     Does IPLAN require us the read the current data first?
         IF ((Iplan == 0) .OR. (Iplan == 2)) THEN
            !     No - just store the data
            !     Prepare the array to store
            DO i = 1, nstore
               j = Nstart + i - 1
               k = ((i - 1) * 2) + 1
               BUff(k) = Values(j)
               k = k + 1
               ilbuff(k) = Jqual(j)
            END DO
            CALL zptrec(Ifltab, ilbuff, istore, iadd, .FALSE.)

         ELSE
            CALL zgtrec(Ifltab, BUff, istore, iadd, .TRUE.)

            IF (Iplan == 1) THEN
               DO i = 1, nstore
                  j = Nstart + i - 1
                  k = ((i - 1) * 2) + 1
                  IF (BUff(k) == -901.0) THEN
                     BUff(k) = Values(j)
                     k = k + 1
                     ilbuff(k) = Jqual(j)
                  END IF
               END DO

            ELSE
               DO i = 1, nstore
                  j = Nstart + i - 1
                  k = ((i - 1) * 2) + 1
                  IF (Values(j)/=-901.0) THEN
                     BUff(k) = Values(j)
                     k = k + 1
                     ilbuff(k) = Jqual(j)
                  END IF
               END DO
            END IF

            CALL zptrec(Ifltab, ilbuff, istore, iadd, .FALSE.)
         END IF

      END IF

      !     Update the position of VALUES for the next record
      Nstart = Nstart + nstore

      !     Update the file's last written date, if not already done
      IF (Ifltab(KFilew) == 1) THEN
         CALL chrhol(CDate, 1, NDatec, Ifltab(KLwdat), 1)
         CALL chrhol(CTime, 1, NTimec, Ifltab(KLwtim), 1)
         Ifltab(KFilew) = 0
         iadd = 1
         CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, iadd, .FALSE.)
      END IF
   END IF

   IF (MLevel >= 12) WRITE(MUnit, 99005)
   99005 FORMAT(t8, "----DSS---Debug:  Exit  ZUPRTS")
   RETURN

END SUBROUTINE zuprts
