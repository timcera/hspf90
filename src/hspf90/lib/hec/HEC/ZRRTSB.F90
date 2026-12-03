SUBROUTINE zrrtsb(Ifltab, Juls, Istime, Intl, Julsd, Nstart, Nldata, Nadata, Nvals, Values, Jqual, &
      Lqblok, Lqual, Jcomp, Lfound, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: kunit, &
         kicomp, &
         kiadat, &
         kilnda, &
         kiache, &
         kinche
   USE hec_zdssiz_state, ONLY: info, &
         nppwrd
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   USE hec_zdssts_state, ONLY: ilbuff, &
         buff, &
         int32
   USE hec_zdssdc_state, ONLY: kdch, &
         ndch, &
         idch, &
         idch_real, &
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
   INTEGER, INTENT(IN) :: Nldata
   INTEGER, INTENT(INOUT) :: Nadata
   INTEGER, INTENT(IN) :: Nvals
   REAL, INTENT(OUT), DIMENSION(*) :: Values
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Jqual
   LOGICAL, INTENT(INOUT) :: Lqblok
   LOGICAL, INTENT(INOUT) :: Lqual
   INTEGER, INTENT(OUT) :: Jcomp
   LOGICAL, INTENT(INOUT) :: Lfound
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(9) :: cdate1, cdate2
   INTEGER :: i, ilim, iread, ist, j, k, m, n, npos, nread
   INTEGER(KIND=INT32) :: iadd, nelms
   INTEGER, EXTERNAL :: nopers
   EXTERNAL dureal, juldat, zgtrec

   !
   ! End of declarations
   !

   !     Get Regular Interval Time-Series Data Block
   !     Accomplishes essentially a ZREAD

   !     This is an internal subroutine called by ZRRTSX

   !     Written by Bill Charley at HEC, 1989.

   !     Passed arguments
   !     INTEGER*6 IFLTAB(*), IADD, JQUAL(*)
   !     INTEGER IFLTAB(*), JQUAL(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   !ADD C.ZDSSTS

   !ADD C.ZDSSDC

   IF (MLevel >= 9) WRITE(MUnit, 99001) Ifltab(KUnit)
   99001 FORMAT(t8, "----DSS---Debug:  Enter ZRRTSB;  Unit:", i4)

   !     Obtain the number of periods from the start of the stored
   !     record to the current data position
   npos = nopers(Intl, 0, Julsd, 0, Juls, Istime) + Nstart - 1
   IF (npos < 1) THEN

      !     Probably will never get here - a terse error message is ok
      WRITE(MUnit, 99002) Juls, Istime
      99002 FORMAT(/, " **** ERROR - ZRRTSB:  Illegal starting date/time", /, " Julian date:", i8, &
            "  Time:", i8, /)
      Istat = 15
   ELSE

      !     Find number of data to read for this record (NREAD)

      !     End of stored record controlling
      nread = Nldata - npos + 1
      !     End of data desired controlling
      j = Nvals - Nstart + 1
      IF (j < nread) nread = j
      ilim = Nstart + nread - 1

      IF (MLevel >= 9) THEN
         CALL juldat(Juls, 114, cdate1, n)
         CALL juldat(Julsd, 114, cdate2, n)
         WRITE(MUnit, 99003) Nstart, Nvals, Juls, Istime, Nldata, Julsd, cdate1, cdate2, Lqblok, &
               Lqual
         99003 FORMAT(t10, "NSTART:", i5, t25, "NVALS:", i5, t40, "JULS:", i8, t55, "ISTIME:", i6, &
               /, &
               t10, "NLDATA:", i5, t25, "JULSD:", i8, /, t10, "JULS: ", a, t30, "JULSD: ", a, /, &
               t10, "Quality Read: ", l1, ",  Quality Requested:", l2)

         WRITE(MUnit, 99004) npos, Nldata, nread, ilim
         99004 FORMAT(t10, "---ZRRTSB Calculations:  ", "NPOS:", i5, "  NDATA:", i5, "  NREAD:", i5&
               , &
               "  ILIM:", i5)
      END IF

      IF (.NOT.(Lfound)) THEN
         !     Record not found.  Fill in -902.'s
         DO i = Nstart, ilim
            Values(i) = -902.0
            IF (Lqual) Jqual(i) = 0
         END DO

         !     If the compression flag was set, uncompress the data

      ELSE IF (INfo(NPpwrd + KIcomp) > 0) THEN
         Jcomp = INfo(NPpwrd + KIcomp)
         !     Don't uncompress the data if we do not have enough room
         IF (INfo(NPpwrd + KIlnda) > 745) GOTO 200
         !     Get the compression header
         NDch = INfo(NPpwrd + KInche)
         NDch = min0(NDch, KDCH)
         CALL zgtrec(Ifltab, IDch_real, NDch, INfo(NPpwrd + KIache), .FALSE.)

         !     Get the data block
         CALL zgtrec(Ifltab, BUff(745), Nadata, INfo(NPpwrd + KIadat), .FALSE.)
         !     Uncompress the data, with new data in buffer
         nelms = -1
         CALL dureal(BUff, 745, 1, nelms, BUff(745), Nadata, 745, IDch, NDch, ist)
         IF (ist/=0) GOTO 200

         m = npos - 1
         DO i = Nstart, ilim
            m = m + 1
            Values(i) = BUff(m)
         END DO

         !     No data compression...
         !     If we don't have data quality flags, read data directly

      ELSE IF (.NOT.Lqblok) THEN
         !     Compute starting address of data
         iadd = INfo(NPpwrd + KIadat) + npos - 1
         CALL zgtrec(Ifltab, Values(Nstart), nread, iadd, .FALSE.)

         IF (Lqual) THEN
            DO i = Nstart, ilim
               Jqual(i) = 0
            END DO
         END IF

      ELSE

         !     We have data quality flags
         !     Compute starting address of data
         iadd = INfo(NPpwrd + KIadat) + ((npos - 1) * 2)
         iread = nread * 2
         CALL zgtrec(Ifltab, BUff, iread, iadd, .FALSE.)

         DO i = 1, nread
            j = Nstart + i - 1
            k = ((i - 1) * 2) + 1
            Values(j) = BUff(k)
            IF (Lqual) THEN
               k = k + 1
               Jqual(j) = ilbuff(k)
            END IF
         END DO

      END IF

      !     Update the position of VALUES for the next record
      Nstart = Nstart + nread
   END IF

   100 IF (MLevel >= 12) WRITE(MUnit, 99005)
   99005 FORMAT(t8, "----DSS---Debug:  Exit  ZRRTSB")
   RETURN

   200 WRITE(MUnit, 99006) ist
   99006 FORMAT(/, " **** ERROR - ZRRTSB:  Unable to Uncompress Data", /, " Status:", i6, /)
   Istat = 53
   GOTO 100

END SUBROUTINE zrrtsb
