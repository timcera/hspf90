!  ** ** CHECK FOR READS FROM DIFFERENT UNITS !!!!

SUBROUTINE zgtrec(Ifltab, Iarray, Narray, Jadd, Lsaveb)

   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: nbsize, &
         kunit, &
         kmult, &
         kfsize, &
         klock, &
         kmxrec, &
         key1, &
         key2, &
         key3, &
         khandl
   USE hec_zdssbz_state, ONLY: mxbuff, &
         ibuff, &
         jcrec, &
         jbunit, &
         jwrite, &
         jbuff, &
         jmxrec, &
         lsbuff, &
         lockbf, &
         nbsize
   USE hec_zdssnz_state, ONLY: nkey
   USE hec_zdsslz_state, ONLY: lcofil
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Iarray
   INTEGER, INTENT(IN) :: Narray
   INTEGER(KIND=INT32), INTENT(OUT) :: Jadd
   LOGICAL, INTENT(INOUT) :: Lsaveb
   !
   ! Local variable declarations
   !
   INTEGER :: i, iarrp, ibeg, iend, ihandl, isize, istat, iunit, iword, j, jsize, jstat, nword
   INTEGER(KIND=INT32) :: irec, nrec
   EXTERNAL zabort, zbdump, zgetrw, zrrec, zwrec
   !
   ! End of declarations
   !

   !     Read Logical records from the DSS file

   !     Variable Definitions:
   !         IARRAY:  array to place data read in
   !         NARRAY:  number of integer words to read
   !         NREC:    beginning record number to start read
   !         NWORD:   relative word address where data starts
   !         LSAVEB:  Flag to save records read

   !     Written by Bill Charley at HEC, 1985. Original version
   !        written by Brent Cullimore, 1981.

   !ADD C.ZDSSKZ

   !ADD C.ZDSSBZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSMZ

   !     INTEGER*6 IFLTAB(*), IARRAY(*), JADD

   !     INTEGER IFLTAB(*), IARRAY(*)

   iunit = Ifltab(KUnit)
   ihandl = Ifltab(KHandl)
   CALL zgetrw(Jadd, nrec, nword)
   istat = 0

   IF (MLevel >= 14) THEN
      WRITE(MUnit, 99001) ihandl, Jadd, nrec, nword, Narray, Ifltab(KLock), JBuff, Ifltab(KMxrec) &
            , Lsaveb
      99001 FORMAT(t12, "----DSS---Debug:  Enter ZGTREC;  Unit:", i3, /, t16, "Read Address:", i10,&
            ",  Rec:", i7, ", Word:", i4, ", Size:", i6, /, t16, "Lock:", i2, ",  JBUFF:", i3, &
            ",  MXREC:", i8, ",  Save Buff:", l2)
      WRITE(MUnit, 99002) JCrec
      WRITE(MUnit, 99003) JBunit
      WRITE(MUnit, 99004) LSbuff
      99004 FORMAT(t16, "Save Record:   ", 9L7)
      WRITE(MUnit, 99005) JWrite
      WRITE(MUnit, 99006) LOckbf
      99006 FORMAT(t16, "Lock Flags:    ", 9L7)
      WRITE(MUnit, 99007) JMxrec
      99007 FORMAT(t16, "Max File Rec:  ", 9I7)
   END IF

   !     Check Key locations against corruption

   IF ((Ifltab(KEy1)/=NKey) .OR. (Ifltab(KEy2)/=NKey) .OR. (Ifltab(KEy3)/=NKey)) GOTO 400

   IF ((iunit <= 0) .OR. (iunit > 200)) THEN
      WRITE(MUnit, 99008) iunit
      99008 FORMAT(//, " ***** ILLEGAL UNIT NUMBER FOR DSS FILE:", i9)
      CALL zabort(Ifltab, 20, "ZGTREC", iunit, Ifltab(1), "Illegal Unit")
   END IF

   !     Error out if we have received a trashed address
   IF (Jadd <= 0) GOTO 200
   IF ((Jadd - 2000 > Ifltab(KFsize)) .AND. (Ifltab(KMult) == 2)) GOTO 200

   isize = Narray

   !     Initialize pointers
   ibeg = nword
   irec = nrec
   iarrp = 0
   Loop_1_1: DO

      !     ** LOOP **
      !     Calculate pointers for this record
      jsize = NBSIZE - ibeg + 1
      iend = min0(jsize, isize) + ibeg - 1
      !     Are we done yet?
      IF (iend < ibeg) EXIT Loop_1_1
      Loop_2_2: DO

         !     Does the record need to be physically read?
         JBuff = 0
         DO i = 1, MXBUFF
            IF ((irec == JCrec(i)) .AND. (ihandl == JBunit(i))) JBuff = i
         END DO

         IF (JBuff == 0) THEN
            DO i = MXBUFF, 1, -1
               IF (.NOT.LSbuff(i)) JBuff = i
            END DO
            IF (JBuff == 0) THEN
               !     Buffers are all full, must dump them to make room!
               CALL zbdump(Ifltab, 1)
               CYCLE
            END IF

            IF (JWrite(JBuff) == 1) THEN
               IF (JCrec(JBuff) <= 0) GOTO 500
               CALL zwrec(JBunit(JBuff), JCrec(JBuff), IBuff(1, JBuff), NBSIZE, istat, jstat)
               IF (istat/=0) GOTO 500
               IF (ihandl == JBunit(JBuff)) THEN
                  IF (JCrec(JBuff) > Ifltab(KMxrec)) Ifltab(KMxrec) = JCrec(JBuff)
               END IF
               JWrite(JBuff) = 0
            END IF

            CALL zrrec(ihandl, irec, IBuff(1, JBuff), NBSIZE, istat, jstat)
            JCrec(JBuff) = irec
            JBunit(JBuff) = ihandl
            !     Check for a read error
            IF (istat > 0) GOTO 300
            !     Its ok to read an EOF on the first record
            IF (istat < 0) THEN
               IF (irec/=1) GOTO 300
               DO j = 1, NBSIZE
                  IBuff(j, JBuff) = 0
               END DO
            END IF
         END IF

         !     Transfer data into the buffer array
         DO i = ibeg, iend
            iarrp = iarrp + 1
            Iarray(iarrp) = IBuff(i, JBuff)
         END DO

         !     Calculate next record pointers
         IF (Lsaveb) LSbuff(JBuff) = .TRUE.
         irec = irec + 1
         isize = isize - (iend - ibeg + 1)
         ibeg = 1
         EXIT Loop_2_2
      END DO Loop_2_2
   END DO Loop_1_1
   !     ** END OF LOOP **

   !     Write any debug exit messages
   100 IF (MLevel >= 14) THEN
      CALL zgetrw(Ifltab(KFsize), irec, iword)
      WRITE(MUnit, 99009) Ifltab(KFsize), irec, iword
      99009 FORMAT(t12, "-----DSS---Debug:  Exit ZGTREC", /, t16, "File Size:", i9, " Words (", i7,&
            " Records,", i5, " Words)")
      WRITE(MUnit, 99002) JCrec
      WRITE(MUnit, 99003) JBunit
      WRITE(MUnit, 99005) JWrite
   END IF

   RETURN

   !     Bad address
   200 WRITE(MUnit, 99010) Jadd, Ifltab(KFsize)
   99010 FORMAT(///, " ********** DSS ******** ERROR DURING READ", /" ZGTREC, Invalid address:", &
         i14, ",  File Size:", i14, /)
   WRITE(MUnit, 99012) iunit, nrec, nword, Narray, Jadd

   jstat = Ifltab(KFsize)
   CALL zabort(Ifltab, 70, "ZGTREC", jstat, Jadd, "Bad Address")

   !     Error on read request
   300 IF (LCofil .AND. (istat < 0)) THEN
      Jadd = -1
      GOTO 100
   END IF
   WRITE(MUnit, 99011) Jadd, irec, istat, jstat
   99011 FORMAT(///, " ********* DSS ******** ERROR DURING READ", /, " ZGTREC, ADDRESS:", i9, &
         "  RECORD:", i8, "  STATUS:", 8I8)

   WRITE(MUnit, 99012) iunit, nrec, nword, Narray, Jadd

   CALL zabort(Ifltab, 30, "ZGTREC", jstat, Jadd, "Error on Read")

   400 WRITE(MUnit, 99013) Ifltab(KUnit), NKey, Ifltab(KEy1), Ifltab(KEy2), Ifltab(KEy3)
   99013 FORMAT(///, " ******** DSS: ERROR; IFLTAB HAS BECOME CORRUPT", /, &
         "  This is due to a program error (array Overwritten)", /, " UNIT =", i8, &
         "  NKEY =", i8, "  KEYS 1, 3, 5 =", 3I8, /, " Note: All keys must equal NKEY", //)

   i = Ifltab(KEy1)
   CALL zabort(Ifltab, 50, "ZGTREC", i, Ifltab(KEy1), "Corrupt Key")

   !     Error on dumping buffer
   500 WRITE(MUnit, 99014) irec, istat, jstat, JCrec
   99014 FORMAT(///, " ********* DSS ********* ERROR ON WRITE REQUEST", /, &
         " ROUTINE ZGTREC, RECORD =", i8, "  STATUS =", i8, /, "  Record Buffer: ", 8I9)

   !     WRITE (MUNIT,970) JUNIT, IREC, IWORD, NARRAY
   !970  FORMAT (' UNIT =',I8,' ORIGNAL RECORD =',I8,'  WORD =',I8,/,
   !    * '  REQUESTED SIZE =',I8,/)

   CALL zabort(Ifltab, 40, "ZGTREC", jstat, Jadd, "Write Error")
   99002 FORMAT(t16, "Current Record:", 9I7)
   99003 FORMAT(t16, "Unit:          ", 9I7)
   99005 FORMAT(t16, "Write Flags:   ", 9I7)
   99012 FORMAT(" UNIT =", i8, " RECORD =", i8, "  WORD =", i8, "  SIZE:", i8, /, " ADDRESS: ", i12)

END SUBROUTINE zgtrec
