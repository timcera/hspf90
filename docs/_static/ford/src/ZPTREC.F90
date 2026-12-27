SUBROUTINE zptrec(Ifltab, Iarray, Narray, Jadd, Lsaveb)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: nbsize, &
         kunit, &
         kfsize, &
         klock, &
         kreado, &
         kmxrec, &
         kbsadd, &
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
   USE hec_zdssnz_state, ONLY: nkey, &
         jeoffl
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iarray
   INTEGER, INTENT(IN) :: Narray
   INTEGER(KIND=INT32), INTENT(IN) :: Jadd
   LOGICAL, INTENT(INOUT) :: Lsaveb
   !
   ! Local variable declarations
   !
   INTEGER :: i, iarrp, ibeg, iend, ihandl, istat, itemp, iunit, iword, j, jstat, nword
   INTEGER(KIND=INT32) :: iadd, irec, isize, jsize, nadd, nrec
   LOGICAL :: latend, leoffl, lfill
   INTEGER, SAVE :: nreado
   EXTERNAL zabort, zgetad, zgetrw, zrrec, zwrec
   !
   ! End of declarations
   !

   !     Write Logical Records to the DSS File

   !     Vairable Definitions:
   !         IARRAY: Data array to store
   !         NARRAY: Number of (integer) words in data
   !         NREC:   Beginning record number of where to
   !                 store this data
   !         NWORD:  Relative word address (in NREC) where
   !                 this data starts
   !         LSAVEB:  Flag indicating if this record should be saved
   !     If NARRAY is:
   !       - Less than zero write ABS(NARRAY) of first
   !         value in IARRAY to disk (fill option)

   !     Written by Bill Charley at HEC, 1985. Original version
   !        written by Brent Cullimore, 1981.

   !ADD C.ZDSSKZ

   !ADD C.ZDSSBZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSMZ

   !     INTEGER*6 IFLTAB(*), IARRAY(*), JADD, IADD, ISIZE, JSIZE, NADD

   !     INTEGER IFLTAB(*), IARRAY(*)

   DATA nreado/0/

   istat = 0
   iunit = Ifltab(KUnit)
   ihandl = Ifltab(KHandl)
   CALL zgetrw(Jadd, nrec, nword)

   IF (MLevel >= 14) THEN
      WRITE(MUnit, 99001) ihandl, Jadd, nrec, nword, Narray, Ifltab(KLock), JBuff, Ifltab(KMxrec) &
            , Lsaveb
      99001 FORMAT(t12, "----DSS---Debug:  Enter ZPTREC;  Unit:", i3, /, t16, "Write Address:", i9,&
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

   !     Check KEY locations to insure that IFLTAB is not corrupt

   IF ((Ifltab(KEy1)/=NKey) .OR. (Ifltab(KEy2)/=NKey) .OR. (Ifltab(KEy3)/=NKey)) GOTO 600

   IF ((iunit <= 0) .OR. (iunit > 200)) THEN
      WRITE(MUnit, 99008) iunit
      99008 FORMAT(//, " ***** ILLEGAL UNIT NUMBER FOR DSS FILE:", i9)
      CALL zabort(Ifltab, 20, "ZPTREC", iunit, Ifltab(1), "Illegal Unit")
   END IF

   IF (Ifltab(KReado) == 1) THEN
      WRITE(MUnit, 99009) iunit
      99009 FORMAT(t3, "-----DSS---ZPTREC;  Unit", i4, ":  File has been", &
            " Placed in a Read Access Only Mode")
      nreado = nreado + 1
      IF (nreado >= 40) THEN
         WRITE(MUnit, *) " *** Excess Write with Read Only Errors ***"
         CALL zabort(Ifltab, 130, "ZPTREC", iunit, Ifltab(1), "Excess Read Only Errors")
      END IF
      GOTO 300
   END IF

   !     Error out if we have received a trashed address
   IF (Jadd <= 0) THEN

      !     Bad address
      WRITE(MUnit, 99010) Jadd, Ifltab(KFsize)
      99010 FORMAT(///, " ********** DSS ******** ERROR DURING READ", / &
            " ZPTREC, Invalid address:", &
            i14, ",  File Size:", i14, /)
      WRITE(MUnit, 99015) iunit, irec, nword, Narray

      jstat = Ifltab(KFsize)
      CALL zabort(Ifltab, 70, "ZPTREC", jstat, Jadd, "Bad Address")
      GOTO 400
   ELSE
      !     IF (JADD-2000.GT.IFLTAB(KFSIZE)) GO TO 910

      !     Initialize Pointers
      irec = nrec
      ibeg = nword
      isize = Narray
      iarrp = 0

      !     Is this a request to write out an array of zeros?
      IF (Narray < 0) THEN
         lfill = .TRUE.
         !     For machines with less than INT*4, pass the size in the data
         !     location (can be a large number) if narray is set to -1 as a flag
         IF (Narray == -1) THEN
            isize = Iarray(1)
            IF (isize < 0) isize = -isize
            Iarray(1) = 0
         ELSE
            isize = abs(Narray)
         END IF
      ELSE
         lfill = .FALSE.
      END IF

      jsize = isize

      !     ** LOOP **
      leoffl = .FALSE.
   END IF
   !     Calcualte pointers for this record (equiv. to MIN function)
   100 itemp = NBSIZE - ibeg + 1
   IF (itemp < isize) THEN
      iend = itemp + ibeg - 1
   ELSE
      iend = isize + ibeg - 1
   END IF

   !     See if we are writing at the end of the file
   latend = .FALSE.
   CALL zgetad(iadd, irec, iend)
   IF (iadd >= Ifltab(KBsadd)) latend = .TRUE.

   !     Does this record need to be read first?
   200 JBuff = 0
   DO i = 1, MXBUFF
      IF ((irec == JCrec(i)) .AND. (ihandl == JBunit(i))) JBuff = i
   END DO

   IF (JBuff == 0) THEN
      DO i = MXBUFF, 1, -1
         IF (.NOT.LSbuff(i)) JBuff = i
      END DO

      !     If all buffers are in a save, use the lowest one that
      !     is at the end of the file
      IF (JBuff == 0) THEN
         DO i = MXBUFF, 1, -1
            IF (JCrec(i) > Ifltab(KMxrec)) JBuff = i
         END DO
      END IF

      !     If still no buffers available, use the last one
      IF (JBuff == 0) JBuff = MXBUFF

      !     Does the current buffer need to be written first?
      IF (JWrite(JBuff) == 1) THEN
         !     Yes - write the buffer
         IF (JCrec(JBuff) <= 0) GOTO 500

         !     Does a prior record have to be written first to keep the file
         !     in order?  (We can't write record 23 if record 22 has not been
         !     written yet.)
         IF (JCrec(JBuff) > (JMxrec(JBuff) + 1)) THEN
            DO i = 1, MXBUFF
               IF ((JCrec(i) > JMxrec(JBuff)) .AND. (JWrite(i) > 0)) THEN
                  CALL zwrec(JBunit(i), JCrec(i), IBuff(1, i), NBSIZE, istat, jstat)
                  IF (istat/=0) GOTO 500
                  JWrite(i) = 0
                  IF (Ifltab(KHandl) == JBunit(i)) THEN
                     IF (JCrec(i) > Ifltab(KMxrec)) Ifltab(KMxrec) = JCrec(i)
                  END IF
               END IF
            END DO
         END IF

         !     Did we just write the buffer?
         IF (JWrite(JBuff) == 1) THEN
            CALL zwrec(JBunit(JBuff), JCrec(JBuff), IBuff(1, JBuff), NBSIZE, istat, jstat)
            IF (istat/=0) GOTO 500
            JWrite(JBuff) = 0
            IF (Ifltab(KHandl) == JBunit(JBuff)) THEN
               IF (JCrec(JBuff) > Ifltab(KMxrec)) Ifltab(KMxrec) = JCrec(JBuff)
            END IF
         END IF
      END IF
   END IF

   IF (MLevel >= 11) WRITE(MUnit, 99011) irec, JBuff, latend
   99011 FORMAT(t5, "----ZPTREC, Record:", i7, "  JBUFF:", i3, "  LATEND:", l2)

   !     Do we need to read the record from the file?
   IF ((irec/=JCrec(JBuff)) .OR. (ihandl/=JBunit(JBuff))) THEN
      IF (.NOT.(latend .AND. (ibeg == 1))) THEN
         !     Don't read record if the entire record is to be re-written
         IF ((ibeg/=1) .OR. (iend/=NBSIZE)) THEN
            CALL zrrec(ihandl, irec, IBuff(1, JBuff), NBSIZE, istat, jstat)
            !     Check for an error on the Physical read
            IF (istat > 0) GOTO 400
         END IF
         !     This record is at the end of the file.
         !     Should the last part of the array be zeroed?
      ELSE IF (iend < NBSIZE) THEN
         j = iend + 1
         !     Set the word after the very last one in the file
         !     to the end of file flag.
         CALL zgetad(nadd, irec, j)
         IF (nadd >= Ifltab(KFsize)) THEN
            IBuff(j, JBuff) = JEoffl
            j = j + 1
         END IF
         !     "Zero out" the remainder of the buffer
         IF (j <= NBSIZE) THEN
            IF (MLevel >= 14) WRITE(MUnit, 99012) irec, j, NBSIZE
            99012 FORMAT(t5, "---ZPTREC;  Zeroing Rec:", i7, ", From:", i4, ", To:", i4)
            DO i = j, NBSIZE
               IBuff(i, JBuff) = 0
            END DO
         END IF
      END IF
   END IF

   !     Update pointers
   JWrite(JBuff) = 1
   JCrec(JBuff) = irec
   JBunit(JBuff) = ihandl
   JMxrec(JBuff) = Ifltab(KMxrec)
   IF (Lsaveb) LSbuff(JBuff) = .TRUE.

   !     If only an end of file flag was put in the beginning of a new
   !     record after the last word in the file, exit.
   IF (.NOT.(leoffl)) THEN

      !     Transfer the input data into the buffer array
      IF (lfill) THEN
         !     If we are writing a filled array (e.g., all zeros), set the array
         DO i = ibeg, iend
            IBuff(i, JBuff) = Iarray(1)
         END DO
      ELSE
         DO i = ibeg, iend
            iarrp = iarrp + 1
            IBuff(i, JBuff) = Iarray(iarrp)
         END DO
      END IF

      !     Calculate next record pointers
      isize = isize - (iend - ibeg + 1)
      ibeg = 1

      !     Are we done?
      IF (isize <= 0) THEN
         !     Make sure the actual ending location of the file is saved
         iadd = Jadd + jsize
         IF (iadd >= Ifltab(KBsadd)) THEN
            !     Save the ending location
            Ifltab(KBsadd) = iadd
            !     Does the end of the file end on a record boundary (and we are
            !     writting at the end of the file)?
            IF (iend == NBSIZE) THEN
               !     Yes.  Put an end of file flag at the beginning of the next
               !     (new) record before leaving.
               irec = irec + 1
               iend = 0
               leoffl = .TRUE.
               GOTO 200
            END IF
         END IF
         !     ISIZE is less than zero, exit.
         GOTO 300
      END IF

      irec = irec + 1
      GOTO 100
   END IF
   !     ** END OF LOOP **

   !     Write any Debug exit messages
   300 IF (MLevel >= 14) THEN
      CALL zgetrw(Ifltab(KFsize), irec, iword)
      WRITE(MUnit, 99013) Ifltab(KFsize), irec, iword
      99013 FORMAT(t12, "-----DSS---Debug:  Exit ZPTREC", /, t16, "File Size:", i9, " Words (", i7,&
            " Records,", i5, " Words)")
      WRITE(MUnit, 99002) JCrec
      WRITE(MUnit, 99003) JBunit
      WRITE(MUnit, 99005) JWrite
   END IF

   RETURN

   !     ERROR ON READ REQUEST
   400 WRITE(MUnit, 99014) Jadd, irec, istat, jstat
   99014 FORMAT(///, " ********* DSS ******** ERROR ON WRITE/READ REQUEST", /, &
         " ZPTREC, ADDRESS:", &
         i9, "  RECORD:", i8, "  STATUS:", 8I8)

   WRITE(MUnit, 99015) iunit, irec, nword, Narray

   CALL zabort(Ifltab, 30, "ZPTREC", jstat, Jadd, "Error on Read")

   !     ERROR ON WRITE REQUEST
   !     Test to see if the file execeeded disk space limits
   ! ****DO SIMILAR ON PC !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
   !     IF ((ISTAT.EQ.7340032).AND.(JSTAT.EQ.8126464)) THEN
   !     CALL ZINQIR (IFLTAB, 'NAME', CNAME, I)
   !     CALL ZERROR (IFLTAB, 41, 'ZPTREC', JSTAT, IFLTAB(KFSIZE), CNAME,
   !    * I, ' ', 1)
   !     ENDIF

   !     No - some other error
   500 WRITE(MUnit, 99016) iunit, irec, istat, jstat, JCrec
   99016 FORMAT(///, " ********* DSS ********* ERROR ON WRITE REQUEST", /, &
         " ROUTINE ZPTREC, Unit and Record:", 2I10, "  Status:", i8, /, "  Record Buffer: ", &
         8I9)

   CALL zabort(Ifltab, 40, "ZPTREC", jstat, Jadd, "Write Error")

   600 WRITE(MUnit, 99017) Ifltab(KUnit), NKey, Ifltab(KEy1), Ifltab(KEy2), Ifltab(KEy3)
   99017 FORMAT(///, " ******** DSS: ERROR; IFLTAB HAS BECOME CORRUPT", /, &
         "  This is due to a program error (array overwritten)", /, " UNIT =", i4, &
         "  NKEY =", i8, "  KEYS 1, 2, 3 =", 3I8, /, " Note: All keys must equal NKEY", //)

   i = Ifltab(KEy1)
   CALL zabort(Ifltab, 50, "ZPTREC", i, Ifltab(KEy1), "Corrupt Key")
   99002 FORMAT(t16, "Current Record:", 9I7)
   99003 FORMAT(t16, "Unit:          ", 9I7)
   99005 FORMAT(t16, "Write Flags:   ", 9I7)
   99015 FORMAT(" UNIT =", i8, " RECORD =", i8, "  WORD =", i8, "  SIZE:", i8)

END SUBROUTINE zptrec
