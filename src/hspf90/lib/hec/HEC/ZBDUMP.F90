SUBROUTINE zbdump(Ifltab, Ibgbuf)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: nbsize, &
         kunit, &
         kmxrec, &
         khandl
   USE hec_zdssbz_state, ONLY: mxbuff, &
         ibuff, &
         jcrec, &
         jbunit, &
         jwrite, &
         jmxrec, &
         lsbuff, &
         lockbf, &
         nbsize
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   INTEGER, INTENT(IN) :: Ibgbuf
   !
   ! Local variable declarations
   !
   INTEGER :: i, istat, jstat, minbuf
   INTEGER(KIND=INT32) :: k
   EXTERNAL zabort, zwrec
   !
   ! End of declarations
   !

   !     Dump all data in the buffers to disk,
   !     then set the buffers as clear

   !     Written by Bill Charley at HEC, 1989

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)
   !     CHARACTER CNAME*30

   !ADD C.ZDSSKZ

   !ADD C.ZDSSBZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 10) WRITE(MUnit, 99001) Ifltab(KUnit), Ifltab(KHandl), Ibgbuf, Ifltab(KMxrec)
   99001 FORMAT(t5, "-----DSS---ZBDUMP:  Dump Buffers for unit:", i4, ",  Handle:", i4, /, t10, &
         "Min Buffer:", i4, ",  Max Record:", i6)
   IF (MLevel >= 12) THEN
      WRITE(MUnit, 99002) JCrec
      99002 FORMAT(t16, "Current Record:", 9I7)
      WRITE(MUnit, 99003) JBunit
      99003 FORMAT(t16, "Unit:          ", 9I7)
      WRITE(MUnit, 99004) LSbuff
      99004 FORMAT(t16, "Save Record:   ", 9L7)
      WRITE(MUnit, 99005) JWrite
      99005 FORMAT(t16, "Write Flags:   ", 9I7)
      WRITE(MUnit, 99006) LOckbf
      99006 FORMAT(t16, "Lock Flags:    ", 9L7)
      WRITE(MUnit, 99007) JMxrec
      99007 FORMAT(t16, "Max File Rec:  ", 9I7)
   END IF

   IF ((Ibgbuf < 0) .OR. (Ibgbuf > MXBUFF)) THEN
      WRITE(MUnit, *) "ZBDUMP:  Illegal Arguments", Ibgbuf
      minbuf = 1
   ELSE
      minbuf = Ibgbuf
      IF (minbuf == 0) minbuf = 1
   END IF

   !     Write those buffers that are at the end of the file, in
   !     forward order (e.g., need to write rec 9 before rec 10).
   DO i = 1, MXBUFF
      IF ((JCrec(i) > 0) .AND. (JWrite(i) > 0)) THEN
         IF (JCrec(i) > JMxrec(i)) THEN
            !     Is there a write lock set for this buffer?
            IF (LOckbf(i)) CYCLE
            CALL zwrec(JBunit(i), JCrec(i), IBuff(1, i), NBSIZE, istat, jstat)
            !     Check for a write error
            IF (istat/=0) GOTO 100
            JWrite(i) = 0
            IF (i >= minbuf) THEN
               LSbuff(i) = .FALSE.
               IF (Ifltab(KHandl) == JBunit(i)) THEN
                  IF (JCrec(i) > Ifltab(KMxrec)) Ifltab(KMxrec) = JCrec(i)
               END IF
               JCrec(i) = -1
            END IF
         END IF
      END IF
   END DO

   IF (MLevel >= 10) WRITE(MUnit, *) "After Statement 120"

   !     Now that the end of the file has been written, store the
   !     root (permanent) record (containing the file size)
   DO i = 1, MXBUFF
      IF ((JCrec(i) == 1) .AND. (JWrite(i) > 0)) THEN
         !     Is there a write lock set for this buffer?
         IF (LOckbf(i)) CYCLE
         CALL zwrec(JBunit(i), JCrec(i), IBuff(1, i), NBSIZE, istat, jstat)
         !     Check for a write error
         IF (istat/=0) GOTO 100
         JWrite(i) = 0
         IF (i >= minbuf) THEN
            LSbuff(i) = .FALSE.
            JCrec(i) = -1
         END IF
      END IF
   END DO

   IF (MLevel >= 10) WRITE(MUnit, *) "After Statement 140"

   !     Also, if one record directly follows another (9 and 10),
   !     write them in order for speed, since we probably don't need
   !     to worry about addresses.
   DO i = 1, MXBUFF - 1
      IF ((JCrec(i) > 0) .AND. (JWrite(i) > 0)) THEN
         IF ((JCrec(i + 1) > 0) .AND. (JWrite(i + 1) > 0)) THEN
            k = JCrec(i) + 1
            IF ((JCrec(i + 1) == k) .AND. (JBunit(i) == JBunit(i + 1))) THEN
               IF (k > 10) THEN
                  CALL zwrec(JBunit(i), JCrec(i), IBuff(1, i), NBSIZE, istat, jstat)
                  !     Check for a write error
                  IF (istat/=0) GOTO 100
                  JWrite(i) = 0
                  IF (i >= minbuf) THEN
                     LSbuff(i) = .FALSE.
                     JCrec(i) = -1
                  END IF
               END IF
            END IF
         END IF
      END IF
   END DO

   IF (MLevel >= 10) WRITE(MUnit, *) "After Statement 160"

   !     Now write all other buffers to disk, in reverse order
   !     so that if a crash occurs during the write, no pointers
   !     will be written pointing to a spot beyond the physical end
   !     of the file
   DO i = MXBUFF, 1, -1
      IF (LOckbf(i)) CYCLE
      IF ((JCrec(i) > 0) .AND. (JWrite(i) > 0)) THEN
         !     Is there a write lock set for this buffer?
         CALL zwrec(JBunit(i), JCrec(i), IBuff(1, i), NBSIZE, istat, jstat)
         !     Check for a write error
         IF (istat/=0) GOTO 100
         JWrite(i) = 0
      END IF
      IF (i >= minbuf) THEN
         LSbuff(i) = .FALSE.
         JCrec(i) = -1
      END IF
   END DO

   IF (MLevel >= 10) WRITE(MUnit, 99008)
   99008 FORMAT(t5, "-----DSS---ZBDUMP:  Exit")

   RETURN

   !     ERROR ON WRITE REQUEST
   !  NEED TO DO SIMILAR THING ON PC (SEE DSSUTL) !!!!!!!!!!!!!!!
   !     Test to see if the file execeeded disk space limits
   !     IF ((ISTAT.EQ.7340032).AND.(JSTAT.EQ.8126464)) THEN
   !     CALL ZINQIR (IFLTAB, 'NAME', CNAME, I)
   !     CALL ZERROR (IFLTAB, 41, 'ZBDUMP', JSTAT, IFLTAB(KFSIZE), CNAME,
   !    * I, ' ', 1)
   !     ENDIF

   !     No - some other error
   100 WRITE(MUnit, 99009) Ifltab(KUnit), JCrec(i), istat, jstat, JCrec
   99009 FORMAT(///, " ********* DSS ********* ERROR ON WRITE REQUEST", /, &
         " ROUTINE ZBDUMP, UNIT, RECORD =", 2I8, "  STATUS =", 2I8, /, "  Current Records: ", &
         8I8)

   Ifltab(1) = JCrec(i)
   CALL zabort(Ifltab, 40, "ZBDUMP", jstat, Ifltab(1), " ")

END SUBROUTINE zbdump
