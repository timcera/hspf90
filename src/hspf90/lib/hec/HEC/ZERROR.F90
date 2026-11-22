SUBROUTINE zerror(Ifltab, Jerr, Csub, Istat, Iadd, Cstr1, Nstr1, Cstr2, Nstr2)

   USE iso_fortran_env, ONLY:INT32
   IMPLICIT NONE
   INCLUDE 'ZDSSKZ.H'
   INCLUDE 'ZDSSNZ.H'
   INCLUDE 'ZDSSMZ.H'
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   INTEGER, INTENT(IN) :: Jerr
   CHARACTER(6), INTENT(INOUT) :: Csub
   INTEGER :: Istat
   INTEGER(KIND=INT32), INTENT(INOUT) :: Iadd
   CHARACTER(*), INTENT(IN) :: Cstr1
   INTEGER, INTENT(IN) :: Nstr1
   CHARACTER(*), INTENT(IN) :: Cstr2
   INTEGER, INTENT(IN) :: Nstr2
   !
   ! Local variable declarations
   !
   INTEGER :: ierr, n1, n2
   EXTERNAL zabort
   !
   ! End of declarations
   !

   !     Prints out error messages, then aborts via ZABORT.
   !     Designed to handle errors common to several subroutines.
   !     Written by Bill Charley, HEC, Feb 1990.

   !     INTEGER*6 IFLTAB(*), IADD

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSMZ

   ierr = Jerr

   IF (Jerr == 5) THEN

      !     Unopened file, or Invalid IFLTAB array (or, possibly
      !     a corrupt IFLTAB array)
      IF ((Ifltab(1) < 4) .OR. (Ifltab(1) > 8)) THEN
         WRITE(MUnit, 99001) Ifltab(1), Csub
         99001 FORMAT(/, " -----DSS***  Error:  DSS File Not Opened, or ", "Invalid IFLTAB" // &
               " Array ***", &
               & /, " IFLTAB(1):", i7, ",   Called from Subroutine ", a, /)
         ierr = 70
      ELSE
         WRITE(MUnit, 99002) Ifltab(1), Csub
         99002 FORMAT(/, " -----DSS***  Error:  Incorrect DSS Version ", /, " Version:", i7, &
               &",   Called from Subroutine ", a, /)
         ierr = 300
      END IF

   ELSE IF (Jerr == 11) THEN

      n1 = min(len(Cstr1), Nstr1)
      n2 = min(len(Cstr2), Nstr2)
      IF (n2 <= 0) n2 = 1
      IF (n1 <= 0) n1 = 1
      WRITE(MUnit, 99003) Cstr1(1:n1), Nstr1, Nstr2, Cstr2(1:n2)
      99003 FORMAT(/, " -----DSS***  Error:  DSS Data Base File is Damaged", " ***", /, &
            &" A file pointer points to an invalid data area.", /, " Record: ", a, /, &
            &" Squeeze the file with DSSUTL to recover file"/, " Pathname Length supplied:", i4, &
            &"  Read from file:", i8, /, " Pathname read: ", a, /)
      CALL zabort(Ifltab, ierr, Csub, Istat, Iadd, "Damaged File")

   ELSE IF (Jerr == 41) THEN

      !     WRITE (MUNIT, 80) CSTR1
      !80   FORMAT (///,' ********** DSS  Error:  Disk Space',
      !    * ' Exceeded  **********',/,
      !    * ' Either the Owner of this File has no Disk Space Left,',/,
      !    * ' or there is not enough Disk Space left on the disk pack,',/,
      !    * ' or the file has reached the Maximum Size set by the System.',/
      !    * /,' File: ',A)
      !     WRITE (MUNIT, 81)
      !81   FORMAT (/' Please Contact Your System Manager to Resolve',
      !    * ' this problem.',/,' (You may need to Squeeze this file',
      !    * ' with DSSUTL',/,' after the problem has been resolved.)',//)
      !     CALL ZABORT (IFLTAB, 41, CSUB, ISTAT, IADD, 'Disk Space Exceeded')

   ELSE IF (Jerr == 100) THEN

      WRITE(MUnit, 99004)
      99004 FORMAT(/, " -----DSS***  Error:  DSS Data Base File is Damaged", " ***", /, &
            &" An invalid value was found in the main section of", " the file.", /, &
            &" Squeeze the file with DSSUTL to recover file"/)
      CALL zabort(Ifltab, ierr, Csub, 0, Iadd, "Bad KTABLE value")

   END IF

   CALL zabort(Ifltab, ierr, Csub, Istat, Iadd, " ")

END SUBROUTINE zerror
