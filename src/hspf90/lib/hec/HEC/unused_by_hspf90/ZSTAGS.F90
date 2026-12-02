SUBROUTINE zstags(Ifltab, Cline, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdssnz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cline
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, idelm, iloc, jpos, nfield
   INTEGER, DIMENSION(8) :: ibf, ief, ilf, ipart, ipos
   INTEGER(KIND=INT32), EXTERNAL :: intgr
   INTEGER(KIND=INT32) :: nadd
   EXTERNAL parsli, zerror, zmultu, zptrec
   !
   ! End of declarations
   !

   !     Sets the record tag scheme permanently for a file.
   !     Cline should contain up to 8 portions identifying
   !     the part character or a character for the tag.
   !     A part character is identified by a part letter (A,B,C,D,E, or F),
   !     followed by the number of the letter in that part.  For example,
   !     the second letter of part B would be B2.
   !     A single character will be used if no number follows (e.g., '-')
   !     An example CLINE might be:
   !        B1,B2,B3,B4,-,C1,F1

   !     Written by Bill Charley at HEC, 1990

   !     INTEGER*6 IFLTAB(*), NADD

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZSTAGS", 0, Ifltab, " ", 0, " ", 0)

   !     Clear arrays
   DO i = 1, 8
      ipart(i) = 0
      ipos(i) = 0
   END DO

   !     Parse CLINE
   CALL parsli(Cline, 8, nfield, ibf, ief, ilf)

   IF (nfield > 0) THEN
      DO i = 1, nfield
         jpos = ibf(i)
         IF (ilf(i) >= 2) THEN
            IF (Cline(jpos:jpos) == "_") THEN
               idelm = -1
               jpos = jpos + 1
            ELSE
               idelm = 1
            END IF

            ipart(i) = ichar(Cline(jpos:jpos)) - 64
            IF ((ipart(i) < 1) .OR. (ipart(i) > 6)) GOTO 200
            ipos(i) = intgr(Cline(jpos:), 2, ief(i) - jpos, Istat)
            IF (Istat/=0) GOTO 200
            IF ((ipos(i) < 1) .OR. (ipos(i) > 32)) GOTO 200
            ipart(i) = ipart(i) * idelm
         ELSE
            ipart(i) = ichar(Cline(jpos:jpos))
            IF ((ipart(i) < 32) .OR. (ipart(i) > 126)) GOTO 200
         END IF
      END DO
      !     Clear tag scheme settings (done by loop at statement 20)
   END IF

   !     Now store this information in the permanent section of the file
   !     Get the permanent section and lock the file
   CALL zmultu(Ifltab, .TRUE.)

   DO i = 1, 8
      iloc = ((i - 1) * 2) + KTags
      Ifltab(iloc) = ipart(i)
      Ifltab(iloc + 1) = ipos(i)
   END DO

   nadd = 1
   CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .FALSE.)

   !     Release the file and dump the buffer
   CALL zmultu(Ifltab, .FALSE.)

   100 RETURN

   200 Istat = -1
   GOTO 100

END SUBROUTINE zstags
