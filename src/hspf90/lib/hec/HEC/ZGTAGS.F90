SUBROUTINE zgtags(Ifltab, Cline, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdssnz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Ifltab
   CHARACTER(*), INTENT(OUT) :: Cline
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, iloc, inumb, ipart, ipos
   INTEGER(KIND=INT32) :: iadd
   EXTERNAL zgtrec
   !
   ! End of declarations
   !

   !     Gets the current tag scheme and places it in CLINE
   !     If no tag scheme is set, ISTAT is returned as -1.

   !     Written by Bill Charley at HEC, 1990

   !     INTEGER*6 IFLTAB(*), IADD

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   Cline = " "
   Istat = 0

   !     Get the permanent section of the file
   iadd = 1
   CALL zgtrec(Ifltab, Ifltab(KPerm), NPerm, iadd, .FALSE.)

   !     Is a scheme set?
   IF (Ifltab(KTags) == 0) THEN

      Istat = -1
   ELSE

      ipos = 0

      !     Loop through, getting each part character and location
      Loop_1_1: DO i = 1, 8

         iloc = ((i - 1) * 2) + KTags
         ipart = Ifltab(iloc)

         !     If this value is zero, we are done
         IF (ipart == 0) EXIT Loop_1_1
         !     Put a comma after the proceeding value
         IF (i > 1) THEN
            ipos = ipos + 1
            Cline(ipos:ipos) = ","
         END IF

         ipos = ipos + 1
         !     If IPART is > 32, it is a part letter
         IF (ipart >= 32) THEN
            Cline(ipos:ipos) = char(ipart)

         ELSE

            !     If it is less than zero, it is a flag to parse the part
            !     e.g., for "FLOW-RES OUT", get the "R"
            IF (ipart < 0) THEN
               Cline(ipos:ipos) = "_"
               ipart = abs(ipart)
               ipos = ipos + 1
            END IF

            !     Get the position within the part
            Cline(ipos:ipos) = char(ipart + 64)
            ipos = ipos + 1
            inumb = Ifltab(iloc + 1)

            IF (inumb < 10) THEN
               WRITE(Cline(ipos:ipos), "(I1)") inumb
            ELSE
               WRITE(Cline(ipos:ipos + 1), "(I2)") inumb
               ipos = ipos + 1
            END IF

         END IF

      END DO Loop_1_1
   END IF

   RETURN

END SUBROUTINE zgtags
