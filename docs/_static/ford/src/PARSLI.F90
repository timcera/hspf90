SUBROUTINE parsli(Cline, Maxf, Nfield, Ibf, Ief, Ilf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cline
   INTEGER, INTENT(INOUT) :: Maxf
   INTEGER, INTENT(OUT) :: Nfield
   INTEGER, INTENT(OUT), DIMENSION(*) :: Ibf
   INTEGER, INTENT(OUT), DIMENSION(*) :: Ief
   INTEGER, INTENT(OUT), DIMENSION(*) :: Ilf
   !
   ! Local variable declarations
   !
   INTEGER :: i, ilen, ipos, jpos
   EXTERNAL chrlnb
   !
   ! End of declarations
   !

   !     Parses a line, returning the beginning position, ending
   !     position, and length of each field.
   !     A field is delimited by a comma or/and a blank
   !     Will not distinguish a null or blank field
   !     (i.e., commas are treated as blanks)
   !     (e.g.,  ',,' or ', ,')
   !     The maximum number of fields (and diminsion limit
   !     of the arrays are passed in as MAXF

   !     Written by Bill Charley, HEC, June, 1989

   CALL chrlnb(Cline, ilen)
   Nfield = 0
   ipos = 0

   100 IF (Nfield < Maxf) THEN
      !     Parse for beginning of string (non-blank)
      jpos = ipos
      DO i = jpos, ilen
         ipos = ipos + 1
         IF ((Cline(ipos:ipos)/=" ") .AND. (Cline(ipos:ipos)/=",")) THEN
            Nfield = Nfield + 1
            Ibf(Nfield) = ipos
            GOTO 200
         END IF
      END DO
   END IF
   RETURN

   !     Parse for end of string (blank or comma)
   200 jpos = ipos
   DO i = jpos, ilen
      ipos = ipos + 1
      IF ((Cline(ipos:ipos) == " ") .OR. (Cline(ipos:ipos) == ",")) THEN
         Ief(Nfield) = ipos - 1
         Ilf(Nfield) = Ief(Nfield) - Ibf(Nfield) + 1
         GOTO 100
      END IF
   END DO

   !     Reached end of line
   Ief(Nfield) = ilen
   Ilf(Nfield) = Ief(Nfield) - Ibf(Nfield) + 1

END SUBROUTINE parsli
