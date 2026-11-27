SUBROUTINE parseq(Cline, Maxf, Nfield, Clettr, Ibf, Ief, Ilf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cline
   INTEGER, INTENT(INOUT) :: Maxf
   INTEGER, INTENT(OUT) :: Nfield
   CHARACTER(1), INTENT(OUT), DIMENSION(*) :: Clettr
   INTEGER, INTENT(OUT), DIMENSION(*) :: Ibf
   INTEGER, INTENT(OUT), DIMENSION(*) :: Ief
   INTEGER, INTENT(OUT), DIMENSION(*) :: Ilf
   !
   ! Local variable declarations
   !
   INTEGER :: ilen, ipos, j, k, n, npos
   INTEGER, EXTERNAL :: iscan
   EXTERNAL chrlnb
   !
   ! End of declarations
   !

   !     Parses a line for equal signs, returning the beginning position,
   !     ending position, and length of each field.
   !     A field is delimited by a comma or a blank and a new field
   !     (which is established by an equal sign).
   !     The maximum number of fields (and diminsion limit
   !     of the arrays are passed in as MAXF

   !     Written by Bill Charley, HEC, September, 1989

   CALL chrlnb(Cline, ilen)
   Nfield = 0
   ipos = 2
   Loop_1_1: DO

      IF (Nfield < Maxf) THEN
         !     Parse for beginning of string (non-blank)
         j = ilen - ipos + 1
         n = iscan(Cline, ipos, j, "=", 1, 1, k)
         IF (n/=0) THEN
            Nfield = Nfield + 1
            Ibf(Nfield) = n + 1
            npos = n - 1
            IF ((Cline(npos:npos) == " ") .AND. ((n - 2) > 0)) npos = n - 2
            Clettr(Nfield) = Cline(npos:npos)
            IF (npos > 1) THEN
               npos = npos - 1
               IF ((Cline(npos:npos)/=" ") .AND. (Cline(npos:npos)/=",")) Clettr(Nfield) = " "
            END IF
            ipos = n + 1

            IF (ipos > ilen) THEN
               Ief(Nfield) = Ibf(Nfield)
               Ilf(Nfield) = 0
               EXIT Loop_1_1
            END IF

            !     Parse for end of string (blank or comma)
            j = ilen - ipos + 1
            n = iscan(Cline, ipos, j, ",=", 1, 2, k)
            IF (n == 0) THEN
               Ief(Nfield) = ilen
               Ilf(Nfield) = Ief(Nfield) - Ibf(Nfield) + 1
            ELSE
               IF (k == 2) THEN
                  j = n - 2
                  n = iscan(Cline, j, 2 - n, ", ", 1, 2, k)
               END IF
               Ief(Nfield) = n - 1
               Ilf(Nfield) = Ief(Nfield) - Ibf(Nfield) + 1
               ipos = n
               CYCLE
            END IF
         END IF
      END IF
      EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE parseq
