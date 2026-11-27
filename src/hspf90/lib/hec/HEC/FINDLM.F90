SUBROUTINE findlm(Ca, Ka, Na, Nf, Ibf, Ilf, Idt, Idp, Itbl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Ca
   INTEGER, INTENT(IN) :: Ka
   INTEGER, INTENT(IN) :: Na
   INTEGER, INTENT(OUT) :: Nf
   INTEGER, INTENT(OUT), DIMENSION(*) :: Ibf
   INTEGER, INTENT(OUT), DIMENSION(*) :: Ilf
   INTEGER, INTENT(OUT), DIMENSION(*) :: Idt
   INTEGER, INTENT(OUT), DIMENSION(*) :: Idp
   INTEGER, INTENT(IN), DIMENSION(-1:126) :: Itbl
   !
   ! Local variable declarations
   !
   INTEGER :: i, ich, iend, il, ilnd, isng, itemp, ival, jval, k, maxf
   EXTERNAL setdlm
   !
   ! End of declarations
   !

   !      FIND DELIMITER SEARCHES THROUGH A CHARACTER STRING
   !     AND LOCATES THE POSITIONS AND LENGTHS OF FIELDS ENDED BY GIVEN
   !     DELIMITERS AND SPECIFIES THE ENDING DELIMITER.  DELIMITERS ARE
   !     SPECIFIED BY CALLING SETDLM.  DEFAULT VALUES ARE SET IF SETDLM
   !     NOT CALLED.

   !             CA -  ARRAY CONTAINING CHARACTER STRING TO BE SEARCHED.
   !             KA -  CHARACTER POSITION IN IA AT WHICH TO BEGIN.
   !             NA -  NUMBER OF CHARACTERS TO BE SEARCHED.
   !             NF -  VARRIABLE RETURNING WITH THE NUMBER OF FIELDS FOUND.
   !             IBF - ARRAY RETURNED WITH THE CHARACTER POSITION OF THE
   !                   BEGINNING OF FIELD I (I=1,NF).
   !             ILF -  ARRAY RETURNED WITH THE LENGTH OF FIELD I.
   !             IDT - ARRAY RETURNED WITH THE ENDING DELIMITER TYPE.
   !             IDP - ARRAY RETURNED WITH THE ENDING DELIMITER POSITION.

   !     REMARKS - USER MUST DIMENSION ARRAYS IBF, ILF, IDT, AND IDP
   !               TO THE MAX NUMBER OF FIELDS EXPECTED, AND CA
   !               TO THE STRING LENGTH.

   !     IF SETDLM HAS NOT BEEN CALLED PREVIOUSLY, SET DEFAULT VALUES

   IF (Itbl(-1)/=-7456) CALL setdlm(0, Ca, i, i, Itbl)

   !     INITALIZE VARIABLES

   IF (Nf < 0) THEN
      maxf = abs(Nf)
   ELSE
      maxf = 500
   END IF

   iend = 0
   Nf = 0
   il = Ka + Na
   k = Ka - 1

   !      LOOK FOR FIRST NON-DELIMITER IN FIELD

   100 k = k + 1
   IF (k == il) RETURN
   200 ich = ichar(Ca(k:k))
   !     ICH = IEB2AS (ICH)
   ival = Itbl(ich)
   itemp = (ival / 100) + 1
   SELECT CASE (itemp)
   CASE (1)
      GOTO 300
   CASE (2)
   CASE (3)
      GOTO 100
   CASE (4)
      GOTO 500
   END SELECT

   !     DELIMETER SHOWS FIELD LENGTH = 0

   Nf = Nf + 1
   IF (Nf > maxf) THEN

      !     MAX FIELDS REACHED
      Nf = maxf
      RETURN
   ELSE
      Ilf(Nf) = 0
      Ibf(Nf) = k
      Idt(Nf) = 1
      ival = Itbl(ich)
      Idp(Nf) = ival - 100
      GOTO 100
   END IF

   !     FIRST CHARACTER ENCOUNTERED IS A NON DELIMITER
   !     START FIELD, AND FIND END

   300 Nf = Nf + 1
   IF (Nf > maxf) THEN
      Nf = maxf
      RETURN
   ELSE
      Ibf(Nf) = k
      Loop_1_1: DO
         k = k + 1
         IF (k == il) GOTO 700
         ich = ichar(Ca(k:k))
         !     ICH = IEB2AS (ICH)
         ival = Itbl(ich)
         itemp = (ival / 100) + 1
         SELECT CASE (itemp)
         CASE (1)
            CYCLE
         CASE (2)
            EXIT Loop_1_1
         CASE (3)

            !     FOUND A BLANK OR THE END OF A STRING, FIND ENDING DELIM

            Ilf(Nf) = k - Ibf(Nf)
            GOTO 400
         CASE (4)
            EXIT Loop_1_1
         END SELECT
         RETURN
      END DO Loop_1_1

      !     FOUND TYPE 1 OR 3 DEL, END FIELD, FIND NEXT FIELD

      Ilf(Nf) = k - Ibf(Nf)
      ival = Itbl(ich)
      Idt(Nf) = ival / 100
      Idp(Nf) = mod(ival, 100)
      SELECT CASE (Idt(Nf))
      CASE (1)
         GOTO 100
      CASE (2)
         GOTO 600
      CASE (3)
         GOTO 500
      END SELECT
      Ilf(Nf) = k - Ibf(Nf)
   END IF
   400 Loop_1_2: DO
      ilnd = ich
      k = k + 1
      IF (k == il) GOTO 600
      ich = ichar(Ca(k:k))
      !     ICH = IEB2AS (ICH)
      ival = Itbl(ich)
      itemp = ival / 100 + 1
      SELECT CASE (itemp)
      CASE (1)
      CASE (2)
         EXIT Loop_1_2
      CASE (3)
         CYCLE
      CASE (4)
         EXIT Loop_1_2
      END SELECT

      !     FOUND END,SPECIFY DELIM TYPE

      ich = ilnd
      EXIT Loop_1_2
   END DO Loop_1_2
   ival = Itbl(ich)
   Idt(Nf) = ival / 100
   Idp(Nf) = mod(ival, 100)
   SELECT CASE (Idt(Nf))
   CASE (1)
      GOTO 100
   CASE (2)
      GOTO 300
   CASE (3)
      GOTO 200
   END SELECT

   !     FOUND A STRING DELIM, SEARCH FOR THE END OF STRING

   500 isng = ich
   Nf = Nf + 1
   Ibf(Nf) = k + 1
   DO
      k = k + 1
      IF (k == il) THEN

         !     100 IS A RETURN WHEN IN A TYPE 3 (STRING) FIELD
         !     101 IS A RETURN WHEN LAST CHAR IS A NON-DELIMITER

         iend = 1
         GOTO 700
      ELSE
         ich = ichar(Ca(k:k))
         !     ICH = IEB2AS (ICH)
         IF (ich == isng) THEN
            Ilf(Nf) = k - Ibf(Nf)
            GOTO 400
         END IF
      END IF
   END DO

   !     90 IS NORMAL RETURN DURING A TYPE 2 DELIM (BLANK)

   600 jval = Itbl(ilnd)
   Idt(Nf) = jval / 100
   ival = Itbl(ich)
   Idp(Nf) = mod(ival, 100)
   RETURN
   700 Idt(Nf) = 4 + iend
   Idp(Nf) = 1
   Ilf(Nf) = k - Ibf(Nf)
   RETURN

END SUBROUTINE findlm
