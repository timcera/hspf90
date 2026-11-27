SUBROUTINE attdcd(Contrl, Cstat, Nbit, Caccs, Nlen, Ctype, Cform, Cmode, Cprmp, Cnop, Istdot)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Contrl
   CHARACTER(1), INTENT(OUT) :: Cstat
   INTEGER, INTENT(INOUT) :: Nbit
   CHARACTER(1), INTENT(OUT) :: Caccs
   INTEGER, INTENT(OUT) :: Nlen
   CHARACTER(1), INTENT(OUT) :: Ctype
   CHARACTER(1), INTENT(OUT) :: Cform
   CHARACTER(1), INTENT(OUT) :: Cmode
   CHARACTER(1), INTENT(OUT) :: Cprmp
   CHARACTER(3), INTENT(OUT) :: Cnop
   INTEGER, INTENT(INOUT) :: Istdot
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: cdlm, ci, cj, cr
   CHARACTER(2) :: cl
   CHARACTER(80) :: cparm, cstrng
   CHARACTER(4), SAVE :: fmt
   INTEGER :: i, ien, ist, j, jbg, jf, jln, ncntrl, nf, nslsh
   INTEGER, DIMENSION(10) :: ibf, idp, idt, ilf, jbf, jlf
   INTEGER, DIMENSION(128) :: itbl
   INTEGER, EXTERNAL :: nindx
   EXTERNAL findlm, setdlm
   !
   ! End of declarations
   !

   !-----------------------------------------------------------------------
   !  DECODES THE CONTRL FIELD BEING PASSED FROM ATTACH
   !-----------------------------------------------------------------------

   DATA fmt/"(IX)"/

   !-----------------------------------------------------------------------
   !  SET DEFAULTS
   !-----------------------------------------------------------------------

   Cstat = "U"
   Caccs = "S"
   Cform = "F"
   Cmode = "N"
   Cprmp = "N"
   Cnop = " "
   cstrng = " "
   Nlen = 512

   !-----------------------------------------------------------------------
   !  SET HARRIS DEFAULTS - NBIT OF 116 IS ACCESS CODE: PR PW PD
   !-----------------------------------------------------------------------

   !     NBIT = 116
   !     CTYPE  = 'U'

   ncntrl = len(Contrl)
   IF (ncntrl/=0) THEN
      jbg = nindx(Contrl(1:ncntrl), " ")

      IF (jbg/=0) THEN

         IF (Contrl(jbg:) == "NOP") THEN
            Cnop = "NOP"
            RETURN
         END IF

         !-----------------------------------------------------------------------
         !  CHANGE COMMAS TO SPACE, REMOVE UNNECESSARY SPACES AND MOVE
         !  INTO CSTRNG
         !-----------------------------------------------------------------------

         j = 1

         cstrng(1:1) = Contrl(jbg:jbg)

         DO i = jbg + 1, ncntrl - 1
            ci = Contrl(i:i)

            IF (ci == ",") ci = " "

            IF (ci == " ") THEN
               cj = Contrl(i + 1:i + 1)

               !  IS THE SPACE BEFORE ANOTHER SPACE OR AN EQUAL OR SLASH?

               IF (cj == " " .OR. cj == "=" .OR. cj == "/") CYCLE

               cj = Contrl(i - 1:i - 1)

               !  IS THE SPACE AFTER ANOTHER SPACE OR AN EQUAL OR SLASH?

               IF (cj == " " .OR. cj == "=" .OR. cj == "/") CYCLE
            END IF

            j = j + 1
            cstrng(j:j) = ci
         END DO

         jln = j + 1
         cstrng(jln:jln) = Contrl(ncntrl:ncntrl)

         IF (cstrng(jln:jln)/=" ") THEN
            jln = jln + 1
            cstrng(jln:jln) = " "
         END IF

         !-----------------------------------------------------------------------
         !  NOW SPLIT THE FIELDS FROM WITHIN CSTRNG
         !-----------------------------------------------------------------------

         cdlm = " "

         CALL setdlm(1, cdlm, 1, 1, itbl)
         CALL setdlm(2, cdlm, 1, 0, itbl)
         CALL setdlm(3, cdlm, 1, 0, itbl)
         CALL findlm(cstrng, 1, jln, nf, ibf, ilf, idt, idp, itbl)

         !-----------------------------------------------------------------------
         !  NOW START DECIPHERING THE FIELDS
         !-----------------------------------------------------------------------

         DO i = 1, nf
            ist = ibf(i)
            ien = ist + ilf(i) - 1

            cl = cstrng(ist:ist + 1)
            cr = cstrng(ist + 2:ist + 2)

            !-----------------------------------------------------------------------
            !  LOOK FOR FILE STATUS - NEW, OLD, OR UNKNOWN
            !-----------------------------------------------------------------------

            IF (cl == "S=") THEN
               Cstat = cr

               !  LOOK FOR HARRIS SPECIFIC FILE ACCESS LEVEL. IE: PR/PW/PD

               !         IF (CR .NE. 'N'.AND. CR .NE. 'U') GO TO 150

               !         NSLSH = INDEX(CSTRNG(IST:IEN),'/')
               !         IF (NSLSH .EQ. 0) GO TO 150

               !         NSLSH = NSLSH + IST
               !         CPARM = CSTRNG(NSLSH:IEN)

               !  FUNCTION IACBIT RETURNS BIT PATTERN FOR CALL TO RETYPE

               !         NBIT = IACBIT(CPARM)

               !-----------------------------------------------------------------------
               !  LOOK FOR FILE ACCESS TYPE - SEQUENTIAL OR DIRECT
               !-----------------------------------------------------------------------

            ELSE IF (cl == "A=") THEN
               Caccs = cr

               IF (cr == "S") CYCLE
               IF (cr/="D") GOTO 10

               nslsh = index(cstrng(ist:ien), "/")

               IF (nslsh == 0) CYCLE

               nslsh = nslsh + ist
               jln = ien - nslsh + 1
               cparm = cstrng(nslsh:ien)
               cdlm = "/"

               CALL setdlm(1, cdlm, 1, 1, itbl)
               CALL findlm(cparm, 1, jln, jf, jbf, jlf, idt, idp, itbl)

               ist = jbf(1)
               ien = ist + jlf(1) - 1
               jln = ien - ist + 1

               WRITE(fmt(3:3), "(I1)") jln
               READ(cparm(ist:), fmt) Nlen

               IF (jf == 2) THEN
                  ist = jbf(2)
                  Ctype = cparm(ist:ist)
               END IF

               !-----------------------------------------------------------------------
               !  FORM OF FILE (FORMATTED OR UNFORMATTED)
               !-----------------------------------------------------------------------

            ELSE IF (cl == "F=") THEN

               IF (cr/="U" .AND. cr/="F") GOTO 10
               Cform = cr

               !-----------------------------------------------------------------------
               !  HARRIS SPECIFIC - MODE OF FILE (SHARED, EXCLUSIVE, OR NORMAL)
               !-----------------------------------------------------------------------

               !       ELSE IF (CL .EQ. 'M=') THEN
               !         IF (CR .NE. 'S' .AND.
               !    +        CR .NE. 'E' .AND.
               !    +        CR .NE. 'N') GO TO 130

               !         CMODE = CR

               !-----------------------------------------------------------------------
               !  FLAG FOR PROMPTING OF FILENAME (YES OR NO)
               !-----------------------------------------------------------------------

            ELSE IF (cl == "P=") THEN
               IF (cr/="Y" .AND. cr/="N") GOTO 10
               Cprmp = cr
            END IF

            !-----------------------------------------------------------------------
            !  KEEP LOOPING
            !-----------------------------------------------------------------------

            CYCLE

            !-----------------------------------------------------------------------
            !  ERROR -- UNRECOGNIZED ARGUMENT
            !-----------------------------------------------------------------------

            10 WRITE(Istdot, 99001) cl, cr
            99001 FORMAT(" UNRECOGNIZED ARGUMENT: [", a2, a1, &
                  &"] IN CALL TO ATTACH.        DEFAULT USED.)")

            !-----------------------------------------------------------------------
            !  CONTINUE LOOP
            !-----------------------------------------------------------------------

         END DO
      END IF
   END IF

END SUBROUTINE attdcd
