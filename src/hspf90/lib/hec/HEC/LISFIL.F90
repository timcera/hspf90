FUNCTION lisfil(Str)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   LOGICAL :: lisfil
   CHARACTER(*), INTENT(IN) :: Str
   !
   ! End of declarations
   !

   !     Determine if a string is valid filename.
   !     Uses HARRIS filename syntax.

   INQUIRE(FILE=Str, EXIST=lisfil, ERR=100)
   lisfil = .TRUE.
   RETURN

   !     CHARACTER C
   !     CHARACTER CHLIST*79

   !     DATA CHLIST /'0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ!$%&()+-./:;<=>?
   !    1@[\]_~ '/

   ! ======================================================================

   !     --- Check string length

   !     CALL CHRLNB(STR,NC)
   !     IF (NC .GT. 17 .OR. NC.LE.0) THEN
   !        GO TO 1800
   !     ENDIF

   !     --- Look for '*'
   !     IQ = INDEX (STR(1:NC), '*')
   !     IF ( IQ .GT. 9 ) THEN
   !        GO TO 1800
   !     ENDIF
   !     IF ( IQ .GT. 1 ) THEN
   !        --- Check Qualifier
   !        --- Account may have up to 4 numerals.
   !        DO 1100 I = 1, 4
   !           C = STR(I:I)
   !           IF ( C .LT. '0' .OR. C .GT. '9' ) THEN
   !              J = I
   !              GO TO 1120
   !           ENDIF
   !1100    CONTINUE
   !        J = 5

   !1120    CONTINUE
   !        --- First character of qualifier is a letter.
   !        --- Remaining characters may be letters or numerals.
   !        C = STR(J:J)
   !        IF ( C .GE. 'A' .AND. C .LE. 'Z' ) THEN
   !           DO 1140 I = J+1, IQ-1
   !              C = STR(I:I)
   !              IF ( (C .LT. '0' .OR. C .GT. '9') .AND.
   !    +              (C .LT. 'A' .OR. C .GT. 'Z') ) THEN
   !                 GO TO 1800
   !              ENDIF
   !1140       CONTINUE
   !        ELSE
   !           GO TO 1800
   !        ENDIF
   !     ENDIF
   !     --- Check area name.
   !     --- First character is a letter.
   !     J = IQ + 1
   !     C = STR(J:J)
   !     IF ( C .GE. 'A' .AND. C .LE. 'Z' ) THEN
   !        DO 1200 I = J, NC
   !           C = STR(I:I)
   !           IF ( INDEX (CHLIST, C) .LE. 0 ) THEN
   !              GO TO 1800
   !           ENDIF
   !1200    CONTINUE
   !        LISFIL = .TRUE.
   !        GO TO 1900
   !     ENDIF

   100 lisfil = .FALSE.

END FUNCTION lisfil
