SUBROUTINE clines(Nlines)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Nlines
   !
   ! End of declarations
   !

   !       INTEGER   NLINES, ISTAT, NSTR
   !       CHARACTER CSTR*80

   !       returns the number of lines on the terminal screen
   !         (1) checks the LNS register
   !         (2) uses the STM register to determine the terminal type,
   !             which is searched for in the COED terminal definition
   !             file.
   !         (3) if 1 and 2 fail, the number of lines is returned from
   !             the Harris GEN file.

   !         Alaric Clinton                                1 JULY 1988

   !       * check the #LNS register *
   !       CALL GSTRRG ('LNS', CSTR, NSTR, ISTAT)
   !       IF ((ISTAT .NE. 0) .OR. (NSTR .LE. 0)) THEN
   !         CALL CLINED (NLINES)
   !       ELSE
   !         NLINES = INTGR (CSTR, 1, NSTR, ISTAT)
   !         IF ((NLINES .LT. 1) .OR. (ISTAT .NE. 0)) CALL CLINED (NLINES)
   !       ENDIF
   !     RETURN

   !     ROUTINE FOR NON-HARRIS SITES

   !     NLINES = 24
   Nlines = 25
END SUBROUTINE clines
