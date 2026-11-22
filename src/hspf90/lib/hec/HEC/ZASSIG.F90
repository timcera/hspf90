SUBROUTINE zassig(Iunit, Cname, Imult, Lnew)
   IMPLICIT NONE
   INCLUDE 'ZDSSLZ.H'
   INCLUDE 'ZDSSMZ.H'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Iunit
   REAL :: Cname
   INTEGER :: Imult
   INTEGER :: Lnew
   !
   ! End of declarations
   !

   !     **** A HARRIS MACHINE SPECIFIC ROUTINE *****
   !     Makes a shared assignment for multiple user access
   !     Will create a new file, if the file does not exist

   !     Written by Bill Charley at HEC, 1984.

   !     CHARACTER CNAME*(*)
   !     LOGICAL LNEW

   !ADD C.ZDSSLZ

   !ADD C.ZDSSMZ

   !     LNEW = .FALSE.
   !     Test to see if the file exists, and is direct access
   !     IF (LEXCL) THEN
   !     CALL ASSIGX ( IUNIT, CNAME, IERR)
   !     ELSE
   !     CALL ASSIGS ( IUNIT, CNAME, IERR)
   !     IF (IERR.EQ.23) THEN
   !     CALL WAITS (5.0)
   !     CALL ASSIGS (IUNIT, CNAME, IERR)
   !     ENDIF
   !     ENDIF

   !     IF (IERR.EQ.0) THEN
   !     IMULT = 0

   !     ELSE IF (IERR.EQ.1) THEN

   !     File does not exist - create it

   !     CALL CCREAT ( CNAME, 400, 0, -2, JERR)
   !     LNEW = .TRUE.
   !     IF (JERR.NE.0) THEN
   !     IF (MLEVEL.GT.0) WRITE ( MUNIT,40) CNAME, JERR
   !40   FORMAT (/,T5,'***WARNING:   -----DSS--ZOPEN; Unable to ',
   !    * 'Create File ',A,/,T5,'Error =',I5)
   !     IMULT = -1
   !     GO TO 200
   !     ENDIF

   !     IF (MLEVEL.GE.1) WRITE (MUNIT,60) CNAME
   !60   FORMAT (T5,'-----DSS---ZOPEN; Created DSS File: ',A)

   !     CALL CRETYP ( CNAME, '0000164, 0, JERR)

   !     IF (LEXCL) THEN
   !     CALL ASSIGX ( IUNIT, CNAME, JERR)
   !     IF (JERR.NE.0) THEN
   !     IF (MLEVEL.GT.0) WRITE ( MUNIT,70) CNAME, JERR
   !70   FORMAT (/,1X,'***ERROR: -----DSS--ZOPEN; Unable to ',
   !    * 'make Exclusive Assignment',/' File: ',A,';  Error: ',I5)
   !     IMULT = -2
   !     GO TO 200
   !     ENDIF
   !     ELSE
   !     CALL ASSIGS ( IUNIT, CNAME, JERR)
   !     IF (JERR.NE.0) THEN
   !     IF (MLEVEL.GT.0) WRITE ( MUNIT,80) CNAME, JERR
   !80   FORMAT (/,1X,'***ERROR: -----DSS--ZOPEN; Unable to ',
   !    * 'make Shared Assignment',/' File: ',A,';  Error: ',I5)
   !     IMULT = -2
   !     GO TO 200
   !     ENDIF
   !     ENDIF

   !     IMULT = 0

   !     ELSE

   !     If this is a batch job, and we are unable to connect,
   !     delay for 4 minutes or until the file is available
   !     CALL PTYPE (ITYPE)
   !     IF ((ITYPE.GT.0).AND.((IERR.EQ.23).OR.(IERR.EQ.10))) THEN
   !     IF (MLEVEL.GE.2) WRITE (MUNIT, 90)
   !90   FORMAT (' ZOPEN:  Delay for Assignment...')
   !     DO 100 I=1,48
   !     CALL WAITS (5.0)
   !     IF (LEXCL) THEN
   !     CALL ASSIGX ( IUNIT, CNAME, JERR)
   !     ELSE
   !     CALL ASSIGS ( IUNIT, CNAME, JERR)
   !     ENDIF
   !     IF (JERR.EQ.0) THEN
   !     IMULT = 0
   !     GO TO 200
   !     ENDIF
   !100  CONTINUE
   !     ENDIF

   !     IF (MLEVEL.GT.0) WRITE ( MUNIT, 80) CNAME, IERR
   !     IMULT = -2
   !     GO TO 200
   !     ENDIF

   !200  CONTINUE
END SUBROUTINE zassig
