FUNCTION messag(Iunit, Iout, Cname)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: messag
   INTEGER, INTENT(INOUT) :: Iunit
   INTEGER, INTENT(INOUT) :: Iout
   CHARACTER(*), INTENT(IN) :: Cname
   !
   ! Local variable declarations
   !
   CHARACTER(8), SAVE :: cbeg, cend
   CHARACTER(80) :: cline
   INTEGER :: j, nc, nlen
   INTEGER, EXTERNAL :: nindx, nindxr
   EXTERNAL chrblk
   !
   ! End of declarations
   !

   !     ROUTINE TO WRITE REQUESTED MESSAGE
   !     IUNIT- FILE CONTAINING MESSAGES
   !     IOUT-UNIT TO WRITE MESSAGES ON
   !     CNAME - NAME OF MESSAGE

   DATA cbeg/"#MESS   "/
   DATA cend/"#ENDMESS"/

   nc = len(Cname)
   REWIND Iunit
   messag = 0
   DO
      READ(Iunit, 99001, END=99999) cline
      IF (cline(1:5) == cbeg(1:5)) THEN
         j = nindx(cline(7:30), " ") + 6
         IF (j >= 7) THEN
            IF (cline(j:j + nc - 1) == Cname) THEN
               DO

                  CALL chrblk(cline)
                  READ(Iunit, 99001, END=99999) cline
                  IF (cline(1:8) == cend) RETURN
                  messag = messag + 1
                  nlen = max(nindxr(cline, " "), 1)
                  WRITE(Iout, 99002) cline(1:nlen)
                  99002 FORMAT(1X, a)
               END DO
            END IF
         END IF
      END IF
   END DO
   99001 FORMAT(a)

   99999 END FUNCTION messag
