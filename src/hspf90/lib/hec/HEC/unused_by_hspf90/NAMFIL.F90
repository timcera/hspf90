SUBROUTINE namfil(Ifn, Cnames, Inames, Max, Istat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Ifn
   CHARACTER(*) :: Cnames
   INTEGER, INTENT(INOUT), DIMENSION(-4:*) :: Inames
   INTEGER, INTENT(INOUT) :: Max
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(200) :: cline
   CHARACTER(1), SAVE :: comma
   CHARACTER, DIMENSION(80) :: cpsudo, ctru
   INTEGER :: i, ilistl, jstat, k
   EXTERNAL chrblk, namlst, setnam
   !
   ! End of declarations
   !

   !     SUBROUTINE TO READ A FILE (W/ IFN) AND PUT TRUE
   !     AND PSUEDO CNAMES INTO ARRAY CNAMES
   !     MAKE FILE LOOK LIKE:
   !         CPSUDO,CTRU
   !         CPSUDO,CTRU
   !         ETC....
   !     LEFT JUSTIFIED, ENDED WITH EITHER AN EOF OR BLANK
   !     UPDATED SEPT, 82 BY BILL CHARLEY, HEC

   DATA comma/","/
   Loop_1_1: DO

      READ(Ifn, 99001, END=100) cline
      99001 FORMAT(a)
      i = index(cline, comma)
      IF (i == 0) THEN

         WRITE(6, 99002) cline
         99002 FORMAT(" ***** NAME LIST --- ILLEGAL LINE, LINE = ", a)
         Istat = -1
         RETURN
      ELSE
         IF (i == 1) EXIT Loop_1_1
         k = i - 1
         CALL chrblk(cpsudo)
         cpsudo(1:k) = cline(1:k)
         k = i + 1
         ctru = cline(k:)
         CALL setnam(cpsudo, ctru, Max, Cnames, Inames, ilistl, jstat)
         IF (jstat/=0) THEN

            IF (jstat/=4) GOTO 200

            WRITE(6, 99003) Max
            99003 FORMAT(" ***** NAME LIST --- MAX NUMBER OF CNAMES ENTERED ", i5)
            Istat = -3
            RETURN
         END IF
      END IF
   END DO Loop_1_1

   100 Istat = 0
   RETURN
   200 WRITE(6, 99004) jstat
   99004 FORMAT(" ***** NAME LIST --- ERROR IN CNAMES, STATUS = ", i5)
   Istat = -2
   CALL namlst(Cnames, Inames)
   RETURN

END SUBROUTINE namfil
