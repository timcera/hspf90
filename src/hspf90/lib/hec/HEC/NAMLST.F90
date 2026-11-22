SUBROUTINE namlst(cnames, Inames)
   IMPLICIT NONE
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), EXTERNAL :: cnames
   INTEGER, INTENT(IN), DIMENSION(-4:*) :: Inames
   !
   ! Local variable declarations
   !
   CHARACTER(7) :: cdat
   CHARACTER(8) :: ctim
   INTEGER :: i, icurr, k, kk, max, nn, npsu, ntru
   EXTERNAL cdatex, ctimex
   !
   ! End of declarations
   !

   !     NAMLST IS ASSOCIATED WITH SUBROUTINES TRUNAM, AND SETNAM.
   !     THIS ROUTINE WRITES THE NAMES IN LIST PROVIDED (NAMES) TO LFN 6.

   ntru = Inames(-2)
   npsu = Inames(-1)
   max = Inames(-4)
   icurr = Inames(-3)
   CALL ctimex(ctim)
   CALL cdatex(cdat)

   !     WRITE HEADINGS, AND PERTIENT INFORMATION

   WRITE(6, 99001)

   99001 FORMAT("1", ///, t2, 80("*"), //, t25, "*****   NAME ARRAY LISTING   ", "*****")
   WRITE(6, 99002) cdat(1:7), ctim(1:8)
   99002 FORMAT(//, " DATE:  ", a7, /" TIME:  ", a8)
   WRITE(6, 99003) ntru, npsu, icurr, max
   99003 FORMAT(//, " NUMBER OF TRUE NAMES   =", i4, /, " NUMBER OF PSUEDO NAMES =", i4, /, &
         &" CURRENT LIST LENGTH    =", i4, /, " MAXIMUM LIST LENGTH    =", i4)
   WRITE(6, 99004)
   99004 FORMAT(//, t4, "TRUE NAME", t40, "PSUEDO NAMES")

   !     LOOK FOR TRUE NAMES IN THE LIST

   kk = Inames(-4)
   DO i = 1, kk
      IF (i/=Inames(i)) CYCLE
      !         ***  FOUND ONE  ***
      WRITE(6, 99005) cnames(i)
      99005 FORMAT(/, t4, a)
      !            ****  LOOK FOR ITS PSUEDO'S  ****
      nn = Inames(-4)
      DO k = 1, nn
         IF (Inames(k)/=i .OR. k == i) CYCLE
         WRITE(6, 99006) cnames(k)
         99006 FORMAT(t40, a)
      END DO
   END DO
   WRITE(6, 99007)
   99007 FORMAT(//, t2, 80("*"))
END SUBROUTINE namlst
