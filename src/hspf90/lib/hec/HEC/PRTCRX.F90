SUBROUTINE prtcrx(Ix, Iy)
   IMPLICIT NONE
   INCLUDE 'PNUMS.H'
   INCLUDE 'PCCDEF.H'
   INCLUDE 'PTAB.H'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: NBUFF = 20
   !
   ! COMMON variable declarations
   !
   LOGICAL :: LTabex
   COMMON /tabexi/ LTabex
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Ix
   INTEGER, INTENT(INOUT) :: Iy
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: ctabin
   INTEGER, DIMENSION(NBUFF) :: ibuff
   INTEGER :: istat, nchs, nerror, nline
   EXTERNAL chrfl1, chrfn1, chrit1, chrrd1, chrwt, prtcr1
   !
   ! End of declarations
   !

   !        SUBROUTINE 'PRTCRX' RETURNS THE XY COORDINATES OF
   !        THE AREA ON THE BIT PAD SPECIFIED BY THE USER.  THE
   !        SUBROUTINE FIRST DETERMINES WHAT KIND OF PAD IS BEING
   !        USED, AND HOW TO TURN THE PAD ON AND OFF.  THE SUB-
   !        ROUTINE THEN COMPUTES THE X AND Y COORDINATES BY
   !        REFERENCING INTERNAL DATA, THE REFERENCE DEPENDING
   !        ON THE TYPE OF PAD BEING USED.

   !ADD C.PNUMS
   !ADD C.PCCDEF
   !ADD C.PTAB

   nerror = 0

   !     TURN ON HOT READ

   CALL chrit1(IKb, ibuff, NBUFF)

   100 nline = 0
   !     CHECK FOR TEKTRONIX 4014 TABLET

   IF (LTktab) THEN
      CALL chrwt(IKb, CAnm, 3)
      CALL chrwt(IKb, CBell, 3)
      CALL chrwt(IKb, CTon, 3)
   ELSE
      CALL chrwt(IKb, CBell, 3)
   END IF
   Loop_1_1: DO
      !     READ IN DATA
      CALL chrrd1(ctabin(nline + 1:80), nchs)
      !     DO 220 K=1,NCHS

      !     J=NLINE+K
      !     STRIP ALL BUT 7 BITS WORTH
      !     I=ICHAR(CTABIN(J:J)) .AND. '177
      !     CTABIN(J:J)= CHAR(I)
      ! 220 CONTINUE
      !     CHECK FOR CONTROL X EXIT
      nline = nline + nchs
      IF (nline >= IPmax) THEN
         !     DETERMINE THE COORDINATE POINTS
         CALL prtcr1(Ix, Iy, ctabin, istat)
         IF (CTrmty == "ASY") CALL chrfl1
         !     CHECK FOR TEKTRONIX 4014 TABLET AND TURN OFF
         IF (LTktab) CALL chrwt(IKb, CToff, 3)
         IF (istat/=0) THEN
            nerror = nerror + 1
            IF (nerror == 3) THEN
               CALL chrwt(IKb, char(10) // "ONE LAST CHANCE" // char(13), 17)
            ELSE IF (nerror > 3) THEN
               CALL chrwt(IKb, char(10) // "OUT OF LUCK - ABORTING IN PRTCRX" // char(13), 34)
               EXIT Loop_1_1
            END IF
            CALL chrwt(IKb, char(10) // "RE-ENTER LAST POINT" // char(13), 21)
            GOTO 100
         END IF

         CALL chrwt(IKb, CBell, 3)
         !     TURN OFF HOT READ
         CALL chrfn1
         RETURN
      END IF
   END DO Loop_1_1
   CALL chrfn1
   STOP
END SUBROUTINE prtcrx
