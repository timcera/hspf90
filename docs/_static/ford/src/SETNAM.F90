SUBROUTINE setnam(Cpsudo, Ctrue, Max, Cnames, Inames, Ilistl, Istat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Max
   CHARACTER(*) :: Cpsudo
   CHARACTER(*) :: Ctrue
   CHARACTER(*), DIMENSION(*) :: Cnames
   INTEGER, INTENT(OUT), DIMENSION(-4:Max) :: Inames
   INTEGER, INTENT(OUT) :: Ilistl
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, ians, ilen, inxt, kk, loct
   INTEGER, EXTERNAL :: nindxr
   EXTERNAL chrblk, nserch
   !
   ! End of declarations
   !

   !     SETNAM IS ASSOCIATED WITH ROUTINE TRUNAM (TRUE NAME).
   !     USER MUST DECLARE:
   !         CHARACTER CNAMES*(*), CPSUDO*(*), CTRUE*(*)
   !         DIMENSION INAMES(MAX+5)
   !     ----  AND ZERO INAMES WHEN STARTING NEW LIST  ----
   !         WHERE MAX IS THE MAXIMUM NUMBER OF NAMES EXPECTED
   !         (THE FIRST CELL OF INAMES CONTAINS ARRAY INFORMATION  -
   !         INAMES(-1) = MAX,          INAMES(-3) = CURRENT LIST LENGTH
   !         INAMES(-2) = # TRUE NAMES, INAMES(-1) = # PSEUDO NAMES
   !         INAMES(0) = # FIRST FREE BLOCK
   !        THE REST OF THE CELLS CONTAIN THE CELL NUMBER OF THE TRUE NAME
   !        ASSOCIATED WITH THAT CELL, OR IF CNAMES IS A BLANK, AND THUS
   !        UNUSED, IT POINTS TO THE NEXT FREE CELL.
   !     WHEN CPSUDO = CTRUE, SET A TRUE NAME
   !     WHEN CPSUDO .NE. CTRUE, SET A PSUEDO NAME TO CTRU
   !     WHEN CTRUE IS BLANK, REMOVE CPSUDO.
   !     WHEN CPSUDO IS BLANK, REMOVE CTRUE AND ALL ASSOCIATED PSUEDO'S.
   !     USER PROVIDES MAX
   !     ROUTINE PROVIDES ILISTL - CURRENT LIST LENGTH
   !     AND ISTAT - ERROR FLAG

   Inames(-4) = Max
   IF (Inames(-3) == 0) THEN

      !        INITAILIZE POINTERS TO POINT TO NEXT FREE LOCATION
      !        AND NAMES TO BE EMPTY

      DO i = 1, Max - 1
         Inames(i) = i + 1
         CALL chrblk(Cnames(i))
      END DO
      Inames(Max) = -1
      Inames(-3) = 1
      Inames(0) = 1
   END IF

   Istat = 0
   !        Compare CPSUDO and CTRUE
   ilen = len(Cpsudo)
   ians = -1
   IF (Cpsudo(1:ilen) == Ctrue(1:ilen)) ians = 0
   !        If they are the same then set a true value.
   IF (ians == 0) THEN

      ! *****  SET A NEW TRUE NAME  *****

      IF (Inames(-4) <= Inames(-3)) THEN
         Istat = 4
         RETURN
      ELSE
         !     *****  IS NAME ALREADY IN LIST?  *****
         CALL nserch(Ctrue, loct, Cnames, Inames)
         !     *****  DOES IT ALREADY EXIST? *****
         IF (loct == -1) GOTO 200
         !     *****  DOES IT ALREADY EXIST AS A PSEUDO NAME ? *****
         IF (loct/=Inames(loct)) GOTO 500
         RETURN
      END IF
      !        If CTRUE is blank then delete CPSUDO
   ELSE IF (Ctrue(1:4) == "    ") THEN

      ! *****  REMOVE A PSEUDO NAME  *****

      CALL nserch(Cpsudo, loct, Cnames, Inames)
      IF (loct < 0) GOTO 400
      !     *****  MAKE SURE NAME IS A CPSUDO  *****
      IF (loct == Inames(loct)) GOTO 400
      CALL chrblk(Cnames(loct))
      Inames(loct) = Inames(0)
      Inames(0) = loct

      Inames(-3) = Inames(-3) - 1
      Inames(-1) = Inames(-1) - 1
      Ilistl = Inames(-3)
      RETURN
      !        If CPSUDO is blank then delete CTRUE and all associated TRUE na
   ELSE IF (Cpsudo(1:4) == "    ") THEN

      ! *****  REMOVE A TRUE NAME, AND ALL PSUDOS ASSOCIATED  *****

      CALL nserch(Ctrue, loct, Cnames, Inames)
      IF (loct < 0) GOTO 300
      !     *****  MAKE SURE NAME IS A CTRUE *****
      IF (loct/=Inames(loct)) GOTO 300
      Inames(-2) = Inames(-2) - 1
      !  *****  FIND CNAMES WITH CTRUE'S LOCATION, AND REMOVE THEM *****
      kk = Max
      DO i = 2, kk
         IF (Inames(i)/=loct) CYCLE
         IF (nindxr(Cnames(i), " ")/=0) THEN
            Inames(i) = Inames(0)
            Inames(0) = i
            CALL chrblk(Cnames(i))
            IF (i/=loct) Inames(-1) = Inames(-1) - 1
            Inames(-3) = Inames(-3) - 1
         END IF
      END DO

      Ilistl = Inames(-3)
      RETURN
   END IF

   ! *****  CPSUDO NE CTRUE, THEREFORE SET CPSUDO IN CNAMES

   !     *****  REACHED MAX VALUE?  *****
   100 IF (Inames(-4) <= Inames(-3)) THEN
      Istat = 4
      RETURN
   ELSE
      !     *****  IS NAME ALREADY IN LIST?  *****
      CALL nserch(Cpsudo, loct, Cnames, Inames)
      IF (loct/=-1) GOTO 500
      !        Does the true name already exist? If not, then set it first.
      CALL nserch(Ctrue, loct, Cnames, Inames)
      IF (loct >= 0) THEN
         Inames(-3) = Inames(-3) + 1
         Cnames(Inames(0)) = Cpsudo
         inxt = Inames(Inames(0))
         Inames(Inames(0)) = loct
         Inames(0) = inxt
         Inames(-1) = Inames(-1) + 1
         Ilistl = Inames(-3)
         RETURN
      END IF
   END IF

   200 Inames(-3) = Inames(-3) + 1
   Cnames(Inames(0)) = Ctrue
   inxt = Inames(Inames(0))
   Inames(Inames(0)) = Inames(0)
   Inames(0) = inxt
   Inames(-2) = Inames(-2) + 1
   Ilistl = Inames(-3)
   !        If we are inserting from setting a pseudo name then go back
   IF (ians/=0) GOTO 100
   RETURN

   !   *****  ERROR STATEMENTS  *****

   !         ISTAT = 0  -  NO ERRORS
   !         ISTAT = 1  -  COULD NOT FIND CTRUE
   !         ISTAT = 2  -  COULD NOT FIND CPSUDO
   !         ISTAT = 3  -  NAME GIVEN ALREADY EXISTS
   !         ISTAT = 4  -  LIST HAS REACHED MAXIMUM VALUE

   300 Istat = 1
   RETURN
   400 Istat = 2
   RETURN
   500 Istat = 3
   RETURN
END SUBROUTINE setnam
