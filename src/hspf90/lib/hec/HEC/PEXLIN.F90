SUBROUTINE pexlin
   USE hec_pint_state, ONLY: inchr, &
         nkey, &
         ikey, &
         maxchr
   USE hec_pchar_state, ONLY: maxchr, &
         cline, &
         cfunct, &
         ckey, &
         cspl
   USE hec_plflag_state, ONLY: lfun, &
         lclean, &
         ltobig
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: ch
   CHARACTER(MAXCHR) :: ctemp
   INTEGER :: i, ibeg, iend, ioutp, j, ll, m, maxlen, n
   LOGICAL :: llocal
   INTEGER, EXTERNAL :: nindx, nindxr
   !
   ! End of declarations
   !

   !        SUBROUTINE 'PEXLIN' EXPANDS A GIVEN LINE TO INCLUDE
   !        CHARACTERS SIGNIFIED BY A FUNCTION KEY, AND ALSO
   !        BY INHERENT FUNCTIONS.

   !ADD C.PINT
   !ADD C.PCHAR
   !ADD C.PNUMS
   !ADD C.PFILES
   !ADD C.PLFLAG

   !   ***
   !   ***
   !   ** CHECK FOR ANY FUNCTION IN LINE
   !   ***
   m = index(CLine, CSpl(4:4))
   LClean = .TRUE.
   IF (INchr == 0) RETURN
   IF (m <= 0 .AND. .NOT.LFun) RETURN
   llocal = .FALSE.
   ctemp = " "
   ! ------ FORCE MAX LENGTH OF EXPANDED LINE TO 132
   maxlen = 132
   !   ***
   !   ***
   !   ** FIND BEG OF LINE
   !   ***
   ibeg = nindx(CLine(1:), CSpl(2:2))
   IF (ibeg/=0) THEN
      IF (ibeg < maxlen) THEN
         ! ------ Make this keep leading blanks on line for screens use
         ibeg = 1
         !   ***
         !   ***
         !   ** FIND END OF LINE
         ! ** NOTE:  ANREAD RETURNS 'INCHR' AS EITHER THE LENGTH OF THE VARIABLE
         ! **  READ IN (CLINE IN THIS CASE), OR AS THE ORIGINAL MAXIMUM LENGTH
         ! **  OF THE VARIABLE.  AS OF 3-7-86 THE POINT HAS NOT BEEN DETERMINED.
         ! **  IN EITHER CASE, 'IEND' WILL BE SET TO THE LAST CHARACTER IN CLINE.
         !   ***
         iend = nindxr(CLine(1:), CSpl(2:2))
         !   ***
         !   ***
         !   ** FIND DEFINED FUNCTION CHAR
         !   ***
         ioutp = 1
         Loop_1_1: DO i = ibeg, iend
            !   ***
            !   ***
            !   ** GET A CHAR
            !   ***
            ch = CLine(i:i)
            !   ***
            !   ***
            !   ** CHECK FOR CSPL(4:4) - SPECIAL ESCAPE CHAR
            !   ***
            IF (.NOT.(llocal)) THEN
               IF (ch == CSpl(4:4)) llocal = .TRUE.
               IF (llocal) CYCLE
               IF (.NOT.(llocal .OR. LFun)) GOTO 10
            END IF
            !   ***
            !   ***
            !   ** CHECK FOR DEFINED CHAR
            !   ***
            DO j = 1, NKey
               IF (ch == CKey(j)) GOTO 20
            END DO
            !   ***
            !   ***
            !   ** NO MATCH PASS CHAR
            !   ***
            10 ctemp(ioutp:ioutp) = ch
            llocal = .FALSE.
            ioutp = ioutp + 1
            IF (ioutp > maxlen) EXIT Loop_1_1
            CYCLE
            !   ***
            !   ***
            !   ** MATCH FOUND, SUBSTITUTE REFERENCE
            !   ***
            20 LClean = .FALSE.
            n = IKey(j)
            ll = maxlen - ioutp + 1
            IF (n > ll) n = ll
            IF (n > 0) ctemp(ioutp:) = CFunct(j)(1:n)
            ioutp = ioutp + IKey(j)
            IF (ioutp > maxlen) EXIT Loop_1_1
            llocal = .FALSE.
         END DO Loop_1_1
      END IF
   END IF
   !   ***
   !   ***
   !   ** MOVE CTEMP BACK TO LINE
   !   ***
   IF (ioutp > maxlen) THEN
      LTobig = .TRUE.
      CLine(1:) = ctemp(1:maxlen)
   ELSE
      CLine(1:) = ctemp(1:ioutp)
   END IF
END SUBROUTINE pexlin
