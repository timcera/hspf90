SUBROUTINE zsetca(Cinstr, Lselca)
   USE hec_zdssca_state, ONLY: lsprog, &
         jullw, &
         jpart, &
         ilwflg
   USE hec_zdsscc_state, ONLY: csprog, &
         cpart
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXF = 20
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cinstr
   LOGICAL, INTENT(OUT) :: Lselca
   !
   ! Local variable declarations
   !
   CHARACTER(20) :: ctemp
   INTEGER :: i, ierr, ilast, ipos, j, n, nfield
   INTEGER, DIMENSION(MAXF) :: ibf, ief, ilf
   INTEGER, DIMENSION(6) :: istats
   EXTERNAL chrlnb, datjul, parsli, zcatdr, zgpnp
   !
   ! End of declarations
   !

   !     Set Selective Catalog Capabilities from CINSTR
   !     This routine set parameters needed to match pathnames
   !     when subroutine ZMATCA is called

   !     Written by Bill Charley at HEC, 1990

   !ADD C.ZDSSCA

   !ADD C.ZDSSCC

   !ADD C.ZDSSMZ

   IF (MLevel >= 12) WRITE(MUnit, 99001) Cinstr
   99001 FORMAT(t8, "-----DSS---Debug:  Enter ZSETCA, Instructions: ", a)

   Lselca = .FALSE.
   LSprog = .FALSE.
   ILwflg = 0
   !     Clear the part Array, and limit sort up to 20 characters/part
   DO i = 1, 6
      CPart(i) = " "
      JPart(1, i) = 1
   END DO

   !     Look for Parts Specified
   CALL chrlnb(Cinstr, ilast)
   IF (ilast/=0) THEN
      CALL zgpnp(Cinstr(1:ilast), CPart(1), CPart(2), CPart(3), CPart(4), CPart(5), CPart(6), &
            istats)

      !     If ISTATS(1) = -10, no reference to a selective catalog was made
      IF (istats(1)/=-10) THEN
         Lselca = .TRUE.

         !     Check for a D part with a date reference (e.g., D=M-2M)
         !     This is used exclusive for time-series data
         IF ((istats(4) > 0) .AND. (istats(4) <= 6)) THEN
            CALL zcatdr(CPart(4), n)
            IF (n > 0) THEN
               istats(4) = n
               IF (MLevel >= 3) WRITE(MUnit, 99002) CPart(4)(1:n)
               99002 FORMAT(" -----DSS--- ZCATLG: Date reference set to D=", a)
            END IF
         END IF

         !     Store information on part comparison and part length
         !     JPART(1,I) = The type of part comparison:
         !     JPART(1,I)= 1 - Do not compare this part
         !               = 2 - NAME - Parts must be identical
         !               = 3 - NAME@ - Part must start with these characters
         !               = 4 - @NAME - Part must end with these characters
         !               = 5 - @NAME@ - Part must contain this line segment
         !               = 6 - #NAME - Part must not be idnetical
         !               = 7 - #NAME@ - Part must not start with these characters
         !               = 8 - #@NAME - Part must not end with these characters
         !               = 9 - #@NAME@ - Part must not contain this line segment
         !     JPART(2,I) = The lenght of the part to compare

         DO i = 1, 6
            IF (istats(i) < 0) THEN
               !     Do NOT compare this part
               JPart(1, i) = 1
            ELSE IF (istats(i) == 0) THEN
               JPart(1, i) = 2
               JPart(2, i) = 0

            ELSE

               ipos = istats(i)
               ctemp = " "

               IF (CPart(i)(1:1)/="#") THEN

                  !         @NAME@
                  IF (CPart(i)(ipos:ipos) == "@") THEN
                     IF (CPart(i)(1:1) == "@") THEN
                        JPart(1, i) = 5
                        JPart(2, i) = istats(i) - 2
                        IF (JPart(2, i) <= 0) THEN
                           JPart(1, i) = 1
                           CYCLE
                        END IF
                        ctemp = CPart(i)(2:JPart(2, i) + 1)
                        CPart(i) = ctemp

                        !          NAME@
                     ELSE
                        JPart(1, i) = 3
                        JPart(2, i) = istats(i) - 1
                     END IF

                     !         @NAME
                  ELSE IF (CPart(i)(1:1) == "@") THEN
                     JPart(1, i) = 4
                     JPart(2, i) = istats(i) - 1
                     ctemp = CPart(i)(2:JPart(2, i) + 1)
                     CPart(i) = ctemp

                     !          NAME
                  ELSE
                     JPart(1, i) = 2
                     JPart(2, i) = istats(i)
                  END IF

                  !     Negtation of the above Parameters

                  !         #@NAME@

               ELSE IF (CPart(i)(ipos:ipos) == "@") THEN
                  IF (CPart(i)(2:2) == "@") THEN
                     JPart(1, i) = 9
                     JPart(2, i) = istats(i) - 3
                     IF (JPart(2, i) <= 0) THEN
                        JPart(1, i) = 1
                        CYCLE
                     END IF
                     ctemp = CPart(i)(3:JPart(2, i) + 2)
                     CPart(i) = ctemp

                     !         #NAME@
                  ELSE
                     JPart(1, i) = 7
                     JPart(2, i) = istats(i) - 2
                     ctemp = CPart(i)(2:JPart(2, i) + 1)
                     CPart(i) = ctemp
                  END IF

                  !         #@NAME
               ELSE IF (CPart(i)(2:2) == "@") THEN
                  JPart(1, i) = 8
                  JPart(2, i) = istats(i) - 2
                  ctemp = CPart(i)(3:JPart(2, i) + 2)
                  CPart(i) = ctemp

                  !         #NAME
               ELSE
                  JPart(1, i) = 6
                  JPart(2, i) = istats(i) - 1
                  ctemp = CPart(i)(2:JPart(2, i) + 1)
                  CPart(i) = ctemp
               END IF
            END IF

         END DO
      END IF

      !     Is this a reference to the last written date of the record,
      !     or the progrm that wrote it?
      CALL parsli(Cinstr(1:ilast), MAXF, nfield, ibf, ief, ilf)

      DO i = 1, nfield

         IF (Cinstr(ibf(i):ibf(i) + 1) == "LW") THEN
            !     Found a LW= type reference
            j = ibf(i) + 3
            IF (j > ief(i)) j = ief(i)
            !     Get the date corresponding to that
            CALL datjul(Cinstr(j:ief(i)), JUllw, ierr)
            IF (ierr/=0) GOTO 200
            j = ibf(i) + 2
            !     Is the reference less than, equal to, or greater than?
            IF (Cinstr(j:j) == "<") THEN
               ILwflg = 1
            ELSE IF (Cinstr(j:j) == "=") THEN
               ILwflg = 2
            ELSE IF (Cinstr(j:j) == ">") THEN
               ILwflg = 3
            ELSE
               GOTO 200
            END IF
            Lselca = .TRUE.

            !     The reference was to the program that last wrote the record.
         ELSE IF (Cinstr(ibf(i):ibf(i) + 1) == "PR") THEN
            j = index(Cinstr(ibf(i):ief(i)), "=")
            IF (j > 0) THEN
               LSprog = .TRUE.
               Lselca = .TRUE.
               j = ibf(i) + j
               IF (j > ief(i)) GOTO 300
               CSprog = Cinstr(j:ief(i))
            END IF
         END IF

      END DO
   END IF

   100 IF (MLevel >= 12) WRITE(MUnit, 99003) Lselca
   99003 FORMAT(t8, "-----DSS---Debug:  Exit ZSETCA, LSELCA:", l2)
   RETURN

   200 IF (MLevel >= 1) WRITE(MUnit, 99004) Cinstr(1:ilast)
   99004 FORMAT(" -----DSS*** ZCAT:  Unrecognized Last Write Date", /, &
         " Catalog Instructions: ", a)
   ILwflg = -1
   GOTO 100

   300 IF (MLevel >= 1) WRITE(MUnit, 99005) Cinstr(1:ilast)
   99005 FORMAT(" -----DSS*** ZCAT:  Unrecognized Program Reference", /, &
         " Catalog Instructions: ", &
         a)
   ILwflg = -1
   GOTO 100

END SUBROUTINE zsetca
