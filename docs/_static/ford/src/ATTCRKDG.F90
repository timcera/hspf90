SUBROUTINE attcrk(Cleft, Cright, Jks, Ks, Istat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Jks
   CHARACTER(*), INTENT(OUT), DIMENSION(Jks) :: Cleft
   CHARACTER(*), INTENT(OUT), DIMENSION(Jks) :: Cright
   INTEGER, INTENT(OUT) :: Ks
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(3), SAVE :: cdlm
   CHARACTER(132) :: cxlin2, cxline
   INTEGER, DIMENSION(30) :: ibf, idp, idt, ilf
   INTEGER :: ien, ist, itp, j, jen, jeq, jln, jst, k, kst, m2, mxlne, nf
   INTEGER, EXTERNAL :: indexr, nindx, nindxr
   INTEGER, DIMENSION(128) :: itbl
   EXTERNAL findlm, upcase
   !
   ! End of declarations
   !

   !-----------------------------------------------------------------------
   !  GETS EXECUTE LINE.  IF THERE'S FILE SUBSTITUTIONS, CRACK
   !  LINE AND GET NAMES ON BOTH SIDES OF THE EQUAL SIGN.  PASS
   !  BACK TO THE CALLING ROUTINE AS CLEFT AND CRIGHT.
   !-----------------------------------------------------------------------

   DATA cdlm/' ''"'/

   mxlne = 132

   DO k = 1, Jks
      Cleft(k) = " "
      Cright(k) = " "
   END DO

   !-----------------------------------------------------------------------
   !  GET EXECUTE COMMAND LINE AND ENTER IT IN CXLINE
   !-----------------------------------------------------------------------

   cxline = " "
   Loop_1_1: DO
      !     CALL CPARMS (CXLINE,MXLNE)
      !     CALL XQTLNE (CXLINE,MXLNE)
      !     CALL GETCL (CXLINE)
      !     CALL CHRLNB (CXLINE,MXLINE)

      !-----------------------------------------------------------------------
      !  REPLACE COMMAS WITH BLANKS
      !-----------------------------------------------------------------------

      itp = index(cxline, ",")

      IF (itp/=0) THEN
         cxline(itp:itp) = " "
         CYCLE
      END IF

      !-----------------------------------------------------------------------
      ! SET JST = 2 WHEN THE EXECUTE NAME IS IN CXLINE;
      !     JST = 1 WHEN ONLY THE PARAMETERS ARE IN CXLINE.
      !-----------------------------------------------------------------------

      jst = 1
      !     JST = 2

      CALL findlm(cxline, 1, mxlne, nf, ibf, ilf, idt, idp, itbl)

      !-----------------------------------------------------------------------
      !  NO SUBSTITUTIONS
      !-----------------------------------------------------------------------

      IF (nf <= (jst - 1)) THEN
         Istat = -2
         RETURN

         !-----------------------------------------------------------------------
         !  LOOK FOR A QUESTION MARK
         !-----------------------------------------------------------------------

      ELSE
         ist = ibf(jst)
         ien = ist + ilf(jst) - 1
         IF (cxline(ist:ist) == "?") THEN
            Istat = -10
            IF (ilf(jst) == 2 .AND. cxline(ien:ien) == "?") Istat = -11
            RETURN
         END IF
      END IF

      !-----------------------------------------------------------------------
      !  CHANGE LOWER CASE TO UPPER CASE
      !-----------------------------------------------------------------------

      !---- CALL UPCASE (CXLINE)  See below where only left side is U.C.

      !-----------------------------------------------------------------------
      !  START CRACKING THE COMMAND LINE
      !-----------------------------------------------------------------------

      ist = ibf(jst)
      cxlin2 = cxline(ist:)

      !-----------------------------------------------------------------------
      !  LOOK FOR FILE SUBSTITUTION
      !-----------------------------------------------------------------------

      kst = 1
      Ks = 0
      mxlne = mxlne + 1

      cxlin2(mxlne:mxlne) = " "
      EXIT Loop_1_1
   END DO Loop_1_1
   Loop_1_2: DO

      !-----------------------------------------------------------------------
      !  COUNT NUMBER OF SUBSTITUTIONS (EQUAL SIGNS)
      !-----------------------------------------------------------------------

      jeq = index(cxlin2(kst:mxlne), "=")
      IF (jeq == 0) THEN

         IF (Ks == 0) THEN
            Istat = 0
         ELSE
            Istat = 99
            ist = 1

            DO k = 1, Ks

               !-----------------------------------------------------------------------
               !  LOOK FOR AN EQUAL SIGN
               !-----------------------------------------------------------------------

               jeq = index(cxlin2(1:mxlne), "=")
               cxlin2(jeq:jeq) = " "
               jln = nindxr(cxlin2(1:jeq - 1), " ")
               jst = indexr(cxlin2(1:jln), " ") + 1
               Cleft(k) = cxlin2(jst:jln)
               CALL upcase(Cleft(k))

               !-----------------------------------------------------------------------
               !  NOW WORK ON THE RIGHT SIDE OF THE EQUAL SIGN
               !-----------------------------------------------------------------------

               ist = jeq + 1
               j = nindx(cxlin2(ist:mxlne), " ")
               ist = ist + j - 1
               j = ist

               !-----------------------------------------------------------------------
               !  LOOK FOR QUOTES (SINGLE OR DOUBLE)
               !-----------------------------------------------------------------------

               m2 = 1

               IF (cxlin2(ist:ist) == '''') THEN
                  j = j + 1
                  m2 = 2
               ELSE IF (cxlin2(ist:ist) == '"') THEN
                  j = j + 1
                  m2 = 3
               END IF

               jen = index(cxlin2(j:mxlne), cdlm(m2:m2))
               IF (m2 == 1) jen = jen - 1

               jln = j + jen - 1
               IF (m2 > 1) THEN

                  j = j - 1
                  jln = jln + 2
               END IF
               Cright(k) = cxlin2(j:jln)
               ist = jln + 2

            END DO
         END IF
         EXIT Loop_1_2
      ELSE

         Ks = Ks + 1
         IF (Ks > Jks) STOP "TO MANY FILE SUBSTITUTIONS ON COMMAND LINE"

         kst = kst + jeq
      END IF
   END DO Loop_1_2

END SUBROUTINE attcrk
