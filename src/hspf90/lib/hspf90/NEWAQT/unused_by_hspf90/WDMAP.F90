!

SUBROUTINE wdboun(Wdmpfl, Retcod, Fname, Numhed, Headnm, Sctrid, Flgchr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmpfl
   INTEGER, INTENT(OUT) :: Retcod
   CHARACTER(64), INTENT(OUT) :: Fname
   INTEGER, INTENT(OUT) :: Numhed
   CHARACTER(78), INTENT(OUT), DIMENSION(3) :: Headnm
   INTEGER, INTENT(OUT) :: Sctrid
   CHARACTER(1), INTENT(OUT) :: Flgchr
   !
   ! Local variable declarations
   !
   INTEGER :: cont, dsn, dsnacu, dsnall, dsncou, dsnmaj, dsntyp, i, i1, initfg, lamret, mapcov, &
         & olen, saind
   REAL, DIMENSION(1) :: lam0
   CHARACTER(1), DIMENSION(78) :: txt
   CHARACTER(78) :: txtl
   INTEGER, EXTERNAL :: wdckdt
   CHARACTER(64) :: wdname
   EXTERNAL getfun, mapcom, wdbopn, wdbsgr, wmsgtt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     open boundary WDM file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMPFL - unit number of boundary WDM file (0:no boundaries)
   !     RETCOD - return code from open of boundary WDM file
   !     FNAME  - name of status file
   !     NUMHED - number of header lines
   !     HEADNM - header lines
   !     SCTRID - scenario translator id
   !     FLGCHR - character flag to send for special situations

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCE + + +
   EQUIVALENCE(txt, txtl)

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   !     lam0 attribute
   saind = 97
   !     no default boundary datasets
   dsncou = 0
   dsnacu = 0
   dsnall = 0
   dsnmaj = 0
   !     boundary wdm file unit number
   CALL getfun(i1, Wdmpfl)
   WRITE(99, *) "just got unit number for WDM file:", Wdmpfl
   OPEN(UNIT = Wdmpfl, FILE="BOUNPATH", STATUS="OLD", ERR=200)
   WRITE(99, *) "opened file BOUNPATH"
   READ(Wdmpfl, 99001, ERR=200) wdname
   WRITE(99, *) "looking for boundary file:", wdname
   CLOSE(UNIT = Wdmpfl, ERR=100)
   !     open boundary wdm file
   100 CALL wdbopn(Wdmpfl, wdname, i1, Retcod)

   IF (Retcod == 0) THEN
      !       generic info, sta file name
      dsn = 1
      initfg = 1
      olen = 78
      CALL wmsgtt(Wdmpfl, dsn, i1, initfg, olen, txt, cont)
      READ(txtl, 99001) Fname
      !       base long
      initfg = 0
      olen = 78
      CALL wmsgtt(Wdmpfl, dsn, i1, initfg, olen, txt, cont)
      READ(txtl, 99002) lam0(1)
      99002 FORMAT(f10.0)
      !       number of header lines
      olen = 78
      CALL wmsgtt(Wdmpfl, dsn, i1, initfg, olen, txt, cont)
      READ(txtl, 99004) Numhed, Flgchr
      99004 FORMAT(i1, 4X, a1)
      DO i = 1, Numhed
         olen = 78
         CALL wmsgtt(Wdmpfl, dsn, i1, initfg, olen, txt, cont)
         READ(txtl, 99005) Headnm(i)
         99005 FORMAT(a78)
      END DO
      !       scenario translator id number
      olen = 78
      CALL wmsgtt(Wdmpfl, dsn, i1, initfg, olen, txt, cont)
      READ(txtl, 99003) Sctrid
      99003 FORMAT(i1)

      !       states?
      dsn = 100
      dsntyp = wdckdt(Wdmpfl, dsn)
      IF (dsntyp == 5) THEN
         !         available
         WRITE(99, *) "coverage available: STATE"
         !           lam0 needed
         IF (abs(lam0(1) + 999.0) < 1.0E-2) CALL wdbsgr(Wdmpfl, dsn, saind, i1, lam0, lamret)
      END IF
      !       counties?
      mapcov = 0
      Loop_1_1: DO
         dsn = dsn + 1
         dsntyp = wdckdt(Wdmpfl, dsn)
         IF (dsntyp == 5) THEN
            !           available
            mapcov = 1
            dsncou = dsn
            WRITE(99, *) "coverage available: COUNTY for state", dsn - 100
            !             lam0 needed
            IF (abs(lam0(1) + 999.0) < 1.0E-2) CALL wdbsgr(Wdmpfl, dsn, saind, i1, lam0, lamret)
         END IF
         IF (mapcov/=0 .OR. dsn >= 156) THEN
            !       hydro region?
            dsn = 300
            dsntyp = wdckdt(Wdmpfl, dsn)
            IF (dsntyp == 5) THEN
               !         available
               WRITE(99, *) "coverage available: HYDRO REGION"
               !           lam0 needed
               IF (abs(lam0(1) + 999.0) < 1.0E-2) CALL wdbsgr(Wdmpfl, dsn, saind, i1, lam0, lamret)
            END IF
            !       hydro acct units?
            mapcov = 0
            DO
               dsn = dsn + 1
               dsntyp = wdckdt(Wdmpfl, dsn)
               IF (dsntyp == 5) THEN
                  !           available
                  mapcov = 1
                  dsnacu = dsn
                  WRITE(99, *) "coverage available: HYDRO ACCT for reg", dsn - 300
                  !             lam0 needed
                  IF (abs(lam0(1) + 999.0) < 1.0E-2) CALL wdbsgr(Wdmpfl, dsn, saind, i1, lam0, &
                        & lamret)
               END IF
               IF (mapcov/=0 .OR. dsn >= 318) THEN
                  !       hydrography?
                  mapcov = 0
                  dsn = 200
                  DO
                     dsn = dsn + 1
                     dsntyp = wdckdt(Wdmpfl, dsn)
                     IF (dsntyp == 5) THEN
                        !           available
                        mapcov = 1
                        dsnall = dsn
                        WRITE(99, *) "cvrage avail: all HYDROGRAPH for reg", dsn - 200
                        !             lam0 needed
                        IF (abs(lam0(1) + 999.0) < 1.0E-2) CALL wdbsgr(Wdmpfl, dsn, saind, i1, lam0&
                              , &
                              & lamret)
                        dsn = dsn + 50
                        dsntyp = wdckdt(Wdmpfl, dsn)
                        IF (dsntyp == 5) THEN
                           !             available
                           mapcov = 1
                           dsnmaj = dsn
                           WRITE(99, *) "cvrage avail: maj HYDROGRAPH for reg", dsn - 200
                        END IF
                     END IF
                     IF (mapcov/=0 .OR. dsn >= 218) THEN
                        !       mlra
                        mapcov = 0
                        dsn = 400
                        dsntyp = wdckdt(Wdmpfl, dsn)
                        IF (dsntyp == 5) THEN
                           !         available
                           WRITE(99, *) "coverage available: MLRA"
                           !           lam0 needed
                           IF (abs(lam0(1) + 999.0) < 1.0E-2) CALL wdbsgr(Wdmpfl, dsn, saind, i1, &
                                 & lam0, lamret)
                        END IF
                        EXIT Loop_1_1
                     END IF
                  END DO
               END IF
            END DO
         END IF
      END DO Loop_1_1
   END IF

   !       lam0 needed, not an attribute
   IF (abs(lam0(1) + 999.0) < 1.0E-2) lam0(1) = -96
   WRITE(99, *) "LAM0:", lam0(1)
   !     call routine to set map info in map library common block
   CALL mapcom(lam0(1), dsncou, dsnacu, dsnall, dsnmaj)
   RETURN

   !     set retcod for no bounpath
   200 Retcod = 1

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a64)

END SUBROUTINE wdboun
