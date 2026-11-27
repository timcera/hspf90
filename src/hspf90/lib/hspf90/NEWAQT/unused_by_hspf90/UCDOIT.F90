!

SUBROUTINE ucimak(Messfl, Messu, Expfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Expfg
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(MXLAND) :: areasm
   CHARACTER(4) :: cend, chr4
   CHARACTER(20) :: chstr
   CHARACTER(1), DIMENSION(20) :: chstr1
   INTEGER :: clen, cont, copcnt, dsn, ecount, endsav, erec, exttar, fstart, i, i0, i1, i12, i8, &
         & icnt, id, ifound, im1, im2, initfg, itmp, j, k, kcnt, key, key1, key2, kgrp, m, &
         & mlend, mlrec, operno, pcnt, prerec, retcod, sclu, sgrp, srec, tmpdsn, tmpkey, typrec
   CHARACTER(1), DIMENSION(8) :: cscen1
   INTEGER, DIMENSION(1) :: kwddim, kwdtyp
   CHARACTER(1), DIMENSION(12) :: kwdlib, tnmbuf
   INTEGER, EXTERNAL :: lenstr
   REAL :: mfact, rdif, tarea
   INTEGER, DIMENSION(MXRCH) :: orch
   CHARACTER(12) :: tname
   CHARACTER(80) :: txt
   EXTERNAL addblb, addtab, cvarar, deluci, dmpkey, getse, getuci, iniuci, keyuci, putglo, putkwd, &
         & putnxt, putuci, rchord, repuci, wmsgtt, wrftab
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     make a uci file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - unit number of message file containing info needed
   !     MESSU  - unit number of output file
   !     EXPFG  - expert system flag

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr1, chstr)

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   im2 = -2
   im1 = -1
   i0 = 0
   i1 = 1
   i8 = 8
   i12 = 12

   !     initialize uci file in memory
   CALL iniuci(Messfl, Messu, cend)

   !     build uci skeleton, starting with 'run' and 'end run'
   prerec = 1
   txt = "RUN"
   typrec = 0
   !     save the record
   CALL putuci(txt, typrec, prerec)
   prerec = prerec + 1
   !     put blank line
   txt = " "
   CALL putnxt(im2, txt, prerec)
   !     put end run line
   txt = "END RUN"
   typrec = 0
   !     save the record
   CALL putuci(txt, typrec, prerec)

   !     get major keywords (RUN)
   sclu = 201
   sgrp = 21
   initfg = 1
   clen = 20
   CALL wmsgtt(Messfl, sclu, sgrp, initfg, clen, chstr1, cont)
   READ(chstr, 99001) kwdlib, kwddim, kwdtyp

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(12A1, 2I4)
   !     look for major keywords
   clen = 4
   CALL keyuci(i1, clen, i0, i0, i1, kwdlib, kwddim, kwdtyp, ecount, kcnt)
   CALL dmpkey

   !     global block
   key = 3
   txt = "GLOBAL"
   CALL putnxt(i0, txt, key)
   srec = key
   !     put four dummy lines
   DO i = 1, 4
      txt = "to be global block line"
      CALL putnxt(i0, txt, key)
   END DO
   !     put end global
   txt = "END GLOBAL"
   CALL putnxt(i0, txt, key)
   erec = key
   !     data structure needs to know that global block now exists
   id = 2
   tname = "GLOBAL      "
   CALL cvarar(i12, tname, i12, tnmbuf)
   CALL putkwd(i1, id, tnmbuf, srec, erec, retcod)
   CALL putglo(SDatim, EDatim, OUtlev, SPout, REsmfg, RUnfg, UNit, RNinfo)
   !     put blank line
   txt = " "
   CALL putnxt(im2, txt, erec)

   !     files block
   id = 12
   sclu = 53
   sgrp = 50
   CALL addblb(Messfl, sclu, sgrp, id, srec, erec)
   key = srec
   CALL getuci(im1, key, txt)
   txt = "WDM        24   " // WDmnam
   CALL putnxt(i0, txt, key)
   CALL cvarar(i8, CScen, i8, cscen1)
   txt = "MESSU      25   " // CScen(1:lenstr(i8, cscen1)) // ".ech"
   CALL putnxt(i0, txt, key)
   txt = "           26   " // CScen(1:lenstr(i8, cscen1)) // ".out"
   CALL putuci(txt, i0, key)
   !     put blank line
   txt = " "
   CALL putnxt(im2, txt, erec)

   !     operation sequence block
   id = 3
   sclu = 53
   sgrp = 21
   CALL addblb(Messfl, sclu, sgrp, id, srec, erec)
   key = srec
   CALL getuci(im1, key, txt)
   txt = "    INGRP              INDELT 01:00"
   CALL repuci(key, txt)
   IF (NLandu > 0 .AND. Expfg == 1) THEN
      !       have some land segments to add to block
      j = 0
      Loop_1_1: DO
         j = j + 1
         pcnt = 0
         icnt = 0
         DO i = 1, NLandu
            IF (LAndpi(i) == 1) THEN
               !             perlnd
               pcnt = pcnt + 1
               WRITE(txt, 99002) (j * 100) + pcnt

               !     + + + OUTPUT FORMATS + + +
               99002 FORMAT("      PERLND     ", i3)
            ELSE
               !             implnd
               icnt = icnt + 1
               WRITE(txt, 99003) (j * 100) + icnt
               99003 FORMAT("      IMPLND     ", i3)
            END IF
            CALL putnxt(i0, txt, key)
         END DO
         IF (j >= NMetsg) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (NReach > 0) THEN
      !       have some reaches to add to block
      !       need to order reaches properly
      CALL rchord(NReach, orch)
      DO i = 1, NReach
         WRITE(txt, 99004) orch(i)
         99004 FORMAT("      RCHRES     ", i3)
         CALL putnxt(i0, txt, key)
      END DO
   END IF
   txt = "    END INGRP"
   CALL putuci(txt, i0, key)
   !     put blank line
   txt = " "
   CALL putnxt(im2, txt, erec)
   endsav = erec

   !     perlnd block
   IF (pcnt > 0 .AND. Expfg == 1) THEN
      key = endsav
      txt = "PERLND"
      CALL putnxt(i0, txt, key)
      srec = key
      txt = "END PERLND"
      CALL putnxt(i0, txt, key)
      endsav = key
      !       data structure needs to know that perlnd block now exists
      id = 100
      tname = "PERLND      "
      CALL cvarar(i12, tname, i12, tnmbuf)
      CALL putkwd(i1, id, tnmbuf, srec, endsav, retcod)
      !       put blank line
      txt = " "
      CALL putnxt(im2, txt, endsav)
      !       perlnd activity table
      operno = 1
      kgrp = 1
      CALL addtab(Messfl, operno, kgrp)
      !       gen info table
      kgrp = 3
      CALL addtab(Messfl, operno, kgrp)
      !       pwat-parm2 table
      kgrp = 11
      CALL addtab(Messfl, operno, kgrp)
      !       pwat-parm4 table
      kgrp = 13
      CALL addtab(Messfl, operno, kgrp)
   END IF

   IF (icnt > 0 .AND. Expfg == 1) THEN
      !       implnd block
      key = endsav
      txt = "IMPLND"
      CALL putnxt(i0, txt, key)
      srec = key
      txt = "END IMPLND"
      CALL putnxt(i0, txt, key)
      endsav = key
      !       data structure needs to know that implnd block now exists
      id = 100
      tname = "IMPLND      "
      CALL cvarar(i12, tname, i12, tnmbuf)
      CALL putkwd(i1, id, tnmbuf, srec, endsav, retcod)
      !       put blank line
      txt = " "
      CALL putnxt(im2, txt, endsav)
      !       implnd activity table
      operno = 2
      kgrp = 1
      CALL addtab(Messfl, operno, kgrp)
      !       gen info table
      kgrp = 3
      CALL addtab(Messfl, operno, kgrp)
      !       iwat-parm2 table
      kgrp = 11
      CALL addtab(Messfl, operno, kgrp)
   END IF

   IF (NReach > 0) THEN
      !       rchres block
      key = endsav
      txt = "RCHRES"
      CALL putnxt(i0, txt, key)
      srec = key
      txt = "END RCHRES"
      CALL putnxt(i0, txt, key)
      endsav = key
      !       data structure needs to know that rchres block now exists
      id = 100
      tname = "RCHRES      "
      CALL cvarar(i12, tname, i12, tnmbuf)
      CALL putkwd(i1, id, tnmbuf, srec, endsav, retcod)
      !       put blank line
      txt = " "
      CALL putnxt(im2, txt, endsav)
      !       rchres activity table
      operno = 3
      kgrp = 1
      CALL addtab(Messfl, operno, kgrp)
      !       print info table
      kgrp = 2
      CALL addtab(Messfl, operno, kgrp)
      !       gen info table
      kgrp = 3
      CALL addtab(Messfl, operno, kgrp)
      !       hydr-parm1 table
      kgrp = 4
      CALL addtab(Messfl, operno, kgrp)
      !       hydr-parm2 table
      kgrp = 5
      CALL addtab(Messfl, operno, kgrp)
   END IF
   erec = endsav

   !     external sources block
   IF ((NLandu > 0 .AND. Expfg == 1) .OR. NUmext > 0 .OR. NDsnin > 0) THEN
      id = 5
      sclu = 53
      sgrp = 150
      CALL addblb(Messfl, sclu, sgrp, id, srec, erec)
      key = srec
      CALL getuci(im1, key, txt)
      CALL getuci(im1, key, txt)
      IF (NLandu > 0 .AND. Expfg == 1) THEN
         !         do records for precip ext sources
         j = 0
         k = 0
         !           do for each perlnd and implnd
         20 j = j + 1
         ifound = 0
         Loop_1_2: DO
            !             look for jth precip dsn
            k = k + 1
            IF (PRcevp(k) == 1) THEN
               tmpdsn = MEtdsn(k)
               chr4 = CTstyp(k)
               ifound = 1
            END IF
            IF (ifound/=0) THEN
               pcnt = 0
               icnt = 0
               DO i = 1, NLandu
                  !             add a record for each land use
                  IF (LAndpi(i) == 1) THEN
                     pcnt = pcnt + 1
                     WRITE(txt, 99017) tmpdsn, chr4, (j * 100) + pcnt
                     99017 FORMAT("WDM  ", i5, 1X, a4, "     ENGL                   PERLND ", i3, &
                           &"     EXTNL  PREC")
                  ELSE
                     icnt = icnt + 1
                     WRITE(txt, 99018) tmpdsn, chr4, (j * 100) + icnt
                     99018 FORMAT("WDM  ", i5, 1X, a4, "     ENGL                   IMPLND ", i3, &
                           &"     EXTNL  PREC")
                  END IF
                  CALL putnxt(i0, txt, key)
               END DO
               IF (j < NMetsg) GOTO 20
               !         do records for evap ext sources
               k = 0
               j = 0
               tmpdsn = 0
               EXIT Loop_1_2
            END IF
         END DO Loop_1_2
         !           do for each perlnd and implnd
         40 j = j + 1
         ifound = 0
         Loop_1_3: DO
            !             look for jth evap dsn
            k = k + 1
            IF (PRcevp(k) == 2) THEN
               tmpdsn = MEtdsn(k)
               ifound = 1
            END IF
            IF (ifound/=0 .OR. k >= NEvap + NMetsg) THEN
               pcnt = 0
               icnt = 0
               DO i = 1, NLandu
                  !             add a record for each land use
                  IF (LAndpi(i) == 1) THEN
                     pcnt = pcnt + 1
                     WRITE(txt, 99021) tmpdsn, (j * 100) + pcnt
                     99021 FORMAT("WDM  ", i5, " EVAP     ENGL          0.75DIV  PERLND ", i3, &
                           &"     EXTNL  PETINP")
                  ELSE
                     icnt = icnt + 1
                     WRITE(txt, 99022) tmpdsn, (j * 100) + icnt
                     99022 FORMAT("WDM  ", i5, " EVAP     ENGL          0.75DIV  IMPLND ", i3, &
                           &"     EXTNL  PETINP")
                  END IF
                  CALL putnxt(i0, txt, key)
               END DO
               IF (j >= NMetsg) EXIT Loop_1_3
               GOTO 40
            END IF
         END DO Loop_1_3
      END IF
      IF (NUmext > 0) THEN
         !         add a record for each external source flow data set
         DO i = 1, NUmext
            WRITE(txt, 99019) EXtsrc(i, 1), EXtsrc(i, 2)
            99019 FORMAT("WDM  ", i5, " FLOW     ENGL      1.983471DIV  RCHRES ", i3, &
                  &"     EXTNL  IVOL")
            CALL putnxt(i0, txt, key)
         END DO
      END IF
      IF (NDsnin > 0 .AND. Expfg == 0) THEN
         !         add a record for each local inflow
         DO i = 1, NReach
            !           determine data set to use
            IF (NDsnin > 1) THEN
               rdif = abs(AReain(1) - LArea(i))
               dsn = 1
               DO j = 2, NDsnin
                  IF (abs(AReain(j) - LArea(i)) < rdif) THEN
                     !                 use this data set
                     rdif = abs(AReain(j) - LArea(i))
                     dsn = j
                  END IF
               END DO
            ELSE
               dsn = 1
            END IF
            !           calculate area ratio
            rdif = 1.983471 * LArea(i) / AReain(dsn)
            WRITE(txt, 99020) DSnin(dsn), rdif, i
            99020 FORMAT("WDM  ", i5, " FLOW     ENGL    ", f10.6, "DIV  RCHRES ", i3, &
                  &"     EXTNL  IVOL")
            CALL putnxt(i0, txt, key)
         END DO
      END IF
      !       put blank line
      txt = " "
      CALL putnxt(im2, txt, erec)
   END IF

   !     schematic block
   id = 10
   sclu = 53
   sgrp = 190
   CALL addblb(Messfl, sclu, sgrp, id, srec, erec)
   !      DO 142 I = 1,NREACH
   !C       sum land use areas for each reach
   !        AREASM(I) = 0
   !        DO 143 J = 1,NLANDU
   !          AREASM(I) = AREASM(I) + AREALR(J,I)
   ! 143    CONTINUE
   ! 142  CONTINUE
   tarea = 0
   DO j = 1, NLandu
      !       sum land use areas for each reach
      areasm(j) = 0
      DO i = 1, NReach
         areasm(j) = areasm(j) + ARealr(j, i)
         tarea = tarea + ARealr(j, i)
      END DO
   END DO
   !       zero total area, force to a unit area
   IF (tarea < 1.0E-6 .AND. tarea > -1.0E-6) tarea = 1.0
   key = srec
   CALL getuci(im1, key, txt)
   CALL getuci(im1, key, txt)
   IF (NLandu > 0 .AND. Expfg == 1) THEN
      !       have some perlnd/implnd records to put
      itmp = 0
      DO k = 1, NReach
         !           this will be a copy operation
         IF (RChdsn(k, 1)/=0) itmp = itmp + 1

         DO m = 1, NMetsg
            !           check for contributing area from each met segment
            pcnt = 0
            icnt = 0
            DO i = 1, NLandu
               IF (UParel(i, k, m) < -1.0E-6 .OR. UParel(i, k, m) > 1.0E-6) THEN
                  !               have a value to add to schematic block
                  IF (LAndpi(i) == 1) THEN
                     pcnt = pcnt + 1
                     IF (RChdsn(k, 1)/=0) THEN
                        !                   need perlnd to copy records here
                        WRITE(txt, 99025) (m * 100) + pcnt, UParel(i, k, m), itmp
                        99025 FORMAT("PERLND ", i3, 18X, f10.2, "     COPY   ", i3, "      4")
                        CALL putnxt(i0, txt, key)
                     END IF
                  ELSE
                     icnt = icnt + 1
                     IF (RChdsn(k, 1)/=0) THEN
                        !                   need implnd to copy records here
                        WRITE(txt, 99026) (m * 100) + icnt, UParel(i, k, m), itmp
                        99026 FORMAT("IMPLND ", i3, 18X, f10.2, "     COPY   ", i3, "      5")
                        CALL putnxt(i0, txt, key)
                     END IF
                  END IF
               END IF
            END DO
         END DO

      END DO
      DO k = 1, NReach
         pcnt = 0
         icnt = 0
         DO i = 1, NLandu
            IF (LAndpi(i) == 1) THEN
               !             look to add perlnd to rchres records
               pcnt = pcnt + 1
               IF (ARealr(i, k) > 1.0E-6 .OR. ARealr(i, k) < -1.0E-6) THEN
                  !               area is not zero
                  WRITE(txt, 99005) (RChmet(k) * 100) + pcnt, ARealr(i, k), k, LAndpi(i)
                  99005 FORMAT("PERLND ", i3, 18X, f10.2, "     RCHRES ", i3, "    ", i3)
                  CALL putnxt(i0, txt, key)
               END IF
            ELSE
               !             look to add implnd to rchres records
               icnt = icnt + 1
               IF (ARealr(i, k) > 1.0E-6 .OR. ARealr(i, k) < -1.0E-6) THEN
                  !               area is not zero
                  WRITE(txt, 99006) (RChmet(k) * 100) + icnt, ARealr(i, k), k, LAndpi(i)
                  99006 FORMAT("IMPLND ", i3, 18X, f10.2, "     RCHRES ", i3, "    ", i3)
                  CALL putnxt(i0, txt, key)
               END IF
            END IF
         END DO
      END DO
   END IF
   IF (NRconn > 0) THEN
      !       now put reach to reach connections
      DO k = 1, NRconn
         WRITE(txt, 99007) R2rcon(k, 1), R2rcon(k, 2)
         99007 FORMAT("RCHRES ", i3, 33X, "RCHRES ", i3, "      3")
         CALL putnxt(i0, txt, key)
      END DO
   END IF
   !     put blank line
   txt = " "
   CALL putnxt(im2, txt, erec)

   !     mass-link block
   id = 11
   sclu = 53
   sgrp = 200
   CALL addblb(Messfl, sclu, sgrp, id, srec, erec)
   !     now add individual mass link headers
   key = srec
   txt = "  MASS-LINK        3"
   CALL putnxt(i0, txt, key)
   CALL getuci(im1, key, txt)
   CALL getuci(im1, key, txt)
   txt = "RCHRES     ROFLOW                          " // "RCHRES         INFLOW"
   CALL putnxt(i0, txt, key)
   txt = "  END MASS-LINK    3"
   CALL putnxt(i0, txt, key)
   mlrec = key
   IF (icnt > 0 .AND. Expfg == 1) THEN
      !       put a mass link for implnd
      key1 = srec
      key2 = srec
      CALL addblb(Messfl, sclu, sgrp, id, key1, key2)
      txt = "  MASS-LINK        2"
      CALL repuci(key1, txt)
      txt = "  END MASS-LINK    2"
      CALL repuci(key2, txt)
      CALL getuci(im1, key1, txt)
      CALL getuci(im1, key1, txt)
      txt = "IMPLND     IWATER SURO       0.0833333     RCHRES" // "         INFLOW IVOL"
      CALL putuci(txt, i0, key1)
   END IF
   IF (pcnt > 0 .AND. Expfg == 1) THEN
      !       put a mass link for perlnd
      key1 = srec
      key2 = srec
      CALL addblb(Messfl, sclu, sgrp, id, key1, key2)
      txt = "  MASS-LINK        1"
      CALL repuci(key1, txt)
      txt = "  END MASS-LINK    1"
      CALL repuci(key2, txt)
      CALL getuci(im1, key1, txt)
      CALL getuci(im1, key1, txt)
      txt = "PERLND     PWATER PERO       0.0833333     RCHRES" // "         INFLOW IVOL"
      CALL putuci(txt, i0, key1)
   END IF
   !     put blank line
   txt = " "
   CALL putnxt(im2, txt, erec)
   mlend = erec

   !     external targets block
   exttar = 0
   DO k = 1, NReach
      !         need this table
      IF (RChdsn(k, 1)/=0) exttar = 1
   END DO
   IF (exttar == 1) THEN
      !       need to add external targets block
      id = 8
      sclu = 53
      sgrp = 180
      CALL addblb(Messfl, sclu, sgrp, id, srec, erec)
      key = srec
      CALL getuci(im1, key, txt)
      CALL getuci(im1, key, txt)
      DO k = 1, NReach
         IF (RChdsn(k, 1)/=0) THEN
            !           add records for output from reaches
            mfact = 1.000
            !           MFACT = 12/TAREA
            WRITE(txt, 99008) k, mfact, RChdsn(k, 1)
            99008 FORMAT("RCHRES ", i3, " HYDR   RO       ", f10.7, " SUM  WDM   ", i4, &
                  &" FLOW     ENGL AGGR REPL")
            CALL putnxt(i0, txt, key)
         END IF
      END DO
      key = srec
      CALL getuci(im1, key, txt)
      CALL getuci(im1, key, txt)
      copcnt = 0
      IF (Expfg == 1) THEN
         !         may want to put records for copy operations
         DO k = 1, NReach
            IF (RChdsn(k, 1)/=0) THEN
               !             will want to add records here
               copcnt = copcnt + 1
               !               add records for copy operations
               mfact = 12 / UParea(k)
               WRITE(txt, 99009) k, mfact, RChdsn(k, 2)
               99009 FORMAT("RCHRES ", i3, " ROFLOW ROVOL  1  ", g10.4, "     WDM   ", i4, &
                     &" SIMQ     ENGL AGGR REPL")
               CALL putnxt(i0, txt, key)
               mfact = 1 / UParea(k)
               WRITE(txt, 99010) copcnt, mfact, RChdsn(k, 3)
               99010 FORMAT("COPY   ", i3, " OUTPUT MEAN   1  ", g10.4, "     WDM   ", i4, &
                     &" SURO     ENGL AGGR REPL")
               CALL putnxt(i0, txt, key)
               WRITE(txt, 99011) copcnt, mfact, RChdsn(k, 4)
               99011 FORMAT("COPY   ", i3, " OUTPUT MEAN   2  ", g10.4, "     WDM   ", i4, &
                     &" IFWO     ENGL AGGR REPL")
               CALL putnxt(i0, txt, key)
               WRITE(txt, 99012) copcnt, mfact, RChdsn(k, 5)
               99012 FORMAT("COPY   ", i3, " OUTPUT MEAN   3  ", g10.4, "     WDM   ", i4, &
                     &" AGWO     ENGL AGGR REPL")
               CALL putnxt(i0, txt, key)
               WRITE(txt, 99013) copcnt, mfact, RChdsn(k, 6)
               99013 FORMAT("COPY   ", i3, " OUTPUT MEAN   4  ", g10.4, "     WDM   ", i4, &
                     &" PETX     ENGL AGGR REPL")
               CALL putnxt(i0, txt, key)
               WRITE(txt, 99014) copcnt, mfact, RChdsn(k, 7)
               99014 FORMAT("COPY   ", i3, " OUTPUT MEAN   5  ", g10.4, "     WDM   ", i4, &
                     &" SAET     ENGL AGGR REPL")
               CALL putnxt(i0, txt, key)
               WRITE(txt, 99015) copcnt, mfact, RChdsn(k, 8)
               99015 FORMAT("COPY   ", i3, " OUTPUT MEAN   6  ", g10.4, "AVER WDM   ", i4, &
                     &" UZSX     ENGL AGGR REPL")
               CALL putnxt(i0, txt, key)
               WRITE(txt, 99016) copcnt, mfact, RChdsn(k, 9)
               99016 FORMAT("COPY   ", i3, " OUTPUT MEAN   7  ", g10.4, "AVER WDM   ", i4, &
                     &" LZSX     ENGL AGGR REPL")
               CALL putnxt(i0, txt, key)
            END IF
         END DO
      END IF
      !       put blank line
      txt = " "
      CALL putnxt(im2, txt, erec)
      mlend = erec
      IF (copcnt > 0 .AND. Expfg == 1) THEN
         !         need to insert copy records in several places
         !         need to add copy operations to opn seq block
         id = 3
         CALL getse(id, i1, srec, erec)
         key = srec
         CALL getuci(im1, key, txt)
         Loop_1_4: DO
            !           scan through block looking for 1st rchres
            tmpkey = key
            CALL getuci(i0, key, txt)
            IF (txt(7:12) == "RCHRES") THEN
               !         put copy operations before first rchres
               key = tmpkey
               DO i = 1, copcnt
                  WRITE(txt, 99023) i
                  99023 FORMAT("      COPY       ", i3)
                  CALL putnxt(i0, txt, key)
               END DO
               !         need to add copy operation block
               key = endsav
               txt = "COPY"
               CALL putnxt(i0, txt, key)
               srec = key
               txt = "  TIMESERIES"
               CALL putnxt(i0, txt, key)
               WRITE(txt, 99024) copcnt
               99024 FORMAT(i5, "         0    7")
               CALL putnxt(i0, txt, key)
               txt = "  END TIMESERIES"
               CALL putnxt(i0, txt, key)
               txt = "END COPY"
               CALL putnxt(i0, txt, key)
               endsav = key
               !         data structure needs to know that copy block now exists
               id = 100
               tname = "COPY        "
               CALL cvarar(i12, tname, i12, tnmbuf)
               CALL putkwd(i1, id, tnmbuf, srec, endsav, retcod)
               !         put blank line
               txt = " "
               CALL putnxt(im2, txt, endsav)
               IF (icnt > 0) THEN
                  !           put a mass link for implnd-copy
                  id = 11
                  sclu = 53
                  sgrp = 200
                  key1 = mlrec
                  key2 = mlrec
                  CALL addblb(Messfl, sclu, sgrp, id, key1, key2)
                  txt = "  MASS-LINK        5"
                  CALL repuci(key1, txt)
                  txt = "  END MASS-LINK    5"
                  CALL repuci(key2, txt)
                  CALL getuci(im1, key1, txt)
                  CALL getuci(im1, key1, txt)
                  txt = "IMPLND     IWATER SURO                     COPY  " // &
                        &"         INPUT  MEAN   1"
                  CALL putnxt(i0, txt, key1)
                  txt = "IMPLND     IWATER PET                      COPY  " // &
                        &"         INPUT  MEAN   5"
                  CALL putnxt(i0, txt, key1)
                  txt = "IMPLND     IWATER IMPEV                    COPY  " // &
                        &"         INPUT  MEAN   6"
                  CALL putuci(txt, i0, key1)
               END IF
               IF (pcnt > 0) THEN
                  !           put a mass link for perlnd-copy
                  id = 11
                  sclu = 53
                  sgrp = 200
                  key1 = mlrec
                  key2 = mlrec
                  CALL addblb(Messfl, sclu, sgrp, id, key1, key2)
                  txt = "  MASS-LINK        4"
                  CALL repuci(key1, txt)
                  txt = "  END MASS-LINK    4"
                  CALL repuci(key2, txt)
                  CALL getuci(im1, key1, txt)
                  CALL getuci(im1, key1, txt)
                  txt = "PERLND     PWATER SURO                     COPY  " // &
                        &"         INPUT  MEAN   1"
                  CALL putnxt(i0, txt, key1)
                  txt = "PERLND     PWATER IFWO                     COPY  " // &
                        &"         INPUT  MEAN   2"
                  CALL putnxt(i0, txt, key1)
                  txt = "PERLND     PWATER AGWO                     COPY  " // &
                        &"         INPUT  MEAN   3"
                  CALL putnxt(i0, txt, key1)
                  txt = "PERLND     PWATER PET                      COPY  " // &
                        &"         INPUT  MEAN   4"
                  CALL putnxt(i0, txt, key1)
                  txt = "PERLND     PWATER TAET                     COPY  " // &
                        &"         INPUT  MEAN   5"
                  CALL putnxt(i0, txt, key1)
                  txt = "PERLND     PWATER UZS                      COPY  " // &
                        &"         INPUT  MEAN   6"
                  CALL putnxt(i0, txt, key1)
                  txt = "PERLND     PWATER LZS                      COPY  " // &
                        &"         INPUT  MEAN   7"
                  CALL putuci(txt, i0, key1)
               END IF
               EXIT Loop_1_4
            END IF
         END DO Loop_1_4
      END IF
   END IF

   !     ftables block
   id = 4
   sclu = 53
   sgrp = 34
   srec = mlend
   erec = mlend
   CALL addblb(Messfl, sclu, sgrp, id, srec, erec)
   fstart = srec
   !     delete unwanted ftables comment lines
   CALL getuci(im1, srec, txt)
   CALL deluci(srec)
   CALL getuci(im1, srec, txt)
   CALL deluci(srec)
   !     create ftables
   CALL wrftab(MXRCH, MAXRAT, MAXROW, UParea, ARea, NUmrat, i0, fstart, FTabno, NUmrow, NReach, &
         & LEn, RAt)

   !     put blank line
   txt = " "
   CALL putnxt(im2, txt, erec)

END SUBROUTINE ucimak


SUBROUTINE rchord(Ncnt, Orch)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ncnt
   INTEGER, INTENT(INOUT), DIMENSION(Ncnt) :: Orch
   !
   ! Local variable declarations
   !
   INTEGER :: i, iokay, k, srcpos, tarpos
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     order reaches for operation sequence block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NCNT   - number of reaches
   !     ORCH   - ordered array of reaches

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   !     fill array with default reach order
   DO i = 1, NReach
      Orch(i) = i
   END DO
   Loop_1_1: DO

      !       keep coming back here until order checks out
      iokay = 1
      DO k = 1, NRconn
         !         check each reach to reach connection
         DO i = 1, NReach
            IF (Orch(i) == R2rcon(k, 1)) srcpos = i
            IF (Orch(i) == R2rcon(k, 2)) tarpos = i
         END DO
         IF (srcpos > tarpos) THEN
            !           the source needs to be before the target
            iokay = 0
            Orch(tarpos) = R2rcon(k, 1)
            Orch(srcpos) = R2rcon(k, 2)
         END IF
      END DO
      IF (iokay/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE rchord


SUBROUTINE addtab(Messfl, Operno, Kgrp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Operno
   INTEGER, INTENT(IN) :: Kgrp
   !
   ! Local variable declarations
   !
   INTEGER :: cnt, erec, i, i0, i1, i12, idno, j, key, ngrp, srec, tclu, tgrp
   CHARACTER(12) :: tname
   CHARACTER(1), DIMENSION(12) :: tnmbuf
   CHARACTER(80) :: txt
   EXTERNAL cvarar, estadd, getse, getuci, putnxt, repuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add a table for this operation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     OPERNO - operation number (1-perlnd,2-implnd)
   !     KGRP   - table number (1-activity,2-print info)

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i12 = 12

   tclu = 120 + Operno
   tgrp = 100 + Kgrp
   ngrp = Kgrp

   IF (Operno == 1 .AND. Kgrp == 1) THEN
      !       set table name
      tname = "ACTIVITY    "
   ELSE IF (Operno == 1 .AND. Kgrp == 3) THEN
      tname = "GEN-INFO    "
   ELSE IF (Operno == 1 .AND. Kgrp == 11) THEN
      tname = "PWAT-PARM2  "
      ngrp = 14
   ELSE IF (Operno == 1 .AND. Kgrp == 13) THEN
      tname = "PWAT-PARM4  "
      ngrp = 16
   ELSE IF (Operno == 2 .AND. Kgrp == 1) THEN
      tname = "ACTIVITY    "
   ELSE IF (Operno == 2 .AND. Kgrp == 3) THEN
      tname = "GEN-INFO    "
   ELSE IF (Operno == 2 .AND. Kgrp == 11) THEN
      tname = "IWAT-PARM2  "
      ngrp = 13
   ELSE IF (Operno == 3 .AND. Kgrp == 1) THEN
      tname = "ACTIVITY    "
   ELSE IF (Operno == 3 .AND. Kgrp == 2) THEN
      tname = "PRINT-INFO  "
   ELSE IF (Operno == 3 .AND. Kgrp == 3) THEN
      tname = "GEN-INFO    "
   ELSE IF (Operno == 3 .AND. Kgrp == 4) THEN
      tname = "HYDR-PARM1  "
   ELSE IF (Operno == 3 .AND. Kgrp == 5) THEN
      tname = "HYDR-PARM2  "
   END IF
   CALL cvarar(i12, tname, i12, tnmbuf)

   !     does this table exist, if not add it
   idno = (Operno * 1000) + ngrp
   CALL getse(idno, i1, srec, erec)
   !       this table does not exist
   IF (srec == 0) CALL estadd(Messfl, tclu, tgrp, ngrp, Operno, i0, srec, erec)

   !     add lines to table for each land or reach segment
   key = srec
   CALL getuci(i0, key, txt)
   IF (Operno == 1 .OR. Operno == 2) THEN
      !       adding a land segment table
      j = 0
      Loop_1_1: DO
         j = j + 1
         cnt = 0
         DO i = 1, NLandu
            IF (Operno == 1 .AND. LAndpi(i) == 1) THEN
               cnt = cnt + 1
               IF (Kgrp == 1) THEN
                  WRITE(txt, 99001) (j * 100) + cnt

                  !     + + + OUTPUT FORMATS + + +
                  99001 FORMAT(2X, i3, "         0    0    1", 9("    0"))
               ELSE IF (Kgrp == 3) THEN
                  WRITE(txt, 99002) (j * 100) + cnt, CLand(i)
                  99002 FORMAT(2X, i3, 5X, a12, "            1    1    1    1    0    0")
               ELSE IF (Kgrp == 11) THEN
                  WRITE(txt, 99008) (j * 100) + cnt, FOrest(i, j), LZsn(i, j), INfilt(i, j), &
                        & LSur(i, j), SLsur(i, j), KVary(i, j), AGwrc(i, j)
               ELSE IF (Kgrp == 13) THEN
                  WRITE(txt, 99008) (j * 100) + cnt, CEpsc(i, j), UZsn(i, j), NSur(i, j), &
                        & INtfw(i, j), IRc(i, j), LZetp(i, j)
               END IF
               IF (cnt == 1 .AND. j == 1) THEN
                  CALL repuci(key, txt)
               ELSE
                  CALL putnxt(i0, txt, key)
               END IF
            ELSE IF (Operno == 2 .AND. LAndpi(i) == 2) THEN
               cnt = cnt + 1
               IF (Kgrp == 1) THEN
                  WRITE(txt, 99003) (j * 100) + cnt
                  99003 FORMAT(2X, i3, "         0    0    1", 3("    0"))
               ELSE IF (Kgrp == 3) THEN
                  WRITE(txt, 99004) (j * 100) + cnt, CLand(i)
                  99004 FORMAT(2X, i3, 5X, a12, "            1    1    1    0    0")
               ELSE IF (Kgrp == 11) THEN
                  WRITE(txt, 99008) (j * 100) + cnt, LSur(i, j), SLsur(i, j), NSur(i, j), &
                        & REtsc(i, j)
               END IF
               IF (cnt == 1 .AND. j == 1) THEN
                  CALL repuci(key, txt)
               ELSE
                  CALL putnxt(i0, txt, key)
               END IF
            END IF
         END DO
         IF (j >= NMetsg) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE IF (Operno == 3) THEN
      !       adding a rchres table
      DO i = 1, NReach
         IF (Kgrp == 1) THEN
            WRITE(txt, 99005) i
            99005 FORMAT(2X, i3, "         1", 9("    0"))
         ELSE IF (Kgrp == 2) THEN
            WRITE(txt, 99006) i, R2hydr(i), R2pyr(i)
            99006 FORMAT(2X, i3, 7X, i3, 52X, i3)
         ELSE IF (Kgrp == 3) THEN
            WRITE(txt, 99007) i, CRch(i), R3nexi(i), R3lkfg(i)
            99007 FORMAT(2X, i3, 5X, a12, 10X, i3, "    1    1    1   26", "    0  ", i3)
         ELSE IF (Kgrp == 4) THEN
            WRITE(txt, 99009) i, (R4hyfg(j, i), j = 1, 19)
            99009 FORMAT(2X, i3, 6X, 4I3, 2X, 5I3, 5X, 5I3, 5X, 5I3)
         ELSE IF (Kgrp == 5) THEN
            WRITE(txt, 99010) i, FTabno(i), LEn(i), DElth(i), STcor(i), KS(i), DB50(i)
            99010 FORMAT(2X, i3, 10X, i5, 5F10.2)
         END IF
         IF (i == 1) THEN
            CALL repuci(key, txt)
         ELSE
            CALL putnxt(i0, txt, key)
         END IF
      END DO
   END IF
   99008 FORMAT(2X, i3, 5X, 7F10.3)

END SUBROUTINE addtab


SUBROUTINE addblb(Messfl, Sclu, Tgrp, Idno, Srec, Erec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Tgrp
   INTEGER :: Idno
   INTEGER :: Srec
   INTEGER :: Erec
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: chstr
   CHARACTER(1), DIMENSION(80) :: chstr1
   INTEGER :: clen, cont, i, im1, initfg, sgrp, tclu
   INTEGER, DIMENSION(25) :: kwdtyp
   CHARACTER(12) :: tname
   EXTERNAL addbat, wmsgtt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     create a block if it does not exist, return starting and
   !     ending records of created block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - cluster number of tables
   !     TGRP   - group number of table
   !     IDNO   - id number for this block
   !     SREC   - starting record of new block
   !     EREC   - ending record of new block

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   im1 = -1

   !     find corresponding keyword
   sgrp = 22
   tclu = 201
   initfg = 1
   clen = 80
   i = 0
   tname = " "
   Loop_1_1: DO
      i = i + 1
      CALL wmsgtt(Messfl, tclu, sgrp, initfg, clen, chstr1, cont)
      READ(chstr, 99001) kwdtyp(i)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(16X, i4)
      !         found keyword we need
      IF (kwdtyp(i) == Idno) tname = chstr(1:12)
      initfg = 0
      clen = 80
      IF (cont/=1 .OR. tname/="            ") THEN

         CALL addbat(Messfl, Sclu, Tgrp, Idno, im1, tname, Srec, Erec)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE addblb


SUBROUTINE putnxt(Itype, Txt, Irec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Itype
   CHARACTER(80) :: Txt
   INTEGER :: Irec
   EXTERNAL getuci, putuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put a line to uci file in memory and advance to next line

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITYPE  - type of record to put
   !     IREC   - record number to write after, returned as this record
   !     TXT    - text to put

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL putuci(Txt, Itype, Irec)
   CALL getuci(Itype, Irec, Txt)

END SUBROUTINE putnxt


SUBROUTINE simnet(Mxrch, Mxlu, Nlandu, Dbglev, Crank, Clarge, Csmall, Arealr, Onr, Onr2r, Ocon, &
      & Oname, Olarea, Otarea, Snr, Snr2r, Scon, Sname, Slarea, Starea, Slaa, Staa, &
      & Otaa, Xid, Xdown, Xup, Xrank, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Mxrch
   INTEGER, INTENT(IN) :: Mxlu
   INTEGER, INTENT(IN) :: Nlandu
   INTEGER, INTENT(IN) :: Dbglev
   INTEGER, INTENT(IN) :: Crank
   REAL, INTENT(IN) :: Clarge
   REAL, INTENT(IN) :: Csmall
   REAL, INTENT(IN), DIMENSION(10, Mxrch) :: Arealr
   INTEGER, INTENT(IN) :: Onr
   INTEGER, INTENT(IN) :: Onr2r
   INTEGER, INTENT(IN), DIMENSION(Mxrch, 2) :: Ocon
   CHARACTER(12), INTENT(IN), DIMENSION(Mxrch) :: Oname
   REAL, INTENT(INOUT), DIMENSION(Mxrch) :: Olarea
   REAL, INTENT(INOUT), DIMENSION(Mxrch) :: Otarea
   INTEGER, INTENT(INOUT) :: Snr
   INTEGER, INTENT(INOUT) :: Snr2r
   INTEGER, INTENT(INOUT), DIMENSION(Mxrch, 2) :: Scon
   CHARACTER(12), INTENT(INOUT), DIMENSION(Mxrch) :: Sname
   REAL, INTENT(INOUT), DIMENSION(Mxrch) :: Slarea
   REAL, INTENT(INOUT), DIMENSION(Mxrch) :: Starea
   REAL, INTENT(INOUT), DIMENSION(Mxlu, Mxrch) :: Slaa
   REAL, INTENT(INOUT), DIMENSION(Mxlu, Mxrch) :: Staa
   REAL, INTENT(INOUT), DIMENSION(Mxlu, Mxrch) :: Otaa
   INTEGER, INTENT(INOUT), DIMENSION(Mxrch) :: Xid
   INTEGER, INTENT(INOUT), DIMENSION(Mxrch) :: Xdown
   INTEGER, INTENT(INOUT), DIMENSION(Mxrch) :: Xup
   INTEGER, INTENT(INOUT), DIMENSION(Mxrch) :: Xrank
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   REAL :: asum, aup, rtarg, rtemp
   REAL, DIMENSION(10) :: asuma, aupa
   CHARACTER(1), DIMENSION(12) :: ctemp
   CHARACTER(12) :: ctmp12
   INTEGER :: donefg, i, idend, idown, itemp, j, jlen, k, l, named, newnum, nord, ntarg, nup, &
         & outlet, rcurr, rdn, rup, tmpdn, tmpup
   INTEGER, DIMENSION(10) :: ndn
   INTEGER, DIMENSION(2, 10) :: rcup
   EXTERNAL carvar, intchr, zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     simplify the reach network by:
   !       - eliminating reaches with few reaches upstream
   !       - maintaining as seperate reaches those that are named,
   !         major branches, or exceed a critical percentage of the
   !         entire basin
   !       - eliminating reaches smaller than a given percentage of
   !         the entire basin
   !     input parameters describe the original reach network,
   !     output parameters describe the simlified reach network.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MXRCH  - maximum number of reaches
   !     MXLU   - maximum number of land uses
   !     NLANDU - number of land uses
   !     DBGLEV - debug level flag: 0-none 1-minimal 5-lots
   !     CRANK  - number of upstream segments which defines a segment rank
   !              significant enough to keep, suggested value is 5.
   !     CLARGE - critical percentage of drainage area of the entire basin
   !              at which a new reach is to be created, suggested 0.2
   !     CSMALL - critical percentage of drainage area of the entire basin,
   !              if less than this value a reach is included in the downstream
   !              reach, suggested 0.02
   !     AREALR - area of each land use contributing to each original reach
   !     ONR    - original number of reach segments
   !     ONR2R  - original number of reach to reach connections
   !     OCON   - original array of source/target pairs for each connection
   !     ONAME  - array of reach names for each segment in original network
   !     OLAREA - local area upstream of each original reach
   !     OTAREA - total area upstream of each original reach
   !     SNR    - simplified number of reaches
   !     SNR2R  - number of connections in simplified network
   !     SCON   - array of reach to reach connections in simplified network
   !     SNAME  - array of reach names for each segment in simplified network
   !     SLAREA - local area upstream of each reach in simplified network
   !     STAREA - total area upstream of each reach in simplified network
   !     SLAA   - array of area of each land use for each reach in new network
   !     STAA   - array of total area upstream for each reach in new network
   !     OTAA   - array of total area upstream for each reach in orig network
   !     XID    - for each reach in original network, reach number of associated
   !              reach in simplified network, 0 if dropped from network
   !     XDOWN  - for each reach of simplified network, id number of
   !              downstream most segment in original network
   !     XUP    - for each reach of simplified network, id number of
   !              upstream most segment in original network
   !     XRANK  - rank for each reach in original network, defined as highest
   !              number of upstream reaches in a single path
   !     RETCOD - return code  2 - multiple outlets
   !                           3 - triple junction

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +
   !     from hass library 'util'

   !     + + + END SPECIFICATIONS + + +

   !     WRITE (*,*) 'UCICRE:SIMNET'
   !     initialize variables to zero
   CALL zipr(Mxrch, 0.0, Otarea)
   CALL zipr(Mxrch, 0.0, Olarea)
   CALL zipi(Mxrch, 0, Xrank)
   CALL zipi(Mxrch, 0, Xid)
   CALL zipr(Mxrch * Mxlu, 0.0, Slaa)
   CALL zipr(Mxrch * Mxlu, 0.0, Staa)
   CALL zipr(Mxrch * Mxlu, 0.0, Otaa)
   Snr2r = 0
   Retcod = 0

   !     calculate local and cumulative areas for each reach, count highest
   !     number of upstream segments along one path, and identify outlet
   outlet = 0
   DO j = 1, Onr
      !       do for each reach in original network
      DO i = 1, Nlandu
         !         sum areas for each land use contributing to each reach
         Olarea(j) = Olarea(j) + Arealr(i, j)
      END DO
      Otarea(j) = Otarea(j) + Olarea(j)
      DO l = 1, Nlandu
         Otaa(l, j) = Otaa(l, j) + Arealr(l, j)
      END DO
      rup = j
      i = 1
      k = 0
      Loop_2_1: DO
         !         look through each reach to reach connection
         IF (rup == Ocon(i, 1)) THEN
            rdn = Ocon(i, 2)
            Otarea(rdn) = Otarea(rdn) + Olarea(j)
            DO l = 1, Nlandu
               Otaa(l, rdn) = Otaa(l, rdn) + Arealr(l, j)
            END DO
            k = k + 1
            IF (k > Xrank(rdn)) Xrank(rdn) = k
            rup = rdn
            i = 1
         ELSE
            i = i + 1
         END IF
         IF (i > Onr2r) THEN
            !       been through every reach to reach connection
            IF (outlet == 0) THEN
               !         save this reach number as the outlet
               outlet = rup
            ELSE IF (outlet/=rup) THEN
               !          WRITE (*,*) 'UCICRE:SIMNET:multiple outlets found',OUTLET,RUP
               Retcod = 2
            END IF
            EXIT Loop_2_1
         END IF
      END DO Loop_2_1
   END DO

   IF (Retcod == 0) THEN
      IF (Dbglev >= 5) THEN
         !         write debug info
         !          DO 30 J = 1,ONR
         !            WRITE(99,*)'UCICRE:SIMNET:R:L,T,O:',
         !     #                  J,OLAREA(J),OTAREA(J),XRANK(J)
         ! 30       CONTINUE
      END IF

      !       eliminate needless reaches
      !         write debug info
      IF (Dbglev >= 1) WRITE(99, *) "UCICRE:SIMNET:OUTLET at:", outlet
      !       first reach is the outlet
      rcurr = outlet
      Snr = 1
      Slarea(Snr) = Olarea(rcurr)
      Starea(Snr) = Otarea(rcurr)
      DO l = 1, Nlandu
         Slaa(l, Snr) = Arealr(l, rcurr)
         Staa(l, Snr) = Otaa(l, rcurr)
      END DO
      Xdown(Snr) = rcurr
      !       check to see if it is named
      READ(Oname(rcurr), 99001, ERR=50) itemp
      CALL intchr(Snr, 12, 1, jlen, ctemp)
      CALL carvar(12, ctemp, 12, Sname(Snr))
      GOTO 100
      50 Sname(Snr) = Oname(rcurr)
      !       find sources to this reach
      100 nord = 1
      ndn(nord) = rcurr
      Loop_1_2: DO
         Xid(rcurr) = Snr
         nup = 0
         DO i = 1, Onr2r
            !           look through each connection
            IF (Ocon(i, 2) == rcurr) THEN
               !             found a source to the current reach
               rup = Ocon(i, 1)
               !             check to see if it is named
               READ(Oname(Ocon(i, 1)), 99001, ERR=105) itemp
               named = 0
               GOTO 110
               !                write(*,*) 'named',ONAME(OCON(I,1))
               !                write(*,*) 'rank',xrank(rup)
               105 named = 1
               110 IF (Xrank(rup) < Crank) THEN
                  !               too small, add area to this reach
                  Slarea(Snr) = Slarea(Snr) + Otarea(Ocon(i, 1))
                  DO l = 1, Nlandu
                     Slaa(l, Snr) = Slaa(l, Snr) + Otaa(l, Ocon(i, 1))
                  END DO
                  !                IF (DBGLEV.GE.5) THEN
                  !                  WRITE(99,*) 'UCICRE:SIMNET:local',
                  !     #                      RUP,XRANK(RUP),SLAREA(SNR),OTAREA(OCON(I,1))
                  !                END IF
               ELSE
                  !               count number of upstream reaches
                  nup = nup + 1
                  IF (nup == 3) THEN
                     WRITE(99, *) "UCICRE:SIMNET:Problem:Triple Junc", rcurr
                     Retcod = 3
                  ELSE IF (nup == 2) THEN
                     !                 two upstream reaches of significant size
                     IF (Xrank(rup) < Xrank(rcup(1, nord))) THEN
                        rcup(2, nord) = rcup(1, nord)
                        rcup(1, nord) = Ocon(i, 1)
                        !                    IF (DBGLEV.GE.5) THEN
                        !                      WRITE(99,*) 'UCICRE:SIMNET:trib ',
                        !     #                             RUP,XRANK(RUP),NUP
                        !                    END IF
                     ELSE
                        rcup(2, nord) = Ocon(i, 1)
                        !                    IF (DBGLEV.GE.5) THEN
                        !                      WRITE(99,*) 'UCICRE:SIMNET:main ',
                        !     #                             RUP,XRANK(RUP),NUP
                        !                    END IF
                     END IF
                  ELSE
                     rcup(1, nord) = Ocon(i, 1)
                     !                  IF (DBGLEV.GE.5) THEN
                     !                    WRITE(99,*) 'UCICRE:SIMNET:main?',
                     !     #                         NORD,RUP,I,RCUP(1,NORD),XRANK(RUP),NUP
                     !                  END IF
                  END IF
               END IF
            END IF
         END DO
         IF (Retcod == 0) THEN
            !           finished looking through all reach connections
            IF (nup == 0) THEN
               !             top of (sub)watershed here
               !              IF (DBGLEV.GE.1) THEN
               !                WRITE(99,*) 'UCICRE:SIMNET:new*1',
               !     #                SNR,NORD,RCURR,NDN(NORD),STAREA(SNR),SLAREA(SNR)
               !              END IF
               Snr = Snr + 1
               nord = nord - 1
               IF (nord > 0) THEN
                  !               new reach here
                  Xup(Snr - 1) = rcurr
                  rcurr = rcup(2, nord)
                  ndn(nord) = rcurr
                  Slarea(Snr) = Olarea(rcurr)
                  Starea(Snr) = Otarea(rcurr)
                  DO l = 1, Nlandu
                     Slaa(l, Snr) = Arealr(l, rcurr)
                     Staa(l, Snr) = Otaa(l, rcurr)
                  END DO
                  !               check to see if it is named
                  READ(Oname(rcurr), 99001, ERR=112) itemp
                  CALL intchr(Snr, 12, 1, jlen, ctemp)
                  CALL carvar(12, ctemp, 12, Sname(Snr))
                  GOTO 114
                  112 Sname(Snr) = Oname(rcurr)
                  114 Xdown(Snr) = rcurr
               ELSE
                  Xup(Snr - 1) = rcurr
                  !                IF (DBGLEV.GE.5) THEN
                  !                  WRITE(99,*) 'at the big top'
                  !                END IF
               END IF
            ELSE IF (nup == 1) THEN
               !             no reach boundary here
               IF (named == 1) THEN
                  !               named reach
                  !                write(*,*) 'named, dont add'
                  !                IF (DBGLEV.GE.5) THEN
                  !                  WRITE(99,*) 'UCICRE:SIMNET:named',RCUP(1,NORD)
                  !                END IF
                  !                IF (DBGLEV.GE.1) THEN
                  !                  WRITE(99,*) 'UCICRE:SIMNET:named',
                  !     #                  SNR,NORD,RCURR,NDN(NORD),STAREA(SNR),SLAREA(SNR)
                  !                END IF
                  Xup(Snr) = rcurr
                  Snr = Snr + 1
                  rcurr = rcup(1, nord)
                  Slarea(Snr) = Olarea(rcurr)
                  Starea(Snr) = Otarea(rcurr)
                  DO l = 1, Nlandu
                     Slaa(l, Snr) = Arealr(l, rcurr)
                     Staa(l, Snr) = Otaa(l, rcurr)
                  END DO
                  Sname(Snr) = Oname(rcurr)
                  Xdown(Snr) = rcurr
                  ndn(nord) = rcurr
               ELSE
                  !               not named, just add to existing reach
                  rcurr = rcup(1, nord)
                  Slarea(Snr) = Slarea(Snr) + Olarea(rcurr)
                  DO l = 1, Nlandu
                     Slaa(l, Snr) = Slaa(l, Snr) + Arealr(l, rcurr)
                  END DO
                  !                IF (DBGLEV.GE.5) THEN
                  !                  WRITE(99,*) 'UCICRE:SIMNET:nobnd',
                  !     #                  RCURR,XRANK(RCURR),SLAREA(SNR),OLAREA(RCURR)
                  !                END IF
               END IF
            ELSE IF (nup == 2) THEN
               !             reach boundary here
               !              IF (DBGLEV.GE.5) THEN
               !                WRITE(99,*) 'UCICRE:SIMNET:branc',(RCUP(J,NORD),J=1,NUP)
               !              END IF
               !              IF (DBGLEV.GE.1) THEN
               !                WRITE(99,*) 'UCICRE:SIMNET:new*2',
               !     #                SNR,NORD,RCURR,NDN(NORD),STAREA(SNR),SLAREA(SNR)
               !              END IF
               Xup(Snr) = rcurr
               Snr = Snr + 1
               rcurr = rcup(1, nord)
               Slarea(Snr) = Olarea(rcurr)
               Starea(Snr) = Otarea(rcurr)
               DO l = 1, Nlandu
                  Slaa(l, Snr) = Arealr(l, rcurr)
                  Staa(l, Snr) = Otaa(l, rcurr)
               END DO
               !             check to see if it is named
               READ(Oname(rcurr), 99001, ERR=115) itemp
               CALL intchr(Snr, 12, 1, jlen, ctemp)
               CALL carvar(12, ctemp, 12, Sname(Snr))
               GOTO 120
               115 Sname(Snr) = Oname(rcurr)
               120 Xdown(Snr) = rcurr
               nord = nord + 1
               ndn(nord) = rcurr
            END IF
         END IF
         IF (nord <= 0 .OR. Retcod/=0) EXIT Loop_1_2
      END DO Loop_1_2
   END IF

   IF (Retcod == 0) THEN
      Snr = Snr - 1
      !       find connections downstream of each new segment
      DO j = 2, Snr
         DO i = 1, Onr2r
            IF (Ocon(i, 1) == Xdown(j)) THEN
               !             add this connection to list of new connections
               Snr2r = Snr2r + 1
               Scon(Snr2r, 1) = Xid(Ocon(i, 1))
               Scon(Snr2r, 2) = Xid(Ocon(i, 2))
            END IF
         END DO
      END DO

      !        do 99 i = 1,snr
      !          write(*,*) snr,sname(i)
      ! 99     continue

      !       if percentage of total area exceeds threshold, create new reach
      IF (Snr > 1) THEN
         i = 1
         140 IF ((Slarea(i) / Otarea(outlet)) > Clarge) THEN
            !             calculate ideal size of new reach and target area
            ntarg = int((Slarea(i) / Otarea(outlet)) / Clarge) + 1
            rtarg = Slarea(i) / float(ntarg)
            !             find reaches upstream of i
            aup = 0.0
            DO l = 1, Nlandu
               aupa(l) = 0.0
            END DO
            DO j = 1, Snr2r
               IF (Scon(j, 2) == i) THEN
                  aup = aup + Starea(Scon(j, 1))
                  DO l = 1, Nlandu
                     aupa(l) = aupa(l) + Staa(l, Scon(j, 1))
                  END DO
               END IF
            END DO
            asum = Otarea(Xup(i)) - aup
            DO l = 1, Nlandu
               asuma(l) = Otaa(l, Xup(i)) - aupa(l)
            END DO
            IF (asum < rtarg) THEN
               tmpdn = Xup(i)
               !                 look downstream and add some more area
               145 tmpup = tmpdn
               j = 0
               Loop_1_5: DO
                  j = j + 1
                  IF (Ocon(j, 1) == tmpup) THEN
                     tmpdn = Ocon(j, 2)
                     asum = Otarea(tmpdn) - aup
                     DO l = 1, Nlandu
                        asuma(l) = Otaa(l, tmpdn) - aupa(l)
                     END DO
                     j = Onr2r
                  END IF
                  IF (j >= Onr2r) THEN
                     IF (asum < rtarg) GOTO 145
                     !               found our target area
                     IF (asum < (0.9 * Slarea(i))) THEN
                        !                 okay to create a new reach
                        newnum = i + 1
                        Snr = Snr + 1
                        DO j = Snr, newnum + 1, -1
                           Xup(j) = Xup(j - 1)
                           Xdown(j) = Xdown(j - 1)
                           Slarea(j) = Slarea(j - 1)
                           Starea(j) = Starea(j - 1)
                           DO l = 1, Nlandu
                              Slaa(l, j) = Slaa(l, j - 1)
                              Staa(l, j) = Staa(l, j - 1)
                           END DO
                           Sname(j) = Sname(j - 1)
                           READ(Sname(j), 99001, ERR=146) itemp
                           !                   not named
                           CALL intchr(j, 12, 1, jlen, ctemp)
                           CALL carvar(12, ctemp, 12, Sname(j))
                        146 END DO
                        Xup(newnum) = Xup(i)
                        Xdown(newnum) = tmpdn
                        Starea(newnum) = asum + aup
                        Slarea(newnum) = asum
                        DO l = 1, Nlandu
                           Staa(l, newnum) = asuma(l) + aupa(l)
                           Slaa(l, newnum) = asuma(l)
                        END DO
                        CALL intchr(newnum, 12, 1, jlen, ctemp)
                        CALL carvar(12, ctemp, 12, Sname(newnum))
                        DO j = 1, Onr
                           IF (Xid(j) >= newnum) THEN
                              Xid(j) = Xid(j) + 1
                           ELSE IF (j == Xdown(newnum)) THEN
                              Xid(j) = newnum
                           END IF
                           IF (Xid(j) == i .AND. j/=Xdown(i)) THEN
                              !                     see if associated with new reach
                              tmpdn = j
                              148 k = 0
                              Loop_3_3: DO
                                 k = k + 1
                                 IF (Ocon(k, 1) == tmpdn) THEN
                                    tmpdn = Ocon(k, 2)
                                    k = Onr2r
                                 END IF
                                 IF (k >= Onr2r) THEN
                                    IF (tmpdn == Xdown(newnum)) THEN
                                       Xid(j) = newnum
                                       donefg = 1
                                    ELSE IF (tmpdn == Xdown(i)) THEN
                                       donefg = 1
                                    ELSE
                                       donefg = 0
                                    END IF
                                    IF (donefg/=0) EXIT Loop_3_3
                                    GOTO 148
                                 END IF
                              END DO Loop_3_3
                           END IF
                        END DO
                        !                 set new connections
                        DO j = 1, Snr2r
                           IF (Scon(j, 1) >= newnum) Scon(j, 1) = Scon(j, 1) + 1
                           IF (Scon(j, 2) >= newnum) Scon(j, 2) = Scon(j, 2) + 1
                           IF (Scon(j, 2) == i) Scon(j, 2) = newnum
                        END DO
                        Snr2r = Snr2r + 1
                        Scon(Snr2r, 1) = newnum
                        Scon(Snr2r, 2) = i
                        !                 reset values for original reach
                        Slarea(i) = Slarea(i) - Slarea(newnum)
                        DO l = 1, Nlandu
                           Slaa(l, i) = Slaa(l, i) - Slaa(l, newnum)
                        END DO
                        j = 0
                        Loop_2_4: DO
                           j = j + 1
                           IF (Ocon(j, 1) == Xdown(newnum)) THEN
                              Xup(i) = Ocon(j, 2)
                              j = Onr2r
                           END IF
                           IF (j >= Onr2r) EXIT Loop_2_4
                        END DO Loop_2_4
                     ELSE
                        !                 this reach is unbreakable
                        i = i + 1
                     END IF
                     EXIT Loop_1_5
                  END IF
               END DO Loop_1_5
            ELSE
               i = i + 1
            END IF
         ELSE
            i = i + 1
         END IF
         IF (i <= Snr) GOTO 140
      END IF

      !        do 98 i = 1,snr
      !          write(*,*) snr,sname(i)
      ! 98     continue

      !       eliminate reaches smaller than critial area
      i = 2
      150 READ(Sname(i), 99001, ERR=200) itemp
      !         not named
      named = 0
      GOTO 250
      200 named = 1
      250 IF ((Slarea(i) / Starea(1)) < Csmall .AND. named == 0) THEN
         !           this reach is too small, add to downstream
         DO j = 1, Snr2r
            IF (Scon(j, 1) == i) THEN
               !               this is the connection
               idown = Scon(j, 2)
               Slarea(idown) = Slarea(idown) + Slarea(i)
               DO l = 1, Nlandu
                  Slaa(l, idown) = Slaa(l, idown) + Slaa(l, i)
               END DO
               !               now eliminate this reach from all arrays
               DO k = 1, Onr
                  IF (Xid(k) == i) THEN
                     Xid(k) = idown
                  ELSE IF (Xid(k) > i) THEN
                     Xid(k) = Xid(k) - 1
                  END IF
               END DO
               Snr = Snr - 1
               idend = Xdown(i)
               DO k = i, Snr
                  Slarea(k) = Slarea(k + 1)
                  Starea(k) = Starea(k + 1)
                  DO l = 1, Nlandu
                     Slaa(l, k) = Slaa(l, k + 1)
                     Staa(l, k) = Staa(l, k + 1)
                  END DO
                  Xdown(k) = Xdown(k + 1)
                  Xup(k) = Xup(k + 1)
                  Sname(k) = Sname(k + 1)
                  READ(Sname(k), 99001, ERR=255) itemp
                  !                 not named
                  CALL intchr(k, 12, 1, jlen, ctemp)
                  CALL carvar(12, ctemp, 12, Sname(k))
               255 END DO
            END IF
         END DO
         !           now fix connections involving this reach
         j = 1
         Loop_1_6: DO
            IF (Scon(j, 1) == i) THEN
               !               eliminate this record
               Snr2r = Snr2r - 1
               DO k = j, Snr2r
                  Scon(k, 1) = Scon(k + 1, 1)
                  Scon(k, 2) = Scon(k + 1, 2)
               END DO
            ELSE IF (Scon(j, 2) == i) THEN
               !               change target to downstream reach
               Scon(j, 2) = idown
               Xdown(Scon(j, 1) - 1) = idend
            ELSE
               j = j + 1
            END IF
            IF (j > Snr2r) THEN
               !           connection numbers higher than i need to be decremented
               DO k = 1, Snr2r
                  IF (Scon(k, 1) >= i) Scon(k, 1) = Scon(k, 1) - 1
                  IF (Scon(k, 2) >= i) Scon(k, 2) = Scon(k, 2) - 1
               END DO
               EXIT Loop_1_6
            END IF
         END DO Loop_1_6
      ELSE
         i = i + 1
      END IF
      IF (i < Snr) GOTO 150

      !       new network has been numbered starting at the outlet,
      !       reverse order to follow hspf convention
      DO i = 1, Onr
         !           reverse numbering of these reaches
         IF (Xid(i)/=0) Xid(i) = Snr + 1 - Xid(i)
      END DO
      DO i = 1, Snr2r
         !         reverse numbering of these reaches
         Scon(i, 1) = Snr + 1 - Scon(i, 1)
         Scon(i, 2) = Snr + 1 - Scon(i, 2)
      END DO
      DO i = 1, Snr / 2
         !         reverse order of these array values
         rtemp = Slarea(i)
         Slarea(i) = Slarea(Snr + 1 - i)
         Slarea(Snr + 1 - i) = rtemp
         DO l = 1, Nlandu
            rtemp = Slaa(l, i)
            Slaa(l, i) = Slaa(l, Snr + 1 - i)
            Slaa(l, Snr + 1 - i) = rtemp
         END DO
         rtemp = Starea(i)
         Starea(i) = Starea(Snr + 1 - i)
         Starea(Snr + 1 - i) = rtemp
         itemp = Xdown(i)
         Xdown(i) = Xdown(Snr + 1 - i)
         Xdown(Snr + 1 - i) = itemp
         itemp = Xup(i)
         Xup(i) = Xup(Snr + 1 - i)
         Xup(Snr + 1 - i) = itemp
         ctmp12 = Sname(i)
         Sname(i) = Sname(Snr + 1 - i)
         Sname(Snr + 1 - i) = ctmp12
      END DO
      DO i = 1, Snr
         !         rename reaches according to new order
         READ(Sname(i), 99001, ERR=300) itemp
         !         not named
         CALL intchr(i, 12, 1, jlen, ctemp)
         CALL carvar(12, ctemp, 12, Sname(i))
      300 END DO
   END IF

   DO l = 1, 20
      WRITE(99, *) "SIMNET SLAREA ", Slarea(l)
   END DO

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(i12)

END SUBROUTINE simnet


SUBROUTINE exsmak
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXSTRM = 10, MXSITE = 20, MXCAL = 20, MXCOV = 6, MXSEN = 20, MXLINE = 10
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(MXLINE) :: adsn
   INTEGER, DIMENSION(2) :: arhlog, ivar, varcnt
   REAL, DIMENSION(MXSITE) :: barea
   CHARACTER(1) :: blnk
   INTEGER :: bufmax, cursit, datcnt, dcnvfg, dtran, i, i0, i1, i12, i64, k, nanal, nsite, nstats, &
         & nvals, nwdm, odsn, outfl, outlet, qflag, retcod, saind, salen, ts, tu, uncald
   CHARACTER(8), DIMENSION(MXCAL * MXSITE) :: calinm, sitenm
   INTEGER, DIMENSION(6) :: enddt, start
   INTEGER, DIMENSION(6, MXSTRM) :: enstrm, ststrm
   CHARACTER(1), DIMENSION(64) :: file1
   CHARACTER(64) :: filnam, ucipth
   REAL :: fstrm
   INTEGER, DIMENSION(1000) :: indx
   INTEGER, DIMENSION(12) :: ipctfg
   INTEGER, DIMENSION(23) :: isubjc
   INTEGER, EXTERNAL :: lenstr
   CHARACTER(4), DIMENSION(1) :: lwdid
   INTEGER, DIMENSION(MXCOV) :: mapcov
   INTEGER, DIMENSION(MXSEN) :: plclr, plntyp, ppatrn, psymbl
   CHARACTER(8) :: pltpre
   REAL, DIMENSION(12) :: rchnge
   REAL, DIMENSION(100, 19) :: rderr
   REAL, DIMENSION(MXSTRM) :: rdum1, rdum2, rdum3
   REAL, DIMENSION(12, 19) :: rerror
   REAL, DIMENSION(10) :: rertrm
   REAL, DIMENSION(33 * MXSITE) :: rhsdt1
   REAL, DIMENSION(2) :: rlat, rlng
   REAL, DIMENSION(100) :: rparm1, rparm2
   CHARACTER(1), DIMENSION(20, MXSITE) :: sitnam
   REAL, DIMENSION(MXCAL * MXSITE, 33) :: stat1
   INTEGER, DIMENSION(MXSITE) :: statdn
   REAL, DIMENSION(1000) :: yx
   EXTERNAL carvar, cmstrm, cvarar, exsnew, hsxini, hsxput, timdif, tsbget, tsbtim, tsbwds, &
         & wdbsgc, winini, zipc, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     make the exs file for this basin

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i12 = 12
   i64 = 64
   blnk = " "

   !     open .exs file
   outfl = 50
   OPEN(UNIT = outfl, FILE="basin.exs")
   !     set default uci path
   ucipth = " "
   INQUIRE(UNIT = outfl, NAME=filnam)
   CALL cvarar(i64, filnam, i64, file1)
   i = lenstr(i64, file1)
   CALL carvar(i - 9, file1, i - 9, ucipth)

   !     initialize exs file
   CALL hsxini(MXSITE, isubjc, rertrm, statdn, rhsdt1)
   !     initialize history and sensitivity analyses
   CALL exsnew(nstats, rchnge, rerror, ivar, dcnvfg)
   !     init windows
   CALL winini
   !     initialize other parameters
   nanal = 0
   mapcov(1) = 3
   mapcov(2) = 10
   mapcov(3) = 0
   mapcov(4) = 4
   mapcov(5) = 5
   mapcov(6) = 0
   arhlog(1) = 1
   arhlog(2) = 1
   rlat(1) = 24
   rlat(2) = 50
   rlng(1) = 66
   rlng(2) = 125
   CALL zipi(MXSEN, i0, plntyp)
   CALL zipi(MXSEN, i0, ppatrn)
   CALL zipi(MXSEN, i0, psymbl)
   CALL zipi(MXSEN, i0, plclr)
   nwdm = 1
   lwdid(1) = "WDM1"
   pltpre = "basin   "
   uncald = 1
   CALL zipi(i12, i0, ipctfg)

   !     call routine to set storms
   start(1) = SDatim(1)
   start(2) = SDatim(2)
   start(3) = SDatim(3)
   start(4) = SDatim(4)
   start(5) = SDatim(5)
   start(6) = 0
   enddt(1) = EDatim(1)
   enddt(2) = EDatim(2)
   enddt(3) = EDatim(3)
   enddt(4) = EDatim(4)
   enddt(5) = EDatim(5)
   enddt(6) = 0
   fstrm = 99.0
   bufmax = 1000
   !     figure out which dsn to use
   DO i = 1, NReach
      IF (RChdsn(i, 1)/=0) THEN
         !         have data here
         outlet = 1
         DO k = 1, NRconn
            !           check each reach to reach connection
            !             this reach is a source to another reach, not outlet
            IF (i == R2rcon(k, 1)) outlet = 0
         END DO
         !           found outlet
         IF (outlet == 1) odsn = RChdsn(i, 1)
      END IF
   END DO
   tu = 4
   ts = 1
   dtran = 0
   qflag = 31
   datcnt = 0
   CALL timdif(start, enddt, tu, ts, nvals)
   CALL tsbtim(tu, ts, dtran, qflag)
   CALL tsbwds(WDmsfl, odsn)
   CALL tsbget(start, nvals, yx, retcod)
   IF (nvals > bufmax) nvals = bufmax
   !       need at least 100 values to search for storms
   IF (nvals >= 100 .AND. retcod >= 0) CALL cmstrm(start, enddt, MXSTRM, MXSTRM, fstrm, bufmax, yx,&
         & ts, tu, nvals, indx, datcnt, ststrm, enstrm, rdum1, rdum2, rdum3)
   IF (datcnt == 0) THEN
      !       no storm dates found
      datcnt = 1
      ststrm(1, 1) = SDatim(1)
      ststrm(2, 1) = SDatim(2)
      ststrm(3, 1) = SDatim(3)
      ststrm(4, 1) = SDatim(4)
      ststrm(5, 1) = SDatim(5)
      ststrm(6, 1) = 0
      enstrm(1, 1) = EDatim(1)
      enstrm(2, 1) = EDatim(2)
      enstrm(3, 1) = EDatim(3)
      enstrm(4, 1) = EDatim(4)
      enstrm(5, 1) = EDatim(5)
      enstrm(6, 1) = 0
   END IF

   !     set output locations with upstream areas
   nsite = 0
   DO i = 1, NReach
      IF (RChdsn(i, 1)/=0) THEN
         !         count this output location
         nsite = nsite + 1
         saind = 290
         salen = 8
         CALL wdbsgc(WDmsfl, RChdsn(i, 1), saind, salen, sitnam(1, nsite), retcod)
         CALL zipc(i12, blnk, sitnam(9, nsite))
         !         store area upstream of this reach
         barea(nsite) = UParea(i)
      END IF
   END DO
   IF (nsite > 0) THEN
      cursit = 1
   ELSE
      cursit = 0
   END IF
   !     write out exs file
   CALL hsxput(outfl, MXSEN, MXCOV, MXLINE, MXCAL, MXSITE, MXSTRM, i1, plclr, plntyp, psymbl, &
         & ppatrn, arhlog, mapcov, rlat, rlng, ucipth, ivar, rparm1, rparm2, rderr, varcnt, &
         & uncald, rchnge, rerror, ipctfg, isubjc, rertrm, nstats, stat1, sitenm, calinm, &
         & barea, nsite, cursit, datcnt, nwdm, dcnvfg, ststrm, enstrm, statdn, sitnam, pltpre, &
         & lwdid, WDmnam, CScen, nanal, adsn, retcod)

   !     close file
   CLOSE(UNIT = outfl)

END SUBROUTINE exsmak


SUBROUTINE giswrt(Mxr, Mxlu, Newid, Nr, Nlu, Xlarea, Xname, Xdown, Xup, Xncon, Xrconn, Funrch, &
      & Funare, Funcon)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXTS.INC'
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxr
   INTEGER, INTENT(IN) :: Mxlu
   INTEGER, INTENT(IN), DIMENSION(Mxr) :: Newid
   INTEGER, INTENT(IN) :: Nr
   INTEGER, INTENT(IN) :: Nlu
   REAL, INTENT(IN), DIMENSION(Mxlu, Mxr) :: Xlarea
   CHARACTER(12), INTENT(IN), DIMENSION(Mxr) :: Xname
   INTEGER, INTENT(IN), DIMENSION(Mxr) :: Xdown
   INTEGER, INTENT(IN), DIMENSION(Mxr) :: Xup
   INTEGER, INTENT(IN) :: Xncon
   INTEGER, INTENT(IN), DIMENSION(Mxr, 2) :: Xrconn
   INTEGER, INTENT(IN) :: Funrch
   INTEGER, INTENT(IN) :: Funare
   INTEGER, INTENT(IN) :: Funcon
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: ctxt80
   INTEGER :: file, i, j
   REAL :: tdelth, tlen
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     write new version of gis files

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NEWID  - array of new reach ids
   !     NR     - number of new reaches
   !     NLU    - number of land uses
   !     XLAREA - array of local areas for each new reach
   !     XNAME  - array of new reach names
   !     XDOWN  - downstream most reach in each new reach
   !     XUP    - upstream most reach in each new reach
   !     XNCON  - new number of reach to reach connections
   !     XRCONN - array of reach to reach connections
   !     FUNRCH - file unit number for new reach file
   !     FUNARE - file unit number for new area file
   !     FUNCON - file unit number for new connection file

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   !     write out new reach file
   file = Funrch
   !     write header
   ctxt80 = " "
   WRITE(file, 99004) ctxt80
   !     write units line
   WRITE(file, 99004) ctxt80
   !     write record for each reach
   DO i = 1, Nr
      tdelth = 0.0
      tlen = 0.0
      DO j = 1, NReach
         IF (Newid(j) == i) THEN
            tdelth = tdelth + DElth(j)
            tlen = tlen + LEn(j)
         END IF
      END DO
      WRITE(file, 99002) Xname(i), RChmet(Xdown(i)), tlen, tdelth, UPelev(Xup(i)), &
            & DNelev(Xdown(i)), UPlat(Xup(i)), UPlon(Xup(i)), DNlat(Xdown(i)), &
            & DNlon(Xdown(i))
      99002 FORMAT(a12, 3X, i5, 2F10.3, 2F10.2, 4F10.5)
   END DO

   !     write out new area file
   file = Funare
   !     write header
   ctxt80 = " "
   WRITE(file, 99004) ctxt80
   !     write units line
   WRITE(file, 99004) ctxt80
   !     write record for each reach
   DO i = 1, Nr
      WRITE(file, 99003) Xname(i), (Xlarea(j, i), j = 1, Nlu)
      99003 FORMAT(a8, 2X, 10F10.2)
   END DO

   !     write out new reach connection file
   file = Funcon
   !     write header line
   WRITE(file, 99004) ctxt80
   DO i = 1, Xncon
      WRITE(file, 99001) Xname(Xrconn(i, 1)), Xname(Xrconn(i, 2))

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(a8, 2X, a8)
   END DO
   99004 FORMAT(a80)

END SUBROUTINE giswrt
