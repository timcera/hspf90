SUBROUTINE zrecin(Ifltab, Iout, Ilevel, Cpath, Ibuff, Kbuff, Lfound)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdssnz_state
   USE hec_zdssiz_state
   USE hec_zdsscz_state
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   INTEGER, INTENT(INOUT) :: Iout
   INTEGER, INTENT(INOUT) :: Ilevel
   CHARACTER(*) :: Cpath
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ibuff
   INTEGER, INTENT(INOUT) :: Kbuff
   LOGICAL, INTENT(OUT) :: Lfound
   !
   ! Local variable declarations
   !
   REAL :: base, prec
   CHARACTER(80) :: cscrat
   INTEGER :: idcpre, imeth, isize, ist, istat, jsize, n, nchead, ndata, nelms, nihead, nuhead
   LOGICAL :: lbase, ldelta, lrpeat, lsigdt
   EXTERNAL chrlnb, dhinfo, holchr, zgtrec, zrdinf
   !
   ! End of declarations
   !

   !     Print out record information
   !     Written by Bill Charley at HEC, 1990.

   !     Example output:

   !  Record Found:
   !  /MUSKINGUM/ZANF5/PRECIP-INC/01JAN1970/12HOUR/OBS/
   ! Regular-interval time series; Tag: T14; Precision: 2; Password Applied
   !  Last Written on 02JAN85,  at 11:19  by Program:  NONE
   !  Version:   8;  Number of Data:   60;  Space Allocated:  20
   !  Compressed to 43%
   !  Compression Method:  3;  Delta + Repeat
   !  Precision:  -2;  Base:  0.000;  Size: 2

   !  Record Found:
   !  /MUSKINGUM/ZANF5/FLOW/01JAN1990/1HOUR/OBS/
   ! Regular-interval time series; Tag: T14; Precision: 2; Password Applied
   !  Last Written on 02JAN85,  at 11:19  by Program:  NONE
   !  Version:   6;  Number of Data:  744;  Space Allocated: 1440
   !  Data qualilty flags set

   !     INTEGER*6 IFLTAB(*), IBUFF(*)
   !     INTEGER IFLTAB(*), IBUFF(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 11) WRITE(MUnit, 99001) Ifltab(KUnit), Cpath
   99001 FORMAT(t6, "-----DSS---Debug: Enter ZRECIN", /, t10, "UNIT =", i4, "  PATH: ", a)

   !     IF (IFLTAB(1).NE.6) THEN
   !     WRITE (MUNIT, *)'ZRECIN:  DSS file is not version 6!'
   !     RETURN
   !     ENDIF

   CALL zrdinf(Ifltab, Cpath, nuhead, ndata, istat)
   IF (istat == 0) THEN
      Lfound = .TRUE.
   ELSE
      Lfound = .FALSE.
   END IF

   IF (Lfound) THEN

      WRITE(Iout, 99002) Cpath
      99002 FORMAT(" Record Found:", /, 1X, a)

      IF (Ilevel >= 2) THEN

         nihead = INfo(NPpwrd + KInihe)
         nchead = INfo(NPpwrd + KInche)
         nuhead = INfo(NPpwrd + KInuhe)
         ndata = INfo(NPpwrd + KIndat)

         IType = INfo(NPpwrd + KItype)
         CALL holchr(INfo(NPpwrd + KItag), 1, NTagc, CTag, 1)

         ! Regular-interval time series; Tag: T14; Precision: 2; Password Applied
         IF (IType == 100) THEN
            WRITE(cscrat, 99003) CTag(1:NTagc)
            99003 FORMAT(" Regular-interval time series;  Tag: ", a)
         ELSE IF (IType == 110) THEN
            WRITE(cscrat, 99004) CTag(1:NTagc)
            99004 FORMAT(" Irregular-interval time series;  Tag: ", a)
         ELSE IF (IType == 200) THEN
            WRITE(cscrat, 99005) CTag(1:NTagc)
            99005 FORMAT(" Paired Data;  Tag: ", a)
         ELSE IF (IType == 300) THEN
            WRITE(cscrat, 99006) CTag(1:NTagc)
            99006 FORMAT(" Text Data;  Tag: ", a)
         ELSE
            WRITE(cscrat, 99007) CTag(1:NTagc)
            99007 FORMAT(" Undefined data type;  Tag: ", a)
         END IF

         IF ((INfo(NPpwrd + KIprec) > 0) .AND. (INfo(NPpwrd + KIprec) <= 8)) THEN
            CALL chrlnb(cscrat, n)
            WRITE(cscrat(n + 1:), 99008) INfo(NPpwrd + KIprec)
            99008 FORMAT(";  Precision:", i2)
         END IF

         IF (INfo(NPpwrd + KIpass) > 0) THEN
            CALL chrlnb(cscrat, n)
            !!!!! WRITE (CSCRAT(N+1:), 170)
            99009 FORMAT(";  Password Applied")
         END IF

         WRITE(Iout, 99010) cscrat
         99010 FORMAT(a)

         cscrat = " "
         CALL holchr(INfo(NPpwrd + KIdate), 1, NDatec, cscrat(1:7), 1)
         CALL holchr(INfo(NPpwrd + KItime), 1, NTimec, cscrat(11:15), 1)
         CALL holchr(INfo(NPpwrd + KIprog), 1, NProgc, cscrat(21:26), 1)
         WRITE(Iout, 99011) cscrat(1:7), cscrat(11:15), cscrat(21:26)
         99011 FORMAT(" Last Written on ", a, ",  at ", a, "  by Program:  ", a)

         WRITE(cscrat, 99012) INfo(NPpwrd + KIver), INfo(NPpwrd + KIlnda)
         99012 FORMAT("Version:", i4, ";  Number of data:", i5)
         IF (INfo(NPpwrd + KIlnda)/=INfo(NPpwrd + KIndat)) THEN
            WRITE(cscrat(36:), 99013) INfo(NPpwrd + KIndat)
            99013 FORMAT(";  Space Allocated:", i5)
         END IF
         WRITE(Iout, 99014) cscrat
         99014 FORMAT(1X, a)

         IF (INfo(NPpwrd + KIqual) > 0) THEN
            WRITE(Iout, 99015)
            99015 FORMAT(" Data flags set.")

         ELSE IF (INfo(NPpwrd + KIcomp) > 0) THEN
            prec = ((real(INfo(NPpwrd + KIndat)) + real(nchead)) / real(INfo(NPpwrd + KIlnda))) &
                  * 100.0
            WRITE(Iout, 99016) prec
            99016 FORMAT(" Compressed to", f5.1, "%")

            imeth = INfo(NPpwrd + KIcomp)
            cscrat = " "
            IF (imeth == 1) cscrat = "Repeat"
            IF (imeth == 2) cscrat = "Delta"
            IF (imeth == 3) cscrat = "Repeat + Delta"
            IF (imeth == 4) cscrat = "Significant Digits"
            IF (imeth == 5) cscrat = "Repeat + Significant Digits"
            WRITE(Iout, 99017) imeth, cscrat(1:30)
            99017 FORMAT(" Compression Method:", i3, ";  ", a)

            jsize = min0(nchead, Kbuff)
            IF (jsize > 0) CALL zgtrec(Ifltab, Ibuff, jsize, INfo(NPpwrd + KIache), .FALSE.)

            CALL dhinfo(Ibuff, jsize, imeth, n, base, lbase, nelms, isize, idcpre, lrpeat, ldelta, &
                  & lsigdt, ist)

            IF (ldelta) THEN
               WRITE(Iout, 99018) idcpre, isize, base, lbase
               99018 FORMAT(" Precision:", i3, ";  Element Size:", i2, ";  Base:", f12.2, &
                     &";  User set base:", l2)
            END IF

         END IF
      END IF

   ELSE

      WRITE(Iout, 99019) Cpath
      99019 FORMAT(" Record Does Not Exist: ", /, 1X, a, /)

   END IF

   IF (MLevel >= 11) WRITE(MUnit, 99020)
   99020 FORMAT(t6, "-----DSS---Debug: Exit  ZRECIN")

END SUBROUTINE zrecin
