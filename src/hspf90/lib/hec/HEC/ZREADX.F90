SUBROUTINE zreadx(Ifltab, Cpath, Iihead, Kihead, Nihead, Ichead, Kchead, Nchead, Iuhead, Kuhead, &
      Nuhead, Idata, Kdata, Ndata, Iplan, Lfound)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: kunit, &
         kiadat, &
         kindat, &
         kiaihe, &
         kinihe, &
         kiache, &
         kinche, &
         kiauhe, &
         kinuhe, &
         krbnpa
   USE hec_zdssiz_state, ONLY: info, &
         nppwrd
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iihead
   INTEGER, INTENT(INOUT) :: Kihead
   INTEGER, INTENT(OUT) :: Nihead
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ichead
   INTEGER, INTENT(INOUT) :: Kchead
   INTEGER, INTENT(OUT) :: Nchead
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iuhead
   INTEGER, INTENT(INOUT) :: Kuhead
   INTEGER, INTENT(OUT) :: Nuhead
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Idata
   INTEGER, INTENT(INOUT) :: Kdata
   INTEGER, INTENT(OUT) :: Ndata
   INTEGER, INTENT(INOUT) :: Iplan
   LOGICAL, INTENT(INOUT) :: Lfound
   !
   ! Local variable declarations
   !
   INTEGER :: j, jsize, n
   LOGICAL :: lend
   EXTERNAL zgtrec, zrdbuf
   !
   ! End of declarations
   !

   !     Main routine for retrieving data (ZRDBUF may also be used)

   !     Written by Bill Charley at HEC, 1989

   !     INTEGER*6 IFLTAB(*), IIHEAD(*), ICHEAD(*), IUHEAD(*), IDATA(*)
   !     INTEGER IFLTAB(*), IIHEAD(*), ICHEAD(*), IUHEAD(*), IDATA(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 11) WRITE(MUnit, 99001) Ifltab(KUnit), Cpath, Kihead, Kchead, Kuhead, Kdata, &
         Iplan
   99001 FORMAT(t6, "-----DSS---Debug: Enter ZREADX", /, t10, "UNIT =", i4, "  PATH: ", a, /, t10, &
         "KIHEAD:", i5, ",  KCHEAD:", i5, ",  KUHEAD:", i5, ",  KDATA:", i5, ",  IPLAN:", i4)

   !     IF (IFLTAB(1).NE.6) THEN
   !     NUHEAD = KUHEAD
   !     NDATA = KDATA
   !     CALL CHRLNB (CPATH, NPATH)
   !     CALL ZREAD4 ( IFLTAB, CPATH, NPATH, IUHEAD, NUHEAD,
   !    * IDATA, NDATA, IPLAN, LFOUND)
   !     RETURN
   !     ENDIF

   !     Get the info block, and read the first portion of the header
   Ifltab(KRbnpa) = -1
   CALL zrdbuf(Ifltab, Cpath, Iihead, 0, n, Idata, 0, j, lend, Iplan, Lfound)

   IF (Lfound) THEN

      !     Get get any internal header area
      jsize = INfo(NPpwrd + KInihe)
      Nihead = jsize
      jsize = min0(jsize, Kihead)
      IF (jsize > 0) CALL zgtrec(Ifltab, Iihead, jsize, INfo(NPpwrd + KIaihe), .FALSE.)

      !     Get get the compression header area
      jsize = INfo(NPpwrd + KInche)
      Nchead = jsize
      jsize = min0(jsize, Kchead)
      IF (jsize > 0) CALL zgtrec(Ifltab, Ichead, jsize, INfo(NPpwrd + KIache), .FALSE.)

      !     Get get any user header area
      jsize = INfo(NPpwrd + KInuhe)
      Nuhead = jsize
      jsize = min0(jsize, Kuhead)
      IF (jsize > 0) CALL zgtrec(Ifltab, Iuhead, jsize, INfo(NPpwrd + KIauhe), .FALSE.)

      !     Get the data
      jsize = INfo(NPpwrd + KIndat)
      Ndata = jsize
      jsize = min0(jsize, Kdata)
      IF (jsize > 0) CALL zgtrec(Ifltab, Idata, jsize, INfo(NPpwrd + KIadat), .FALSE.)

   END IF

   IF (MLevel >= 11) WRITE(MUnit, 99002) Nihead, Nchead, Nuhead, Ndata
   99002 FORMAT(t6, "-----DSS---Debug: Exit  ZREADX", /, t10, "NIHEAD:", i5, ",  NCHEAD:", i5, &
         ",  NUHEAD:", i5, ",  NDATA:", i5)

END SUBROUTINE zreadx
