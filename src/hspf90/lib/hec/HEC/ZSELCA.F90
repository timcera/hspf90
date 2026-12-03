SUBROUTINE zselca(Cpath, Npath, Cctag, Ccprog, Ccdate, Cctime, Cdtype, Irvers, Ndata, Nhead, &
      Jnpath, Lselca, Lmatch, Lcdcat, Lerr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssca_state, ONLY: &
         lextnd, &
         lsort, &
         nopths, &
         jcunit, &
         jnunit, &
         iorder, &
         isunit, &
         maxprt, &
         ibpmax, &
         iepmax, &
         mtotal, &
         int32
   USE hec_zdsscm_state, ONLY: lmap, &
         ltwcat, &
         ntwpat, &
         mapunt
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   CHARACTER(*) :: Cctag
   CHARACTER(*) :: Ccprog
   CHARACTER(*) :: Ccdate
   CHARACTER(*), INTENT(IN) :: Cctime
   CHARACTER(*), INTENT(IN) :: Cdtype
   INTEGER, INTENT(INOUT) :: Irvers
   INTEGER, INTENT(INOUT) :: Ndata
   INTEGER, INTENT(INOUT) :: Nhead
   INTEGER(KIND=INT32), INTENT(IN) :: Jnpath
   LOGICAL, INTENT(INOUT) :: Lselca
   LOGICAL, INTENT(OUT) :: Lmatch
   LOGICAL, INTENT(INOUT) :: Lcdcat
   LOGICAL, INTENT(OUT) :: Lerr
   !
   ! Local variable declarations
   !
   CHARACTER(128) :: cline
   CHARACTER(80) :: cpath2, cpath3, ctpath
   INTEGER :: i, ierr, ilast, istat, j, jst, n, nv
   INTEGER, DIMENSION(6) :: ibpart, iepart, ilpart
   INTEGER(KIND=INT32) :: intl, jp, jul
   LOGICAL :: ltimes
   EXTERNAL chrlnb, datjul, zgintl, zmatca, zupath
   !
   ! End of declarations
   !

   !     Selective Catalog.  Used by ZCAT, which is called by ZCATLG
   !     If the catalog is to be sorted, or pathnames selectively chosen,
   !     this subroutine Unforms them, then either writes them to a scratch
   !     file for sorting, or to the catalog file (if not to be sorted)

   !     Written by Bill Charley at HEC, 1988.

   !ADD C.ZDSSCA

   !ADD C.ZDSSCC

   !ADD C.ZDSSCM

   !ADD C.ZDSSMZ

   IF (MLevel >= 12) WRITE(MUnit, 99001) Npath, Cpath(1:Npath)
   99001 FORMAT(t8, "-----DSS---Debug:  Enter ZSELCA,  NPATH:", i5, /, t13, "Path: ", a)
   Lerr = .FALSE.

   IF (LSort .OR. Lselca .OR. LTwcat) THEN
      !     Unform the Pathname
      CALL zupath(Cpath(1:Npath), ibpart, iepart, ilpart, istat)
      DO i = 1, 6
         IF (iepart(i) < ibpart(i)) iepart(i) = ibpart(i)
      END DO

      !     If a condensed catalog is being generated, get the maximum
      !     lengths of each part.
      IF (Lcdcat) THEN
         DO i = 1, 6
            IF (MAxprt(i) < ilpart(i)) MAxprt(i) = ilpart(i)
         END DO
         CALL chrlnb(Cctag(1:8), ilast)
         IF (MAxprt(7) < ilast) MAxprt(7) = ilast
      END IF
   END IF

   !     If the selective catalog feature is used, check if the
   !     proper parts match (or don't, as the case may be)

   IF (Lselca) THEN
      CALL zmatca(Cpath, ibpart, iepart, ilpart, Ccdate, Ccprog, Lmatch)
      IF (.NOT.Lmatch) GOTO 100
   ELSE
      Lmatch = .TRUE.
   END IF

   !     Check to see if the data is time series.  If so,
   !     use a julian date for the D part, and a time in
   !     minutes for the E part (or similar number for Irregular TS)

   IF (LSort) THEN
      ltimes = .FALSE.
      IF (ilpart(4) == 9) THEN
         jst = 1
         CALL zgintl(intl, Cpath(ibpart(5):iepart(5)), nv, jst)
         IF ((jst == 0) .OR. (jst == 1)) THEN
            ltimes = .TRUE.
            CALL datjul(Cpath(ibpart(4):iepart(4)), jul, ierr)
            IF (ierr/=0) ltimes = .FALSE.
         END IF
      END IF
   END IF

   !     Now write the pathname, pathname parts, and info to scratch file
   NOpths = NOpths + 1

   ctpath = Cpath
   IF (ltimes .AND. LSort) THEN
      WRITE(ctpath(ibpart(4):iepart(4)), 99002) jul
      ibpart(5) = ibpart(5) - 1
      iepart(5) = iepart(5) + 1
      !     Be sure INTL is positive (irregular int t.s. is negative)
      intl = intl + 100
      WRITE(ctpath(ibpart(5):iepart(5)), 99002) intl
   END IF

   !     Write the pathname parts for sorting, and the direct
   !     access file record number
   IF (LSort) THEN
      !     Write pathname parts for sorting
      DO i = 1, 6
         cline(IBpmax(i):IEpmax(i)) = ctpath(ibpart(IOrder(i)):iepart(IOrder(i)))
      END DO
      WRITE(ISunit(1), 99003, ERR=200) cline(1:MTotal), NOpths
      99003 FORMAT(a, i6)
   END IF

   !     Extended Form of Catalog
   IF (LExtnd) THEN

      IF (LSort) THEN
         !     Write the catalog line to the temporary direct access file
         WRITE(cline, 99004, ERR=200) Cctag, Ccprog, Ccdate, Cctime, Cdtype, Irvers, Ndata, &
               Cpath(1:Npath)
         99004 FORMAT(a8, 2X, a6, 2X, a7, 1X, a5, 2X, a3, i4, i5, 3X, a)
         WRITE(ISunit(3), REC=NOpths, ERR=200) cline(1:128)

         !     Write the catalog line to sort input file
         !     WRITE (ISUNIT(1), 210, ERR=900) CLINE(1:MTOTAL),
         !    * CCTAG, CCPROG, CCDATE, CCTIME, CDTYPE, IRVERS, NDATA,
         !    * CPATH(1:NPATH)
         !210  FORMAT (A, A8, 2X, A6, 2X, A7, 1X, A5, 2X, A3, I4, I5, 3X, A)

      ELSE
         !     Write info and Pathname directly to the catalog
         WRITE(JCunit, 99005, ERR=200) NOpths, Cctag, Ccprog, Ccdate, Cctime, Cdtype, Irvers, &
               Ndata, Cpath(1:Npath)
         99005 FORMAT(i6, 2X, a8, 2X, a6, 2X, a7, 1X, a5, 2X, a3, i4, i5, 3X, a)
         IF (LMap) WRITE(MApunt, 99006, ERR=200) Cpath(1:Npath)
         99006 FORMAT(a)
      END IF

      !     Short Form of Catalog

   ELSE IF (LSort) THEN
      !     Write pathname parts and pathname for sorting
      WRITE(cline, 99007, ERR=200) Cctag, Cpath(1:Npath)
      99007 FORMAT(a8, 2X, a)
      WRITE(ISunit(3), REC=NOpths, ERR=200) cline(1:128)

      !     WRITE (ISUNIT(1), 270, ERR=900) CLINE(1:MTOTAL), CCTAG,
      !    * CPATH(1:NPATH)
      !270  FORMAT (A, A8, 2X, A)

      !     No sort, write directly to the catalog
   ELSE

      !     If the calling program has a time window set (LTWCAT),
      !     keep only one pathname for which have all
      !     but the date part different
      IF (LTwcat) THEN
         j = 1
         CALL zgintl(intl, Cpath(ibpart(5):iepart(5)), nv, j)
         IF ((j == 0) .OR. (j == 1)) THEN

            cpath2 = " "
            WRITE(cpath2(1:2), "(I2)") Npath
            cpath2(3:) = Cpath(1:ibpart(4) - 1) // Cpath(ibpart(5):Npath)

            IF (NTwpat > 0) THEN
               DO i = 1, NTwpat
                  READ(UNIT=68, REC=i) cpath3
                  READ(cpath3(1:2), "(I2)") n
                  IF (n == Npath) THEN
                     IF (cpath2 == cpath3) GOTO 100
                  END IF
               END DO
            END IF
            NTwpat = NTwpat + 1
            WRITE(UNIT=68, REC=NTwpat) cpath2
         END IF
      END IF

      jp = NOpths
      !     Use JNPATH as counter if from subroutine ZRDCAT
      IF (JNunit/=0) jp = Jnpath
      WRITE(JCunit, 99008, ERR=200) jp, Cctag, Cpath(1:Npath)
      99008 FORMAT(i6, 2X, a, 2X, a)
      IF (LMap) WRITE(MApunt, 99009, ERR=200) Cpath(1:Npath)
      99009 FORMAT(a)

   END IF

   100 IF (MLevel >= 12) WRITE(MUnit, 99010)
   99010 FORMAT(t8, "-----DSS---Debug:  Exit ZSELCA")
   RETURN

   !     Error during write
   200 WRITE(MUnit, 99011)
   99011 FORMAT(/" **** ZCATLG - Error During Catalog Write ****", /, &
         " Unable to Create Catalog", &
         /)
   Lerr = .TRUE.
   GOTO 100
   99002 FORMAT(i6.6)

END SUBROUTINE zselca
