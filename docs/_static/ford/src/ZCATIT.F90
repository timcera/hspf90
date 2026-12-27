SUBROUTINE zcatit(Ifltab, Iunit, Lselca, Lcdcat, Cinstr, Lerr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssca_state, ONLY: lextnd, &
         lsort, &
         iorder, &
         maxprt, &
         int32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   INTEGER, INTENT(INOUT) :: Iunit
   LOGICAL, INTENT(INOUT) :: Lselca
   LOGICAL, INTENT(INOUT) :: Lcdcat
   CHARACTER(*) :: Cinstr
   LOGICAL, INTENT(OUT) :: Lerr
   !
   ! Local variable declarations
   !
   CHARACTER(6) :: calpha, csort
   CHARACTER(15) :: catdat
   CHARACTER(4) :: catime, cvers
   CHARACTER(12) :: cfilda
   CHARACTER(132) :: cline
   CHARACTER(64) :: cname
   INTEGER :: i, ibeg, iend, ierr, itime, j, jinstr, ncdate, nfilda, ninstr, nname
   INTEGER(KIND=INT32) :: ilarge, jul, nrec
   INTEGER, EXTERNAL :: m2ihm
   EXTERNAL chrflb, chrlnb, curtim, datjul, juldat, zinqir
   !
   ! End of declarations
   !

   !     Write the Catalog Title Lines to the Catalog File

   !     Written by Bill Charley at HEC, 1988.

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSCA

   Lerr = .FALSE.

   cname = " "
   CALL zinqir(Ifltab, "NAME", cname, ilarge)
   CALL zinqir(Ifltab, "FDATE", cfilda, ilarge)
   CALL zinqir(Ifltab, "NREC", csort, nrec)
   CALL zinqir(Ifltab, "FVERS", cvers, ilarge)
   IF (nrec <= 0) GOTO 200
   CALL chrlnb(cname, nname)
   IF (nname == 0) nname = 1

   CALL curtim(jul, itime)
   i = m2ihm(itime, catime)
   IF (catime(1:1) == "0") catime(1:1) = " "
   CALL juldat(jul, 1, catdat, ncdate)

   CALL datjul(cfilda, jul, ierr)
   IF (ierr == 0) THEN
      cfilda = " "
      CALL juldat(jul, 1, cfilda, nfilda)
   ELSE
      nfilda = 8
   END IF

   IF (LSort) THEN
      calpha = "ABCDEF"
      DO i = 1, 6
         j = IOrder(i)
         csort(i:i) = calpha(j:j)
      END DO
   END IF

   REWIND(Iunit)

   IF (Lcdcat) THEN
      WRITE(Iunit, 99001, ERR=200) "Condensed", cname(1:nname)
   ELSE IF (Lselca) THEN
      WRITE(Iunit, 99001, ERR=200) "Partial ", cname(1:nname)
   ELSE
      WRITE(Iunit, 99001, ERR=200) "Complete", cname(1:nname)
   END IF

   WRITE(Iunit, 99002, ERR=200) catdat(1:ncdate), catime(1:2), catime(3:4), cfilda(1:nfilda)
   99002 FORMAT(/, t6, "Catalog Created on ", a, " at ", a, ":", a, t50, "File Created on ", a)

   WRITE(Iunit, 99003, ERR=200) nrec, cvers
   99003 FORMAT(t6, "Number of Records:", i7, t50, "DSS Version ", a)

   CALL chrflb(Cinstr, jinstr, ninstr)
   IF (ninstr > 0) THEN
      IF (LSort) THEN
         WRITE(Iunit, 99004, ERR=200) csort, Cinstr(jinstr:ninstr)
         99004 FORMAT(t6, "Sort Order: ", a, t30, a)
      ELSE
         WRITE(Iunit, 99005, ERR=200) Cinstr(jinstr:ninstr)
         99005 FORMAT(t6, "Pathnames Not Sorted", t30, a)
      END IF
   ELSE IF (LSort) THEN
      WRITE(Iunit, 99006, ERR=200) csort
      99006 FORMAT(t6, "Sort Order: ", a)
   ELSE
      WRITE(Iunit, 99007, ERR=200)
      99007 FORMAT(t6, "Pathnames Not Sorted")
   END IF

   IF (Lcdcat) THEN
      cline = "Tag"
      iend = MAxprt(7)
      DO i = 1, 6
         j = IOrder(i)
         ibeg = iend + 3
         iend = ibeg + MAxprt(j) - 1
         cline(ibeg:iend + 1) = csort(i:i) // " Part"
      END DO

      WRITE(Iunit, 99008, ERR=200) cline
      99008 FORMAT(/, 1X, a, /)

   ELSE IF (LExtnd) THEN
      WRITE(Iunit, 99009, ERR=200)
      99009 FORMAT(/, t3, "Ref.", t28, "Last Written", /, t2, "Number", t11, "Tag", t19, &
            "Program", &
            t29, "Date", t35, "Time", t41, "Type", t46, "Vers", t51, "Data", t63, &
            "Record Pathname", /)
   ELSE
      WRITE(Iunit, 99010, ERR=200)
      99010 FORMAT(/, t3, "Ref.", /, t2, "Number", t11, "Tag", t25, "Record Pathname", /)
   END IF

   100 RETURN

   200 Lerr = .TRUE.
   GOTO 100
   99001 FORMAT(/, t6, "HECDSS ", a, " Catalog of Record Pathnames in File ", a)

END SUBROUTINE zcatit
