SUBROUTINE zptdts(Ifltab, Ca, Na, Cb, Nb, Cc, Nc, Cf, Nf, Juls, Istime, Jule, Ietime, Intl, Ihead, &
      & Nhead, Buff, Values, Nvals, Cunits, Ctype, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Ca
   INTEGER, INTENT(INOUT) :: Na
   CHARACTER(*) :: Cb
   INTEGER, INTENT(INOUT) :: Nb
   CHARACTER(*) :: Cc
   INTEGER, INTENT(INOUT) :: Nc
   CHARACTER(*) :: Cf
   INTEGER, INTENT(INOUT) :: Nf
   INTEGER(KIND=INT32), INTENT(IN) :: Juls
   INTEGER, INTENT(IN) :: Istime
   INTEGER(KIND=INT32), INTENT(IN) :: Jule
   INTEGER, INTENT(INOUT) :: Ietime
   INTEGER(KIND=INT32), INTENT(INOUT) :: Intl
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ihead
   INTEGER, INTENT(INOUT) :: Nhead
   REAL, INTENT(INOUT) :: Buff
   REAL, INTENT(INOUT), DIMENSION(*) :: Values
   INTEGER, INTENT(OUT) :: Nvals
   CHARACTER(*) :: Cunits
   CHARACTER(*) :: Ctype
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   REAL :: basev
   CHARACTER(9) :: cdate
   CHARACTER(12) :: ce
   CHARACTER(80) :: cpath
   CHARACTER(4) :: ctime
   INTEGER :: i, iplan, it, n, nd, ne, npath, nprec
   INTEGER(KIND=INT32) :: iqual, jul
   INTEGER, EXTERNAL :: m2ihm, nopers
   EXTERNAL datcln, juldat, zfpn, zgintl, zsrtsx
   !
   ! End of declarations
   !

   !     SUBROUTINE ZPTDT6 (IFLTAB, CA, NA, CB, NB, CC, NC, CF, NF,
   !    * JULS, ISTIME, JULE, IETIME, INTL, IHEAD, NHEAD, BUFF,
   !    * VALUES, NVALS, CUNITS, CTYPE, ISTAT)

   !     Replaced by ZSRTS

   !     INTEGER*6 IFLTAB(*), IHEAD(*), IQUAL
   !     INTEGER IFLTAB(*), IHEAD(*)

   !ADD C.ZDSSMZ

   iplan = 0
   IF ((Istat < 0) .AND. (Istat > -5)) iplan = abs(Istat)
   ce = " "
   i = 2
   CALL zgintl(Intl, ce, n, i)
   IF (i/=0) THEN

      WRITE(MUnit, 99001) Intl
      99001 FORMAT(/, " -----DSS---ZPTDTS;  ERROR:  Unrecognizable Time", " Interval", &
            &/" Interval Specified:", i6, /)
      Istat = 12
   ELSE

      nd = 0
      ne = 12
      cpath = " "
      CALL zfpn(Ca, Na, Cb, Nb, Cc, Nc, " ", nd, ce, ne, Cf, Nf, cpath, npath)

      CALL datcln(Juls, Istime, jul, it)
      CALL juldat(jul, 104, cdate, n)
      n = m2ihm(it, ctime)

      Nvals = nopers(Intl, 0, Juls, Istime, Jule, Ietime) + 1
      IF (Nvals <= 0) THEN

         WRITE(MUnit, 99002) Nvals
         99002 FORMAT(/, " -----DSS---ZPTDTS;  ERROR:  Illegal Time Window", " Given", &
               &/" Number of Values:", i6, /)
         WRITE(MUnit, 99003) cdate, ctime, Juls
         99003 FORMAT(" Starting Date: ", a, ",  Time: ", a, i8)
         CALL datcln(Jule, Ietime, jul, it)
         CALL juldat(jul, 104, cdate, n)
         n = m2ihm(it, ctime)
         WRITE(MUnit, 99004) cdate, ctime, Jule
         99004 FORMAT(" Ending Date: ", a, ",  Time: ", a, i8, /)
         Istat = 15
      ELSE

         basev = 0.0
         nprec = 0
         CALL zsrtsx(Ifltab, cpath(1:npath), cdate, ctime, Nvals, Values, iqual, .FALSE., Cunits, &
               & Ctype, Ihead, 0, iplan, 0, basev, .FALSE., .FALSE., nprec, Istat)
      END IF
   END IF

   RETURN

END SUBROUTINE zptdts
