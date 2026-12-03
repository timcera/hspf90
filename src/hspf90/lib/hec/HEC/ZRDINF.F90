SUBROUTINE zrdinf(Ifltab, Cpath, Nhead, Ndata, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: kunit, &
         kbainf, &
         kinpat, &
         kipath, &
         kipass
   USE hec_zdssiz_state, ONLY: ipnbin, &
         info, &
         jpnbin, &
         nppwrd, &
         npmwrd
   USE hec_zdssnz_state, ONLY: ninfo
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(OUT) :: Nhead
   INTEGER, INTENT(OUT) :: Ndata
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: ctpath
   CHARACTER(4) :: cv
   INTEGER :: i, np, npath
   LOGICAL :: lfound
   INTEGER(KIND=INT32) :: nadd
   EXTERNAL chrlnb, hol2ch, zcheck, zdebug, zerror, zgtrec, zinqir
   !
   ! End of declarations
   !

   !     Read the info block for a record
   !     ISTAT is returned as:
   !        0  Record found, ok to read/write
   !       -1  Record not found
   !        1  Record found, user does not have delete access
   !           (but does have read/write access)
   !        2  Record found, user has only read access
   !        3  Record found, user does not have access

   !     Written by Bill Charley at HEC, 1989.

   !     INTEGER*6 IFLTAB(*), NADD

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 11) WRITE(MUnit, 99001) Ifltab(KUnit), Cpath
   99001 FORMAT(t6, "-----DSS---Debug: Enter ZRDINF", /, t10, "UNIT =", i4, "  PATH: ", a)

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZRDINF", 0, Ifltab(1), " ", 0, " ", 0)

   CALL chrlnb(Cpath, npath)

   !     Check if this record exists

   CALL zcheck(Ifltab, Cpath, npath, Nhead, Ndata, lfound)

   !     If the record does not exist, write message then return
   IF (.NOT.lfound) THEN
      Nhead = 0
      Ndata = 0
      Istat = -1
   ELSE

      !     Get Information Block
      nadd = IPnbin(JPnbin + NPpwrd + KBainf)
      CALL zgtrec(Ifltab, INfo, NInfo + NPpwrd, nadd, .FALSE.)

      !     Double Check that this is the correct pathname
      CALL hol2ch(INfo(KIpath), ctpath, NPmwrd)
      IF (npath/=INfo(KInpat)) GOTO 100
      IF (Cpath(1:npath)/=ctpath(1:npath)) GOTO 100

      !     Check the record access
      IF (INfo(NPpwrd + KIpass)/=0) THEN
         !     Check access for this user
         Istat = 3 !!!! TEMPOARY !!!!!!
         CALL zinqir(Ifltab, "FVER", cv, i)
         i = ichar(cv(3:3))
         IF (i < 69) Istat = 0
      ELSE
         !     Every one has access
         Istat = 0
      END IF

   END IF

   IF (MLevel >= 11) WRITE(MUnit, 99002) Istat
   99002 FORMAT(t6, "-----DSS--Debug: EXIT ZRDINF;  Status:", i3)

   RETURN

   100 CALL zdebug(MUnit, INfo, 1, 30)
   np = INfo(KInpat)
   CALL zerror(Ifltab, 11, "ZRDINF", 0, nadd, Cpath, npath, ctpath, np)

END SUBROUTINE zrdinf
