SUBROUTINE zfilst(Ifltab)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_word_state, ONLY: IWord
   USE hec_zdsskz_state
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   !
   ! Local variable declarations
   !
   REAL :: asrch, bytesk, dead, deads, filsiz, pointu, x
   CHARACTER(7) :: cd
   CHARACTER(70) :: cscrat
   CHARACTER(4) :: cv
   INTEGER(KIND=INT32) :: ilarge
   INTEGER :: nname
   EXTERNAL chrfil, chrlnb, zinqir
   !
   ! End of declarations
   !

   !     Get file status and efficiency of pointers

   !     Written by Bill Charley at HEC, 1980.

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSMZ

   IF (MLevel < 1) RETURN

   IF (MLevel >= 11) WRITE(MUnit, 99001) Ifltab(KUnit)
   99001 FORMAT(t6, "-----DSS---Debug:  Enter ZFILST;  Unit:", i4)

   !     IF (IFLTAB(1).NE.6) THEN
   !     WRITE (MUNIT,*)'ZFILST:  Incorrect DSS Version'
   !     RETURN
   !     ENDIF

   CALL chrfil(cscrat(1:66), "-")
   WRITE(MUnit, 99002) cscrat(1:66)

   !     Get the file name
   cscrat = " "
   CALL zinqir(Ifltab, "NAME", cscrat, ilarge)
   CALL chrlnb(cscrat, nname)

   !     Informative File Status Message:

   !     Compute the file size
   filsiz = real(Ifltab(KFsize)) - 1.0
   !     Compute the size in kilobytes
   bytesk = filsiz * float(IWord(2)) / 1000.0
   !     Compute the amount of dead space
   dead = float(Ifltab(KDead))
   deads = (dead / filsiz) * 100.0

   !     Compute a pointer effiency
   IF (Ifltab(KHused) > 0) THEN
      x = 3.5 * (float(Ifltab(KBnsiz)) / 112.0)
      pointu = float(Ifltab(KNrecs)) / (float(Ifltab(KHused)) * x)
      IF (pointu < 0.01) pointu = 0.01
   ELSE
      pointu = 0.0
   END IF

   CALL zinqir(Ifltab, "FVERS", cv, ilarge)
   CALL zinqir(Ifltab, "FDATE", cd, ilarge)

   WRITE(MUnit, 99003) cscrat(1:nname), cd, cv, Ifltab(KNrecs), pointu
   99003 FORMAT(t5, "DSS File ", a, ";   Created on ", a, ";   DSS Version ", a, /, t5, &
         &"Number of Records:", i6, ";", t37, "Pointer Utilization:", f6.2)

   WRITE(MUnit, 99004) bytesk, deads
   99004 FORMAT(t5, "File Size:", f9.1, " Kilobytes;", t37, "Percent Inactive Space: ", f5.2)

   IF (Ifltab(KTable) == 1) THEN
      cscrat = "Dynamic Hash Table"
   ELSE
      cscrat = "Stable Hash Table "
   END IF

   WRITE(MUnit, 99005) Ifltab(KHash), cscrat(1:18), Ifltab(KBnblk), Ifltab(KBnsiz)
   99005 FORMAT(t5, "Max Hash Code:", i5, ";", t37, a, /, t5, "Numb Bins per Block:", i4, ";", t37,&
         &"Size of Bin:", i5, " words")

   IF (Ifltab(KHused) > 0) THEN
      asrch = real(Ifltab(KNrecs)) / real(Ifltab(KHused))
   ELSE
      asrch = 0.0
   END IF
   WRITE(MUnit, 99006) Ifltab(KBins), Ifltab(KBover), Ifltab(KHused), Ifltab(KMaxph), asrch, &
         & Ifltab(KMaxhc)
   99006 FORMAT(t5, "Bins Used:", i7, ";", t37, "Overflow Bins:", i7, /, t5, "Hash Codes Used:", i6&
         , &
         &";", t37, "Max Paths for one Hash Code:", i5, /, t5, &
         &"Average Number of Paths to search:", f6.1, ";    (Max Hash Code:", i5, ")")

   CALL chrfil(cscrat(1:66), "-")
   WRITE(MUnit, 99002) cscrat(1:66)

   IF (MLevel >= 11) WRITE(MUnit, 99007)
   99007 FORMAT(t6, "-----DSS---Debug:  Exit  ZFILST")
   99002 FORMAT(t5, a)

END SUBROUTINE zfilst
