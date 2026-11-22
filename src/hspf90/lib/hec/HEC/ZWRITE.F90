!     SUBROUTINE ZWRIT6 ( IFLTAB, CPATH, NPATH, IUHEAD, NUHEAD,

!    * IDATA, NDATA, IPLAN, LFOUND)

SUBROUTINE zwrite(Ifltab, Cpath, Npath, Iuhead, Nuhead, Idata, Ndata, Iplan, Lfound)
   USE iso_fortran_env, ONLY:INT32
   IMPLICIT NONE
   INCLUDE 'ZDSSKZ.H'
   INCLUDE 'ZDSSIZ.H'
   INCLUDE 'ZDSSMZ.H'
   !
   ! COMMON variable declarations
   !
   INTEGER, DIMENSION(10) :: IWord
   COMMON /words / IWord
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*), INTENT(IN) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Iuhead
   INTEGER, INTENT(IN) :: Nuhead
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Idata
   INTEGER, INTENT(IN) :: Ndata
   INTEGER, INTENT(INOUT) :: Iplan
   LOGICAL, INTENT(INOUT) :: Lfound
   !
   ! Local variable declarations
   !
   INTEGER :: ichead, istat, jtype, nd, nh
   INTEGER(KIND=INT32), DIMENSION(2) :: iihead
   EXTERNAL zwritx
   !
   ! End of declarations
   !

   !     Replaced by ZWRITX
   !     This stores short integer words.  For long words, call ZWRITX

   !     IPLAN = 0   Always write
   !     IPLAN = 1   Only write if new record
   !     IPLAN = 2   Only write if old record

   !ADD C.ZDSSKZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   !     INTEGER*6 IFLTAB(*), IIHEAD(2)
   !     INTEGER IFLTAB(*), IIHEAD(2)

   iihead(1) = Nuhead
   iihead(2) = Ndata

   nd = ((Ndata - 1) / IWord(8)) + 1
   nh = ((Nuhead - 1) / IWord(8)) + 1

   jtype = IType

   CALL zwritx(Ifltab, Cpath, Npath, iihead, 2, ichead, 0, Iuhead, nh, Idata, nd, jtype, Iplan, &
         & istat, Lfound)

END SUBROUTINE zwrite
