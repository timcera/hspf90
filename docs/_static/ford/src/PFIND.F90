SUBROUTINE pfind(Lfn, String, Line1, Up, Found, Idsp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Lfn
   CHARACTER(*), INTENT(IN) :: String
   INTEGER, INTENT(INOUT) :: Line1
   LOGICAL, INTENT(IN) :: Up
   LOGICAL, INTENT(OUT) :: Found
   INTEGER, INTENT(INOUT) :: Idsp
   !
   ! Local variable declarations
   !
   INTEGER :: istat, l
   CHARACTER(133) :: line
   EXTERNAL posfl
   !
   ! End of declarations
   !

   !     Searches file, attached to LFN, for STRING.
   !     Begin search at LINE1.

   !     Input Parameters -------------------------------------------------
   !        LFN    - Logical file number
   !        STRING - String to look for in file attached to LFN
   !        LINE1  - Line number where search starts
   !        UP     - Direction to search in file from LINE1,
   !                 up is TRUE, down is FALSE
   !        IDSP   - Unit number for console

   !     Output Parameters ------------------------------------------------
   !        LINE1 - Line number where file is positioned
   !        FOUND - TRUE is STRING was found, otherwise FALSE

   ! ======================================================================

   !     --- Search for STRING
   Found = .FALSE.
   CALL posfl(Lfn, Line1, istat)
   !     CALL GIOPLW (LFN,'23,IDUM,LINE1-1,ISTAT)
   l = Line1
   DO
      READ(Lfn, "(A)", END=100) line
      IF (index(line, String) > 0) Found = .TRUE.

      IF (.NOT.Found) THEN
         IF (.NOT.Up) THEN
            l = l + 1
            CYCLE
         ELSE IF (l > 1) THEN
            BACKSPACE Lfn
            BACKSPACE Lfn
            l = l - 1
            CYCLE
         ELSE
            WRITE(Idsp, *) "< TOP OF FILE >"
         END IF
      END IF
      GOTO 200
   END DO

   100 WRITE(Idsp, *) "< END OF FILE >"
   l = l - 1

   200 Line1 = l
END SUBROUTINE pfind
