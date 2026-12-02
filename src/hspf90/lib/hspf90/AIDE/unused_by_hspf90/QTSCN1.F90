! SUBROUTINE qrescn was moved from '../QTSCN1.F90'
SUBROUTINE qrescn(Umesfl, Sclu, Sgrp, Inum, Rnum, Cnum, Nrow, Scnfg, Ival, Rval, Cval, Tbuff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prompts a user for a response that contains any
   !  combination of integer, decimal and character strings.  May
   !  be called with many rows of data and used in screen mode.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Scnfg
   INTEGER, DIMENSION(Inum, Nrow), INTENT(INOUT) :: Ival
   REAL, DIMENSION(Rnum, Nrow), INTENT(INOUT) :: Rval
   INTEGER, DIMENSION(Cnum, 3, Nrow), INTENT(INOUT) :: Cval
   CHARACTER(1), DIMENSION(80, Nrow), INTENT(INOUT) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number of users message file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  INUM   - number or integer responses
   !  RNUM   - number of real responses
   !  CNUM   - number of character responses
   !  NROW   - number or rows of responses
   !  SCNFG  - indicator flag for type of input processing
   !  0 - process one line at a time
   !  1 - process a screen at a time
   !  IVAL   - array containing integer responses, calling routine
   !  may pass initial values
   !  RVAL   - array containing real responses, calling routine may
   !  pass initial values
   !  CVAL   - array containing information about character responses
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character response in TBUFF
   !  (_,3) - length of character response
   !  TBUFF  - array of character strings containing integer, real, and
   !  character responses in the order described by the
   !  message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qrescx, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   blnk = " "
   i = Nrow * 80
   CALL zipc(i, blnk, Tbuff)
   CALL qrescx(Umesfl, Sclu, Sgrp, Inum, Rnum, Cnum, Nrow, Scnfg, Ival, Rval, Cval, Tbuff)

END SUBROUTINE qrescn

! SUBROUTINE qrescd was moved from '../QTSCN1.F90'
SUBROUTINE qrescd(Messfl, Sclu, Sgrp, Inum, Rnum, Dnum, Cnum, Nrow, Scnfg, Ival, Rval, Dval, Cval, &
      & Tbuff)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prompts a user for a response that contains any
   !  combination of integer, decimal, double precision, and character
   !  strings.  May be called with many rows of data and used in
   !  screen mode.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Scnfg
   INTEGER, DIMENSION(Inum, Nrow), INTENT(INOUT) :: Ival
   REAL, DIMENSION(Rnum, Nrow), INTENT(INOUT) :: Rval
   REAL(KIND=REAL64), DIMENSION(Dnum, Nrow), INTENT(INOUT) :: Dval
   INTEGER, DIMENSION(Cnum, 3, Nrow), INTENT(INOUT) :: Cval
   CHARACTER(1), DIMENSION(80, Nrow), INTENT(INOUT) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of users message file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  INUM   - number or integer responses
   !  RNUM   - number of real responses
   !  DNUM   - number of double precision responses
   !  CNUM   - number of character responses
   !  NROW   - number or rows of responses
   !  SCNFG  - indicator flag for type of input processing
   !  0 - process one line at a time
   !  1 - process a screen at a time
   !  IVAL   - array containing integer responses, calling routine
   !  may pass initial values
   !  RVAL   - array containing real responses, calling routine may
   !  pass initial values
   !  DVAL   - array containing double precision responses, calling
   !  routine may pass initial values
   !  CVAL   - array containing information about character responses
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character response in TBUFF
   !  (_,3) - length of character response
   !  TBUFF  - array of character strings containing integer, real, and
   !  character responses in the order described by the
   !  message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(1) :: bk
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qrescr, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   bk(1) = " "
   i = 80 * Nrow
   CALL zipc(i, bk(1), Tbuff)

   CALL qrescr(Messfl, Sclu, Sgrp, Inum, Rnum, Dnum, Cnum, Nrow, Scnfg, Ival, Rval, Dval, Cval, &
         & Tbuff)

END SUBROUTINE qrescd

! SUBROUTINE qscset was moved from '../QTSCN1.F90'
SUBROUTINE qscset(Inum, Rnum, Dnum, Cnum, Nmflds, Uimin, Uimax, Uidef, Urmin, Urmax, Urdef, Udmin, &
      & Udmax, Uddef, Vlinfg, Uccnt, Ucdef, Ustrln, Urspst)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_screen_field_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  routine to set common block values for full screen limits as
   !  defined by user (bypassing assignment from message file)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Nmflds
   INTEGER, DIMENSION(Inum), INTENT(IN) :: Uimin
   INTEGER, DIMENSION(Inum), INTENT(IN) :: Uimax
   INTEGER, DIMENSION(Inum), INTENT(IN) :: Uidef
   REAL, DIMENSION(Rnum), INTENT(IN) :: Urmin
   REAL, DIMENSION(Rnum), INTENT(IN) :: Urmax
   REAL, DIMENSION(Rnum), INTENT(IN) :: Urdef
   REAL(KIND=REAL64), DIMENSION(Dnum), INTENT(IN) :: Udmin
   REAL(KIND=REAL64), DIMENSION(Dnum), INTENT(IN) :: Udmax
   REAL(KIND=REAL64), DIMENSION(Dnum), INTENT(IN) :: Uddef
   INTEGER, DIMENSION(Nmflds), INTENT(IN) :: Vlinfg
   INTEGER, DIMENSION(Nmflds), INTENT(IN) :: Uccnt
   INTEGER, DIMENSION(Cnum), INTENT(IN) :: Ucdef
   INTEGER, DIMENSION(Nmflds), INTENT(IN) :: Ustrln
   CHARACTER(1), DIMENSION(*), INTENT(IN) :: Urspst

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer fields
   !  RNUM   - number of real fields
   !  DNUM   - number of double precision fields
   !  CNUM   - number of character fields
   !  NMFLDS - number of fields for this screen
   !  UIMIN  - array of context-specific integer minimum values
   !  UIMAX  - array of context-specific integer maximum values
   !  UIDEF  - array of context-specific integer default values
   !  URMIN  - array of context-specific real minimum values
   !  URMAX  - array of context-specific real maximum values
   !  URDEF  - array of context-specific real default values
   !  UDMIN  - array of context-specific double precision minimum values
   !  UDMAX  - array of context-specific double precision maximum values
   !  UDDEF  - array of context-specific double precision default values
   !  VLINFG - valid/invalid flag, 1- valid, 2- invalid, (0- none)
   !  UCCNT  - array of context-specific valid responses for each field
   !  UCDEF  - array of context-specific default responses for character fields
   !  USTRLN - array of context-specific lengths of responses
   !  URSPST - context-specific string of valid responses

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i1, urspln

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qscstc, qscstd, qscsti, qscstr, qscstv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1

   !  set screen parameters init flag to 'on' for this field
   SPinit = 1

   !  set integer field parameters
   CALL qscsti(Inum, i1, Uimin, Uimax, Uidef)

   !  set real field parameters
   CALL qscstr(Rnum, i1, Urmin, Urmax, Urdef)

   !  set double precision field parameters
   CALL qscstd(Dnum, i1, Udmin, Udmax, Uddef)

   !  set character field parameters
   CALL qscstc(Cnum, i1, Ucdef)

   !  set valid/invalid parameters for all fields
   urspln = 960
   CALL qscstv(Nmflds, i1, Vlinfg, Uccnt, Ustrln, urspln, Urspst)

END SUBROUTINE qscset

! SUBROUTINE queset was moved from '../QTSCN1.F90'
SUBROUTINE queset(Uquest)
   USE hspf_response_state, ONLY: &
         quinit, &
         quest
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  routine to set common block value for full screen question
   !  as defined by user (bypassing assignment from message file)

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(1), DIMENSION(78), INTENT(IN) :: Uquest

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UQUEST - user defined question for full screen

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  set question initialized flag to on
   QUinit = 1

   !  put user defined question into common block question
   i = 78
   CALL chrchr(i, Uquest, QUest)

END SUBROUTINE queset

! SUBROUTINE hlpset was moved from '../QTSCN1.F90'
SUBROUTINE hlpset(Messfl, Sclu, Sgrp, Class)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  set help for a screen from a cluster besides the
   !  one for that screen

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Class

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  SCLU   - cluster containing help message
   !  SGRP   - group containing help message
   !  CLASS  - type of screen containing help message

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dpos, drec, id

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdptcl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wmsidp, zstcma

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Class == 1 .OR. Class == 2) THEN
      id = 15
   ELSE IF (Class == 3) THEN
      id = 2
   ELSE IF (Class == 4 .OR. Class == 5) THEN
      id = 6
   END IF
   !  get record and offset for start of help information
   CALL wmsidp(Messfl, Sclu, Sgrp, id, drec, dpos)
   !  store record and offset in pointer to help info
   GPtr = wdptcl(drec, dpos)
   IF (GPtr > 0) THEN
      !     increment parameter init flag to indicate help is set
      HPinit = 1
      !     make help available
      CALL zstcma(1, 1)
   END IF

END SUBROUTINE hlpset
