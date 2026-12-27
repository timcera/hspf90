MODULE hec_pscnch_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE

   !------ KIB is number of variables in IB needed to define a screen
   !------ KSCN is size of screen buffer to hold any screens.  Any one
   !------      screen may not exceed this value of bytes.
   !------ KSLOTS is the max number of screens that may be in buffer
   !------        at any one time
   INTEGER, PARAMETER :: kib = 30, kscn = 12000, kslots = 11

   CHARACTER(1) :: cscn(kscn)

   INTEGER :: ib(kib, kslots), ic(4)
   PUBLIC :: &
         kib, kscn, kslots, cscn, ib, ic
END MODULE hec_pscnch_state
