
!------ KIB is number of variables in IB needed to define a screen
!------ KSCN is size of screen buffer to hold any screens.  Any one
!------      screen may not exceed this value of bytes.
!------ KSLOTS is the max number of screens that may be in buffer
!------        at any one time
INTEGER, parameter :: kib = 30, kscn = 12000, kslots = 11

common/pscnch/cscn
common/pscnin/ib, ic

character(1) :: cscn(kscn)

integer :: ib(kib, kslots), ic(4)
