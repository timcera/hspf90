MODULE hspf_response_state
   IMPLICIT NONE
   PRIVATE
   INTEGER :: nans, lans, dans, quinit, rsinit, zoplin(64), zopcol(64), zoplen(64)
   CHARACTER(LEN=1) :: quest(78), tans(480), uans(20), txt(64, 2), omsg1(30), omsg2(30), &
         obuff(80), ibuff(80)
   PUBLIC :: &
         nans, lans, dans, quinit, rsinit, zoplin, zopcol, zoplen, quest, tans, uans
END MODULE hspf_response_state
