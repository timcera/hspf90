MODULE hspf_response_state
   IMPLICIT NONE
   PRIVATE
   INTEGER, PUBLIC :: nans, lans, dans, quinit, rsinit, zoplin(64), zopcol(64), zoplen(64)
   CHARACTER(LEN=1), PUBLIC :: quest(78), tans(480), uans(20), txt(64, 2), omsg1(30), omsg2(30), &
         & obuff(80), ibuff(80)
END MODULE hspf_response_state
