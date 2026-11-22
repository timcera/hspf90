!     These common blocks are used by various user response subroutines

COMMON/cqrspi/nans, lans, dans, quinit, rsinit, zoplin, zopcol, zoplen
INTEGER :: nans, lans, dans, quinit, rsinit, zoplin(64), zopcol(64), zoplen(64)

COMMON/cqrspc/quest, tans, uans, txt, omsg1, omsg2, obuff, ibuff
CHARACTER(len=1) :: quest(78), tans(480), uans(20), txt(64, 2), &
    omsg1(30), omsg2(30), obuff(80), ibuff(80)

SAVE/cqrspi/, /cqrspc/
