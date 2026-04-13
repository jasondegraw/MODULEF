      SUBROUTINE  RECTA2(P1,P2)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT : TRACE LE RECTANGLE D'EXTERMITES P1 P2
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL P1(2),P2(2)
      CALL  MOV2TO(P1,P1(2))
      CALL  LIN2TO(P2,P1(2))
      CALL  LIN2TO(P2,P2(2))
      CALL  LIN2TO(P1,P2(2))
      CALL  LIN2TO(P1,P1(2))
      END
