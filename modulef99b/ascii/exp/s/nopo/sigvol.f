      SUBROUTINE SIGVOL(NCGE,NPO,COOR,INV)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : DONNER LE SIGNE DU VOLUME DE L'ELEMENT NCGE
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL.G INRIA 1988
C     .................................................................
      REAL COOR(3,*)
      INTEGER NPO(*)
      REAL V1(3),V2(3),V3(3),PV(3)
C
      INV = 0
      IF ( NCGE .EQ. 3 ) THEN
C        ------   CAS DU TRIANGLE   ------
         IP1 = NPO(1)
         IP2 = NPO(2)
         IP3 = NPO(3)
         X1 = COOR(1,IP1)
         X2 = COOR(1,IP2)
         X3 = COOR(1,IP3)
         Y1 = COOR(2,IP1)
         Y2 = COOR(2,IP2)
         Y3 = COOR(2,IP3)
         Z1 = COOR(3,IP1)
         Z2 = COOR(3,IP2)
         Z3 = COOR(3,IP3)
C
         V1(1) = X2 - X1
         V2(1) = X3 - X1
         V1(2) = Y2 - Y1
         V2(2) = Y3 - Y1
         V1(3) = Z2 - Z1
         V2(3) = Z3 - Z1
         PS    = V1(1)*V2(2) - V1(2)*V2(1)
     +         - V1(2)*V2(3) + V1(3)*V2(2)
     +         + V1(3)*V2(1) - V1(1)*V2(3)
         PS= PS / 2.
      ELSE IF ( NCGE .EQ. 4 ) THEN
C        ------   CAS DU QUADRANGLE   ------
         IP1 = NPO(1)
         IP2 = NPO(2)
         IP3 = NPO(3)
         X1 = COOR(1,IP1)
         X2 = COOR(1,IP2)
         X3 = COOR(1,IP3)
         Y1 = COOR(2,IP1)
         Y2 = COOR(2,IP2)
         Y3 = COOR(2,IP3)
         Z1 = COOR(3,IP1)
         Z2 = COOR(3,IP2)
         Z3 = COOR(3,IP3)
C
         V1(1) = X2 - X1
         V2(1) = X3 - X1
         V1(2) = Y2 - Y1
         V2(2) = Y3 - Y1
         V1(3) = Z2 - Z1
         V2(3) = Z3 - Z1
         PV1    = V1(1)*V2(2) - V1(2)*V2(1)
     +          - V1(2)*V2(3) + V1(3)*V2(2)
     +          + V1(3)*V2(1) - V1(1)*V2(3)
         IP1 = NPO(1)
         IP2 = NPO(3)
         IP3 = NPO(4)
         X1 = COOR(1,IP1)
         X2 = COOR(1,IP2)
         X3 = COOR(1,IP3)
         Y1 = COOR(2,IP1)
         Y2 = COOR(2,IP2)
         Y3 = COOR(2,IP3)
         Z1 = COOR(3,IP1)
         Z2 = COOR(3,IP2)
         Z3 = COOR(3,IP3)
C
         V1(1) = X2 - X1
         V2(1) = X3 - X1
         V1(2) = Y2 - Y1
         V2(2) = Y3 - Y1
         V1(3) = Z2 - Z1
         V2(3) = Z3 - Z1
         PV2    = V1(1)*V2(2) - V1(2)*V2(1)
     +          - V1(2)*V2(3) + V1(3)*V2(2)
     +          + V1(3)*V2(1) - V1(1)*V2(3)
         PS = ( PV1 + PV2 ) / 2.
      ELSE IF ( NCGE .EQ. 5 ) THEN
C        ------   CAS DU TETRAEDRE   ------
         IP1 = NPO(1)
         IP2 = NPO(2)
         V1(1) = COOR(1,IP2) - COOR(1,IP1)
         V1(2) = COOR(2,IP2) - COOR(2,IP1)
         V1(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(1)
         IP2 = NPO(3)
         V2(1) = COOR(1,IP2) - COOR(1,IP1)
         V2(2) = COOR(2,IP2) - COOR(2,IP1)
         V2(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(1)
         IP2 = NPO(4)
         V3(1) = COOR(1,IP2) - COOR(1,IP1)
         V3(2) = COOR(2,IP2) - COOR(2,IP1)
         V3(3) = COOR(3,IP2) - COOR(3,IP1)
C
         PV(1)  = V1(2)*V2(3) - V1(3)*V2(2)
         PV(2)  = V1(3)*V2(1) - V1(1)*V2(3)
         PV(3)  = V1(1)*V2(2) - V1(2)*V2(1)
         PS = 0.
         DO 1 J=1,3
            PS = PS + PV(J)*V3(J)
    1    CONTINUE
         PS = PS / 6.
      ELSE IF ( NCGE .EQ. 6 ) THEN
C        ------   CAS DU PENTAEDRE   ------
         IP1 = NPO(1)
         IP2 = NPO(2)
         V1(1) = COOR(1,IP2) - COOR(1,IP1)
         V1(2) = COOR(2,IP2) - COOR(2,IP1)
         V1(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(1)
         IP2 = NPO(3)
         V2(1) = COOR(1,IP2) - COOR(1,IP1)
         V2(2) = COOR(2,IP2) - COOR(2,IP1)
         V2(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(1)
         IP2 = NPO(4)
         V3(1) = COOR(1,IP2) - COOR(1,IP1)
         V3(2) = COOR(2,IP2) - COOR(2,IP1)
         V3(3) = COOR(3,IP2) - COOR(3,IP1)
C
         PV(1)  = V1(2)*V2(3) - V1(3)*V2(2)
         PV(2)  = V1(3)*V2(1) - V1(1)*V2(3)
         PV(3)  = V1(1)*V2(2) - V1(2)*V2(1)
         PS1 = 0.
         DO 2 J=1,3
            PS1 = PS1 + PV(J)*V3(J)
    2    CONTINUE
C
         IP1 = NPO(4)
         IP2 = NPO(6)
         V1(1) = COOR(1,IP2) - COOR(1,IP1)
         V1(2) = COOR(2,IP2) - COOR(2,IP1)
         V1(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(4)
         IP2 = NPO(5)
         V2(1) = COOR(1,IP2) - COOR(1,IP1)
         V2(2) = COOR(2,IP2) - COOR(2,IP1)
         V2(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(4)
         IP2 = NPO(2)
         V3(1) = COOR(1,IP2) - COOR(1,IP1)
         V3(2) = COOR(2,IP2) - COOR(2,IP1)
         V3(3) = COOR(3,IP2) - COOR(3,IP1)
C
         PV(1)  = V1(2)*V2(3) - V1(3)*V2(2)
         PV(2)  = V1(3)*V2(1) - V1(1)*V2(3)
         PV(3)  = V1(1)*V2(2) - V1(2)*V2(1)
         PS2 = 0.
         DO 3 J=1,3
            PS2 = PS2 + PV(J)*V3(J)
    3    CONTINUE
C
         IP1 = NPO(2)
         IP2 = NPO(6)
         V1(1) = COOR(1,IP2) - COOR(1,IP1)
         V1(2) = COOR(2,IP2) - COOR(2,IP1)
         V1(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(2)
         IP2 = NPO(3)
         V2(1) = COOR(1,IP2) - COOR(1,IP1)
         V2(2) = COOR(2,IP2) - COOR(2,IP1)
         V2(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(2)
         IP2 = NPO(4)
         V3(1) = COOR(1,IP2) - COOR(1,IP1)
         V3(2) = COOR(2,IP2) - COOR(2,IP1)
         V3(3) = COOR(3,IP2) - COOR(3,IP1)
C
         PV(1)  = V1(2)*V2(3) - V1(3)*V2(2)
         PV(2)  = V1(3)*V2(1) - V1(1)*V2(3)
         PV(3)  = V1(1)*V2(2) - V1(2)*V2(1)
         PS3 = 0.
         DO 4 J=1,3
            PS3 = PS3 + PV(J)*V3(J)
    4    CONTINUE
         PS = PS1 + PS2 + PS3
         PS = PS / 3.
      ELSE IF ( NCGE .EQ. 7 ) THEN
C        ------   CAS DE L'HEXAEDRE  ------
         IP1 = NPO(1)
         IP2 = NPO(2)
         V1(1) = COOR(1,IP2) - COOR(1,IP1)
         V1(2) = COOR(2,IP2) - COOR(2,IP1)
         V1(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(1)
         IP2 = NPO(3)
         V2(1) = COOR(1,IP2) - COOR(1,IP1)
         V2(2) = COOR(2,IP2) - COOR(2,IP1)
         V2(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(1)
         IP2 = NPO(6)
         V3(1) = COOR(1,IP2) - COOR(1,IP1)
         V3(2) = COOR(2,IP2) - COOR(2,IP1)
         V3(3) = COOR(3,IP2) - COOR(3,IP1)
C
         PV(1)  = V1(2)*V2(3) - V1(3)*V2(2)
         PV(2)  = V1(3)*V2(1) - V1(1)*V2(3)
         PV(3)  = V1(1)*V2(2) - V1(2)*V2(1)
         PS1 = 0.
         DO 5 J=1,3
            PS1 = PS1 + PV(J)*V3(J)
    5    CONTINUE
C
         IP1 = NPO(1)
         IP2 = NPO(3)
         V1(1) = COOR(1,IP2) - COOR(1,IP1)
         V1(2) = COOR(2,IP2) - COOR(2,IP1)
         V1(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(1)
         IP2 = NPO(4)
         V2(1) = COOR(1,IP2) - COOR(1,IP1)
         V2(2) = COOR(2,IP2) - COOR(2,IP1)
         V2(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(1)
         IP2 = NPO(8)
         V3(1) = COOR(1,IP2) - COOR(1,IP1)
         V3(2) = COOR(2,IP2) - COOR(2,IP1)
         V3(3) = COOR(3,IP2) - COOR(3,IP1)
C
         PV(1)  = V1(2)*V2(3) - V1(3)*V2(2)
         PV(2)  = V1(3)*V2(1) - V1(1)*V2(3)
         PV(3)  = V1(1)*V2(2) - V1(2)*V2(1)
         PS2 = 0.
         DO 6 J=1,3
            PS2 = PS2 + PV(J)*V3(J)
    6    CONTINUE
C
         IP1 = NPO(1)
         IP2 = NPO(3)
         V1(1) = COOR(1,IP2) - COOR(1,IP1)
         V1(2) = COOR(2,IP2) - COOR(2,IP1)
         V1(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(1)
         IP2 = NPO(8)
         V2(1) = COOR(1,IP2) - COOR(1,IP1)
         V2(2) = COOR(2,IP2) - COOR(2,IP1)
         V2(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(1)
         IP2 = NPO(6)
         V3(1) = COOR(1,IP2) - COOR(1,IP1)
         V3(2) = COOR(2,IP2) - COOR(2,IP1)
         V3(3) = COOR(3,IP2) - COOR(3,IP1)
C
         PV(1)  = V1(2)*V2(3) - V1(3)*V2(2)
         PV(2)  = V1(3)*V2(1) - V1(1)*V2(3)
         PV(3)  = V1(1)*V2(2) - V1(2)*V2(1)
         PS3 = 0.
         DO 7 J=1,3
            PS3 = PS3 + PV(J)*V3(J)
    7    CONTINUE
C
         IP1 = NPO(6)
         IP2 = NPO(3)
         V1(1) = COOR(1,IP2) - COOR(1,IP1)
         V1(2) = COOR(2,IP2) - COOR(2,IP1)
         V1(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(6)
         IP2 = NPO(8)
         V2(1) = COOR(1,IP2) - COOR(1,IP1)
         V2(2) = COOR(2,IP2) - COOR(2,IP1)
         V2(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(6)
         IP2 = NPO(7)
         V3(1) = COOR(1,IP2) - COOR(1,IP1)
         V3(2) = COOR(2,IP2) - COOR(2,IP1)
         V3(3) = COOR(3,IP2) - COOR(3,IP1)
C
         PV(1)  = V1(2)*V2(3) - V1(3)*V2(2)
         PV(2)  = V1(3)*V2(1) - V1(1)*V2(3)
         PV(3)  = V1(1)*V2(2) - V1(2)*V2(1)
         PS4 = 0.
         DO 8 J=1,3
            PS4 = PS4 + PV(J)*V3(J)
    8    CONTINUE
C
         IP1 = NPO(1)
         IP2 = NPO(5)
         V1(1) = COOR(1,IP2) - COOR(1,IP1)
         V1(2) = COOR(2,IP2) - COOR(2,IP1)
         V1(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(1)
         IP2 = NPO(6)
         V2(1) = COOR(1,IP2) - COOR(1,IP1)
         V2(2) = COOR(2,IP2) - COOR(2,IP1)
         V2(3) = COOR(3,IP2) - COOR(3,IP1)
         IP1 = NPO(1)
         IP2 = NPO(8)
         V3(1) = COOR(1,IP2) - COOR(1,IP1)
         V3(2) = COOR(2,IP2) - COOR(2,IP1)
         V3(3) = COOR(3,IP2) - COOR(3,IP1)
C
         PV(1)  = V1(2)*V2(3) - V1(3)*V2(2)
         PV(2)  = V1(3)*V2(1) - V1(1)*V2(3)
         PV(3)  = V1(1)*V2(2) - V1(2)*V2(1)
         PS5 = 0.
         DO 9 J=1,3
            PS5 = PS5 + PV(J)*V3(J)
    9    CONTINUE
         PS = PS1 + PS2 + PS3 + PS4 + PS5
         PS = PS / 6.
      END IF
C
      IF (PS .LT. 0. ) THEN
         INV = 1
      ELSE IF ( PS .EQ. 0. ) THEN
         INV = -1
      END IF
      END
