      SUBROUTINE DRWSEG(P1,P2,SEG,MAT,H,L)
      REAL MAT(4,4),P1(3),P2(3),H,L
      EXTERNAL SEG
C
      REAL PP1(4),PP2(4)
      INTEGER I
      DATA PP1(4)/1./,PP2(4)/1./
C
      DO 1 I=1,3
      PP1(I)=P1(I)
1     PP2(I)=P2(I)
      PP1(1)=PP1(1)/L
      PP2(1)=PP2(1)/L
      PP1(2)=PP1(2)/H
      PP2(2)=PP2(2)/H
      CALL TRSFO1(PP1,MAT)
      CALL TRSFO1(PP2,MAT)
      CALL SEG(PP1(1),PP1(2),PP2(1),PP2(2))
      END
