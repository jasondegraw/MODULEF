      SUBROUTINE SWAPCL(P1,P2,C1,C2)
      REAL P1(4),P2(4)
      INTEGER C1(4),C2(4)
  
      INTEGER I,K
      REAL R
      DO 1 I=1,4
        R=P2(I)
        K=C2(I)
        P2(I)=P1(I)
        C2(I)=C1(I)
        P1(I)=R
        C1(I)=K
1     CONTINUE
      END
