      SUBROUTINE TABCND(I1,I2,A,B,C,G)
      DOUBLE PRECISION A,B,C,G,S
      DIMENSION A(I2,I1),B(I2,I2),C(I2,I1),G(I1,I1)
C
      DO 1 I=1,I1
      DO 2 J=1,I1
      S=0.D0
      DO 3 L=1,I2
      DO 4 K=1,I2
      S=S+A(K,I)*B(K,L)*C(L,J)
    4 CONTINUE
    3 CONTINUE
      G(I,J)=S
    2 CONTINUE
    1 CONTINUE
      END
