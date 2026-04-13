      SUBROUTINE DPENH2(H,R,Q,M,N)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE R=H*Q
C
C  VERSION DU 03-03-1978     VAZEILLES     D.M.A.J.  10-06-1982
C  Q(9,3,9,3) REMPLACE PAR Q(9,3,27) : PATRICK LAUG INRIA 24/05/83
C ....................................................................
      DOUBLE PRECISION H,R,Q
      DIMENSION        H(3,*),R(3,*),Q(9,3, *)
      I1=0
      M2=M+2
      N2=N+2
      DO 1 I=M,M2
      I1=I1+1
      J1=0
      DO 2 J=N,N2
      J1=J1+1
      R(I1,J1)=0.
      DO 3 K=1,3
      DO 4 L=1,3
      R(I1,J1)=R(I1,J1)+H(K,L)*Q(I,K,J+(L-1)*9)
    4 CONTINUE
    3 CONTINUE
    2 CONTINUE
    1 CONTINUE
      END
