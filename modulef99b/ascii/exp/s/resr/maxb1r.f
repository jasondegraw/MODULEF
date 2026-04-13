      SUBROUTINE MAXB1R(C,A,B,N,K)
C **********************************************************************
C                            MAXB1R
C **********************************************************************
C BUT:  FORMATION DE C=C + A*B
C       A DE DIMENSION N*N
C       C ET B  DE DIMENSION K*N
C PROGRAMMEUR  : P. VAN INGELANDT    LILLE I   919222
      DOUBLE PRECISION S
      DIMENSION C(K,*),A(N,*),B(K,*)
      DO 1 J=1,K
      DO 1 I=1,N
        S=0.D0
        DO 2  L=1,N
    2    S=S + A(I,L)*B(J,L)
        C(J,I)=C(J,I) + S
    1 CONTINUE
      END
