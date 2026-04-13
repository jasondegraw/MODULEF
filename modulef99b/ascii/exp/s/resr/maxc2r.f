      SUBROUTINE MAXC2R(C,A,B,N,K)
C **********************************************************************
C                            MAXC2R
C **********************************************************************
C FORMATION DE C=C-A*B LE PRODUIT EST EFFECTUE A PARTIR DU PREMIER
C ELEMENT NON NUL DE CHAQUELIGNE DE A
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DIMENSION C(N,K),A(N,N),B(N,K)
      DO 1 I=1,N
      DO 1 L=1,N
      IF(ABS(A(I,L)).LT.1.E-8)GOTO 1
      DO 3 J=1,K
    3   C(I,J)=C(I,J)-A(I,L)*B(L,J)
    1 CONTINUE
      END
