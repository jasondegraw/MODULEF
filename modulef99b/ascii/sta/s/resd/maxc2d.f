      SUBROUTINE MAXC2D(C,A,B,N,K)
C **********************************************************************
C                            MAXC2D
C **********************************************************************
C FORMATION DE C=C-A*B LE PRODUIT EST EFFECTUE A PARTIR DU PREMIER
C ELEMENT NON NUL DE CHAQUELIGNE DE A
C   VERSION DOUBLE PRECISION
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE PRECISION C,A,B
      DIMENSION C(N,K),A(N,N),B(N,K)
      DO 1 I=1,N
      DO 1 L=1,N
      IF(DABS(A(I,L)) .LT. 1.E-30) GOTO 1
      DO 3 J=1,K
    3   C(I,J)=C(I,J)-A(I,L)*B(L,J)
    1 CONTINUE
      END
