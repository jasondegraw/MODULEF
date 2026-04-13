      SUBROUTINE MAXMCR(C,A,B,N,K,D)
C **********************************************************************
C                            MAXMCR
C **********************************************************************
C  FORMATION DE C=C-T(A)*B*D  LE PRODUIT EST EFFECTUE A PARTIR DU
C     PREMIER ELEMENT NON NUL DE CHAQUE COLONNE DE B
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DIMENSION C(N,K),A(N,N),B(N,K),D(*)
      DO 1 J=1,K
      DO 2 L=1,N
      M=L
      IF(ABS(B(L,J)) .GT.1.E-10) GOTO 4
    2 CONTINUE
      GOTO 1
    4 DO 3 I=1,N
      DO 3 J1=M,N
    3 C(I,J)=C(I,J) - A(J1,I)*B(J1,J)*D(J1)
    1 CONTINUE
      END
