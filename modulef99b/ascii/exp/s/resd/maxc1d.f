      SUBROUTINE MAXC1D(C,A,B,N,K)
C **********************************************************************
C                            MAXC1D
C **********************************************************************
C FORMATION DE C=C-T(A)*B LE PRODUIT EST EFFECTUE A PARTIR DU PRE
C MIER ELEMENT NON NUL DE CHAQUE COLONNE DE B
C   VERSION DOUBLE PRECISION
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE PRECISION S,C,A,B
      DIMENSION C(N,K),A(N,N),B(N,K)
      DO 1 J=1,K
        DO 2 L=1,N
        M=L
        IF(DABS(B(L,J)) .GT. 1.E-30) GOTO 4
    2   CONTINUE
      GOTO1
    4 DO 3 I=1,N
      S=0.D0
        DO 5 J1=M,N
    5   S=S+A(J1,I)*B(J1,J)
    3 C(I,J)=C(I,J)-S
    1 CONTINUE
      END
