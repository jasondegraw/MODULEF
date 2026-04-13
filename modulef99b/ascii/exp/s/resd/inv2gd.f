      SUBROUTINE INV2GD(P,A,N,K)
C **********************************************************************
C                            INV2GD
C **********************************************************************
C RESOLUTION DE T(P)*U=T(A) AVEC P TRIANGULAIRE SUPERIEURE  DE
C DIMENSION  N*N  A EST DE DIMENSION N*K ET PORTE  LE  RESULTAT
C VERSION DOUBLE PRECISION
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE  PRECISION S,P,A
      LOGICAL V
      DIMENSION P(N,N),A(K,N)
      DO 1 I=1,K
    1 A(I,1)=A(I,1)/P(1,1)
      DO 2 I=1,K
        V=.FALSE.
        S=0.D0
          DO 2 J=2,N
            JJ=J-1
            IF(V) S=0.D0
            IF(V)  GOTO 3
             IF(DABS(A(I,J-1)) .LE.1.E-30) GOTO 2
             V=.TRUE.
             M=J-1
    3     DO 4 L=M,JJ
    4     S=S + A(I,L)*P(L,J)
    2 A(I,J)=(A(I,J)-S)/P(J,J)
      END
