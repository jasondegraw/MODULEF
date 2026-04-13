      SUBROUTINE INV3D(P,A,N,K)
C **********************************************************************
C                            INV3D
C **********************************************************************
C  BUT DU  SOUS-PROGRAMME
C -----------------------
C     RESOLUTION DE A*R=P AVEC R PLACE EN P
C     A EST  TRIANGULAIRE  SUPERIEURE
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE PRECISION S,P,A
      DIMENSION P(N,K),A(N,N)
      DO 1  I=1,N
      DO 1 J=1,K
      S=0.D0
      IF(I.EQ.1) GOTO 1
      N1=N+2- I
      DO 3 L=N1,N
    3 S=S + A(N+1-I,L)*P(L,J)
    1 P(N+1-I,J)=(P(N+1-I,J)-S)/A(N+1-I,N+1-I)
      END
