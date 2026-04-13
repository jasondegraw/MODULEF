      SUBROUTINE  INV2CD(P,A,N,K)
C **********************************************************************
C                            INV2CD
C **********************************************************************
C  BUT DU  SOUS-PROGRAMME
C -----------------------
C     RESOLUTION DE T(A)*L=P  AVEC A TRIANGULAIRE SUPERIEURE DE
C     DIAGONALE UNITE DE DIMENSION N*N   P EST DE DIMENSION N*K ET
C     PORTE LE RESULTAT
C VERSION DOUBLE PRECISION
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      LOGICAL V
      DOUBLE  PRECISION S,P,A
      DIMENSION P(N,K),A(N,N)
      DO 1 J=1,K
    1 P(1,J)=P(1,J)/A(1,1)
      DO 2 J=1,K
      V=.FALSE.
      S=0.D0
      DO 2 I=2,N
      II=I-1
      IF(V) S=0.D0
      IF(V)  GOTO 3
      IF(DABS(P(I-1 ,J)) .LE. 1.E-30)  GOTO 2
      V=.TRUE.
      M=I-1
    3 DO 4  L=M,II
    4 S=S + A(L,I)*P(L,J)*A(L,L)
    2 P(I,J)=(P(I,J)-S)/A(I,I)
      END
