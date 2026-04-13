      SUBROUTINE INV2BS(P,A,N,K)
C **********************************************************************
C                            INV2BS
C **********************************************************************
C     RESOLUTION DE  T(A)*U=P  AVEC A TRIANGULAIRE SUPERIEURE DE
C     DIMENSION N*N  DE DIAGONALE UNITE   P EST DE DIMENSION N*K ET
C     PORTE LE RESULTAT
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      LOGICAL V
      DOUBLE PRECISION S
      DIMENSION P(N,K),A(N,N)
      DO 2 J=1,K
      V=.FALSE.
      S=0.D0
      DO 2 I=2,N
      II=I-1
      IF(V) S=0.D0
      IF(V)  GOTO 3
      IF( ABS(P(I-1,J)) .LE.1.E-10) GOTO 2
      V=.TRUE.
      M=I-1
    3 DO 4  L=M,II
    4 S=S + A(L,I)*P(L,J)
    2 P(I,J)=(P(I,J) -S)
      END
