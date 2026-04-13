      SUBROUTINE DESREB(B,NB,A,NA,N)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               DSTEER  INRIA
C ----------------------------------------------------------------------
C
C     RESOLUTION DU SYSTEME A*X=B  OU A=L*TL
C
      DOUBLE PRECISION A(*),B(*),SUM
      DIMENSION NB(*),NA(*)
C
C     LES DESCENTES
C
      DO 30 I=1,N
      N1=NA(I+1)
      LONG=N1-NA(I)-1
      SUM=0.
      IF(LONG.LE.0) GO TO 20
      DO 10 K=1,LONG
      NK=NB(I-K)
      N3=N1-K
      SUM=SUM+A(N3)*B(NK)
   10 CONTINUE
   20 CONTINUE
      NK=NB(I)
      B(NK)=(B(NK)-SUM)/A(N1)
   30 CONTINUE
C
C     LES REMONTES
C
      N1=N+1
      DO 50 I=1,N
      N2=N1-I
      N3=NA(N2+1)
      LONG=N3-NA(N2)-1
      NK=NB(N2)
      B(NK)=B(NK)/A(N3)
      SUM=B(NK)
      IF(LONG.LE.0) GO TO 50
      DO 40 K=1,LONG
      NK=NB(N2-K)
      N4=N3-K
      B(NK)=B(NK)-A(N4)*SUM
   40 CONTINUE
   50 CONTINUE
      END
