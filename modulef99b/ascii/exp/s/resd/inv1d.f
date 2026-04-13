      SUBROUTINE INV1D(P,N,M,EPS,NENTRE,NRETOU)
C **********************************************************************
C                            INV1D
C **********************************************************************
C  BUT DU  SOUS-PROGRAMME
C -----------------------
C     RESOLUTION DE T(U)*U=P AVEC U TRIANGULAIRE SUPERIEURE DE
C     DIMENSION N*N   P  PORTE LE RESU3TAT
C     M EST L'ADDRESSE  DE P
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE PRECISION A,B,P
      DIMENSION P(N,N)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
   12 FORMAT('0ERREUR : LE ',I8,'EME COEFFICIENT DIAGONAL DE LA
     + MATRICE U D ADRESSE ',I10,'= RACINE CARREE DE (',E15.7,')< 0
     +'//)
   15 FORMAT(131('%')/'0RESULTATS A VERIFIER : LE ',I8,' EME
     +COEFFICIENT DIAGONAL DE U D ADRESSE ',I10/' EST INFERIEURE
     +AU SEUIL DE PRECISION',E13.6/131('%'))
      DO 1 I=1,N
      A=0.D0
      IF(I.EQ. 1) GOTO 5
      II= I-1
      DO 2  L=1,II
    2 A= A +P(L,I)*P(L,I)
    5 B=P(I,I)-A
      IF(B) 10,10,11
   10 WRITE (IMPRIM,12) I,M,B
      STOP
   11 IF(B-EPS*P(I,I)) 13,13,14
   13 WRITE (IMPRIM,15) I,M,EPS
      NRETOU=1
      IF(NENTRE-1) 16,14,16
   14 P(I,I)=DSQRT(B)
      IF(I.EQ. N) GOTO 1
      III= I+1
      DO 3  J=III,N
      A=0.D0
      IF(I.EQ. 1) GOTO 3
      DO 4  L=1,II
    4 A=A + P(L,I)*P(L,J)
    3 P(I,J)=(P(I,J)-A)/P(I,I)
    1 CONTINUE
   16 RETURN
      END
