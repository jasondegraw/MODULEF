      SUBROUTINE  INVGAD(A,N,M1,EPS,NENTRE,NRETOU)
C **********************************************************************
C                            INVGAD
C **********************************************************************
C CE S.P.  DECOMPOSE  SELON  LA  METHODE  DE  GAUSS  LA  SS-MATRICE A
C DE  DIMENSION  N*N
C VERSION DOUBLE PRECISION
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE  PRECISION  S,A,AA
      DIMENSION A(N,N)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
   12 FORMAT(131('%')/' RESULTATS A VERIFIER: LE ',I7,'COEFFICIENT
     +DIAGONAL DE LA SS-MATRICE D ADRESSE ',I12,' EST EN RELATIF AU DESS
     +OUS DE LA'/' PRECISION '/' EPS=',G15.7,' S=',G15.7,' A= ',
     +G15.7/131('%'))
      DO 1   I=2,N
          II=I-1
           DO  3  J=1,II
             S=0.D0
              IF(J .EQ. 1) GOTO 3
             JJ=J-1
                DO  4  K=1,JJ
    4           S = S + A(I,K)*A(K,J)
    3          A(I,J)=(A(I,J)-S)/A(J,J)
           S=0.D0
          DO  5  K=1,II
    5      S=S + A(I,K)*A(K,I)
      AA=A(I,I)
      S=AA-S
C TEST SUR LA PRECISION DU PIVOT
      IF(DABS(S) - EPS*DABS(AA)) 10,10,11
   10 WRITE (IMPRIM,12) I,M1,EPS,S,AA
      NRETOU=1
         IF(NENTRE) 11,13,11
   11    A(I,I)=S
    2  JJ=I+1
        IF(I.EQ.N) GOTO 1
       DO 6  J=JJ,N
         S=0.D0
         DO  7 K=1,II
    7    S=S + A(I,K)*A(K,J)
    6  A(I,J)=A(I,J)-S
    1 CONTINUE
   13 CONTINUE
      END
