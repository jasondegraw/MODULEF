      SUBROUTINE MC04BD(A,ALPHA,BETA,M,IA,Q)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                 SP MC04BD
C                 ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRIDIAGONALISER LA MATRICE SYMETRIQUE A
C ----   VERSION DOUBLE PRECISION
C PARAMETRES D ENTREE :
C ---------------------
C A      : MATRICE SYMETRIQUE PLEINE
C M      : ORDRE DE LA MATRICE A
C IA     : 1 ERE DIMENSION DU TABLEAU A
C Q      : TABLEAU DE TRAVAIL DE DIMENSION M
C PARAMETRES DE SORTIE :
C ----------------------
C ALPHA  : DIAGONALE DE LA MATRICE TRIDIAGONALE
C BETA   : SOUS DIAGONALE : BETA(1) N EST PAS UTILISE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C CE SP EST ISSUE DE LA BIBLIOTHEQUE HARWELL IL Y EST APPELLE MC04BD
C ......................................................................
C ###### 27/03/72 LAST LIBRARY UPDATE
      DOUBLE PRECISION A,ALPHA,BETA,Q,PP,PP1,H,QJ,BIGK
      DIMENSION A(IA,*),ALPHA(*),BETA(*),Q(*)
      ALPHA(1)=A(1,1)
      DO 21 J=2,M
      J1=J-1
      DO 22 I=1,J1
      A(I,J)=A(J,I)
   22 CONTINUE
      ALPHA(J)=A(J,J)
   21 CONTINUE
C      M1=M-1    OPTIM
      M2=M-2
      DO 1 I=1,M2
      PP=0.0D0
      I1=I+1
      DO 2 J=I1,M
      PP=PP+A(I,J)**2
    2 CONTINUE
      PP1=DSQRT(PP)
      IF(A(I,I+1))3,5,5
    5 BETA(I+1)=-PP1
      GO TO 6
    3 BETA(I+1)=PP1
    6 IF(PP)1,1,17
   17 H=PP-BETA(I+1)*A(I,I+1)
      A(I,I+1)=A(I,I+1)-BETA(I+1)
      DO 7 KI=I1,M
      QJ=0.0D0
      DO 8 KJ=I1,KI
      QJ=QJ+A(KJ,KI)*A(I,KJ)
    8 CONTINUE
      IF(KI-M)19,20,20
   19 I2=KI+1
      DO 18 KJ=I2,M
      QJ=QJ+A(KI,KJ)*A(I,KJ)
   18 CONTINUE
   20 Q(KI)=QJ/H
    7 CONTINUE
      BIGK=0.0D0
      DO 9 KJ=I1,M
      BIGK=BIGK+A(I,KJ)*Q(KJ)
    9 CONTINUE
      BIGK=BIGK/(2.0*H)
      DO 10 KJ=I1,M
      Q(KJ)=Q(KJ)-BIGK*A(I,KJ)
   10 CONTINUE
      DO 11 KI=I1,M
      DO 12 KJ=KI,M
      A(KI,KJ)=A(KI,KJ)-Q(KI)*A(I,KJ)-Q(KJ)*A(I,KI)
   12 CONTINUE
   11 CONTINUE
    1 CONTINUE
      DO 23 I=2,M
      H=ALPHA(I)
      ALPHA(I)=A(I,I)
      A(I,I)=H
   23 CONTINUE
      BETA(M)=A(M-1,M)
      END
