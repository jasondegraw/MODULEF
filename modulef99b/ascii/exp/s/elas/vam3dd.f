      SUBROUTINE VAM3DD(AS,DLAM,IRES)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                 SOUS-PROGRAMME VAM3DD
C                 ---------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES VALEURS  PROPRES D UNE MATRICE 3X3 SYMETRIQUE
C ----- EN DOUBLE PRECISION.
C
C PARAMETRES D'ENTREE :
C ---------------------
C    AS      : COEFFICIENTS DE LA MATRICE. LA PARTIE TRIANGULAIRE
C              INFERIEURE EST STOCKEE LIGNE PAR LIGNE
C
C PARAMETRES DE SORTIE :
C ----------------------
C    DLAM    : VECTEUR DE DIMENSION 3 CONTENANT LES VALEURS PROPRES
C    IRES    : 0 SI CALCUL OK\
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR  :  VERSION 3.3   MARINA VIDRASCU  INRIA  JANVIER 1982
C ....................................................................
      DOUBLE PRECISION AA,AS,DLAM,X,Y,Z,TA,TB,TC,TE,TF,DNORM,EPS,
     +                 A1,A2,A3,B1,B2
      DIMENSION AA(6),DLAM(*),AS(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(1X,131('%')/' ERREUR:SP VAM3DD LE POLYNOME ',
     +      'CARACTERISTIQUE ASSOCIE A UNE MATRICE SYMETRIQUE',
     +      ' DOIT AVOIR 3 RACINES REELLES'/1X,131('%'))
C      
      IRES=0
      EPS   = 1.D-12
      DNORM = 0.D+00
      DO 1 J=1,6
         DNORM = DMAX1(DNORM, DABS(AS(J)) )
    1 CONTINUE
      IF (DNORM .GT. EPS) GO TO 22
C
C    TOUS LES COEFF SONT < EPS
C    -------------------------
      DO 21 J=1,3
         DLAM(J) = 0.D+00
   21 CONTINUE
      RETURN
   22 CONTINUE
      DO 2 J=1,6
         AA(J) = AS(J) / DNORM
    2 CONTINUE
C
C    COEFFICIENTS DU POLYNOME CARACTERISTIQUE
C    P(X) = X**3 + A3*X**2 + A2*X + A1
C    ----------------------------------------
C    RECHERCHE DES ZEROS
C
      DO 3 I=1,6
    3    IF (DABS(AA(I)) .LT. EPS) AA(I) = 0.D+00
C
      A1 =  AA(1)*AA(5)*AA(5) + AA(6)*AA(2)*AA(2) + AA(3)*AA(4)*AA(4)
     +      - AA(1)*AA(3)*AA(6) - 2.D+00*AA(2)*AA(4)*AA(5)
      A2 =  AA(1)*AA(3) + AA(1)*AA(6) + AA(3)*AA(6) - AA(5)*AA(5)
     +      - AA(2)*AA(2) - AA(4)*AA(4)
      A3 =- AA(1) - AA(3) - AA(6)
C
      IF(A1 .EQ. 0.D+00) GO TO 7
C
      A3 = A3 / 3.D+00
      A2 = A2 / 3.D+00
C
      X    = A2 - A3*A3
      Y    = A1 - A3*( X+X+A2 )
      Z    = Y*Y + 4.D+00*X*X*X
      IF(Z .GE. 0.D+00) GO TO 8
C
C    3 RACINES REELLES
C    -----------------
      DLAM(1) = -2.D+00 * DSQRT(-X)
      Y       = Y / ( DLAM(1)*X )
      X       = DLAM(1)
      Y       = DATAN2( DSQRT(1.D+00 - Y) , DSQRT(1.D+00 + Y) )
     +          * 0.666666666666666667D0
      IF(A3 .LT. 0.D+00) Y = Y + 2.094395102393195D+00
      DLAM(1) = X * DCOS(Y) - A3
C
    4 CONTINUE
      B1 = - A1 / DLAM(1)
      B2 = (B1-3.D+00*A2) / DLAM(1)
      IF(DABS(DLAM(1)**3) .LE. DABS(A1)) B2 = DLAM(1) + 3.D+00*A3
C
    5 CONTINUE
      X       = B2*B2 - 4.D+00*B1
      IF(X .LT. 0.D+00) GO TO 6
      DLAM(3) = -DSIGN(0.5D0,B2) * ( DSQRT(X) + DABS(B2) )
      DLAM(2) = 0.D+00
      IF(DLAM(3) .NE. 0.D+00) DLAM(2) = B1 / DLAM(3)
      N = 3
      GO TO 13
    6 DLAM(2) = - 0.5D+00 * B2
      DLAM(3) =   0.5D+00 * DSQRT(-X)
      N = 1
      GO TO 13
C
    7 DLAM(1) = 0.D+00
      B1 = A2
      B2 = A3
      GO TO 5
C
    8 N  = 1
      TA = DSQRT(Z)
      TB = (DABS(Y) + TA) * 0.5D+00
      TC = TB ** 0.333333333333333D+00
      IF (TC .GT. 0.D+00) GO TO 9
      DLAM(1) = - A3
      DLAM(2) = - A3
      DLAM(3) = - A3
      GO TO 15
    9 CONTINUE
      TC = TC - (TC**3-TB) / (3.D+00*TC*TC)
      TE = TC*TC + DABS(X)
      TF = 1.D+00 / ((X/TC)**2+TE)
      IF(X .LT. 0.D+00) GO TO 10
      X  = TE / TC
      Z  = Y * TF
      GO TO 11
   10 X  = TA * TF
      Z  = DSIGN(1.D+00,Y) * TE / TC
   11 IF(Z*A3 .LT. 0.D+00) GO TO 12
      DLAM(1) = - Z - A3
      GO TO 4
   12 CONTINUE
      DLAM(2) = 0.5D+00 * Z - A3
      DLAM(3) = 0.5D+00 * DSQRT(3.D+00) * DABS(X)
      DLAM(1) = - A1 / ( DLAM(2)*DLAM(2) + DLAM(3)*DLAM(3) )
   13 CONTINUE
      IF (N .EQ. 3) GO TO 15
      IF (DABS(DLAM(3)) .GT. 1.D-04) GO TO 14
      DLAM(3) = DLAM(2)
      GO TO 15
   14 WRITE (IMPRIM,100)
      IRES=1
      RETURN
C
   15 CONTINUE
      DO 16 J=1,3
         DLAM(J) = DLAM(J) * DNORM
   16 CONTINUE
      END
