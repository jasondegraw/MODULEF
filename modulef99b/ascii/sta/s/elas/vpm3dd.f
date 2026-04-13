      SUBROUTINE VPM3DD(AS,DLAM,VPROP,IRES)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   SOUS-PROGRAMME VPM3DD
C                   ---------------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES VALEURS ET VECTEURS PROPRES D'UNE MATRICE 3X3
C  ----- SYMETRIQUE EN DOUBLE PRECISION
C
C  LES PARAMETRES:
C  --------------
C     EN ENTREE :
C     ---------
C     AS    : COEFFICIENTS DE LA MATRICE. LA PARTIE TRIANGULAIRE
C             INFERIEURE EST STOCKEE LIGNE PAR LIGNE
C     DLAM  : VECTEUR DONT LA DIMENSION EST 3 QUI CONTIENT
C             LES VALEURS PROPRES
C     EN SORTIE :
C     ---------
C     DLAM  : VECTEUR DONT LA DIMENSION EST 3 QUI CONTIENT
C             LES VALEURS PROPRES
C     VPROP : VPROP(I,J) EST LA I-EME COMPOSANTE DU J-EME VECTEUR
C             PROPRE
C     IRES  : 0 SI CALCULE OK
C  ..................................................................
C   PROGRAMMEUR : VERSION 3.2  MARINA VIDRASCU  INRIA  JANVIER 1982
C  ..................................................................
      DOUBLE PRECISION A,DLAM,VPROP,DL,RO1,RO2,X,D,RO,EPS,ROP,
     +                 PSCAL,EVAL,EVAL1,ERO,NORM,DNORM
      DOUBLE PRECISION AS(*),AA(6)
      DIMENSION A(6),X(3),DLAM(*),VPROP(3,*),DL(3),D(3),PSCAL(2),IP(3)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTYETC(29),IMPRE,IFIETC(3)
      DATA IP/2,3,1/
 1001 FORMAT(1X,131('%')/1X,'ERREUR:SP VPM3DD:L ITERATION INVERSE NE',
     +       ' CONVERGE PAS AU BOUT DE 15 ITERATIONS'/1X,131('%'))
 1000 FORMAT('  LE VECTEUR PROPRE NUMERO ',I2,' EST TROUVE APRES ',I2,
     +       ' ITERATIONS')
C
C   INITIALISATIONS
C   ---------------
      DNORM = 0.D+00
      EPS   = 1.D-12
      EVAL  = 5.D-05
      ERO   = 1.D-02
      IRES=0
C
C   NORMALISATION DES COEFFICIENTS
C   ------------------------------
      DO 30 I=1,3
      DO 30 J=1,3
        VPROP(I,J) = 0.D+00
   30 CONTINUE
      DO 31 J=1,6
        DNORM = MAX(DNORM,ABS(AS(J)))
   31 CONTINUE
C
C   SORTIE SI DNORM < EPS
C   ---------------------
      IF (DNORM .GT. EPS) GO TO 33
      DO 32 I=1,3
        DLAM(I)    = 0.D+00
        VPROP(I,I) = 1.D+00
   32 CONTINUE
      RETURN
   33 CONTINUE
      DO 34 J=1,6
        AA(J) = AS(J) / DNORM
   34 CONTINUE
      DO 35 J=1,3
        DLAM(J) = DLAM(J)/DNORM
   35 CONTINUE
C
C   CALCUL DES VALEURS PROPRES
C   --------------------------
C
C   CALCUL DES VECTEURS PROPRES
C   ---------------------------
C
      DO 2 I=1,3
         X(I) = 1.D0
    2 CONTINUE
      DO 1 IVECT=1,2
C
C          PREPARATION
C
         DO 3 I=1,6
            A(I) = AA(I)
    3    CONTINUE
         ITERAX = 1
         ICONVE = 0
         RO     = 0.D0
         EVAL1  = EVAL
C
C          CALCUL DE A-LAMDA*I
C
          A(1) = A(1)-DLAM(IVECT)
          A(3) = A(3)-DLAM(IVECT)
          A(6) = A(6)-DLAM(IVECT)
C
C          RESOLUTION DE (A-LAMDA*I)X(N+1)=X(N)
C
    4     CONTINUE
C
C          FACTORISATION
C
          D(1)  = A(1)
          IF(ABS(D(1)) .LE. EPS) GO TO 13
          DL(1) = A(2)/D(1)
          D(2)  = A(3)-D(1)*DL(1)*DL(1)
          IF(ABS(D(2)) .LE. EPS*ABS(A(3))) GO TO 13
          DL(2) = A(4)/D(1)
          DL(3) = (A(5)-D(1)*DL(1)*DL(2))/D(2)
          D(3)  = A(6)-D(2)*DL(3)*DL(3)-D(1)*DL(2)*DL(2)
          IF(ABS(D(3)) .LE. EPS*ABS(A(6))) GO TO 13
C
C         LES ITERATIONS
C         -------------
    5     CONTINUE
          VPROP(3,IVECT)=(X(3)-X(1)*DL(2)-X(2)*DL(3)+X(1)*DL(1)*DL(3)
     +                    )/D(3)
          VPROP(2,IVECT)=(X(2)-X(1)*DL(1))/D(2)-VPROP(3,IVECT)*DL(3)
          VPROP(1,IVECT)=X(1)/D(1)-VPROP(2,IVECT)*DL(1)
     +                   -VPROP(3,IVECT)*DL(2)
          NORM =MAX(ABS(VPROP(1,IVECT)),ABS(VPROP(2,IVECT)),
     +               ABS(VPROP(3,IVECT)))
          DO 6 I=1,3
             VPROP(I,IVECT)=VPROP(I,IVECT)/NORM
    6     CONTINUE
C
          RO1  = 0.D0
          RO2  = 0.D0
C
          DO 7 I=1,3
              RO1 = RO1+X(I)*VPROP(I,IVECT)
              RO2 = RO2+VPROP(I,IVECT)*VPROP(I,IVECT)
    7     CONTINUE
          ROP = RO1/RO2/NORM
          IF(ABS(RO-ROP).LE.ABS(RO)*ERO.AND.ITERAX.GE.2) ICONVE = 1
          RO  = ROP
C
C         ORTHOGONALISATION
C
          J   = IVECT-1
          IF(J .EQ. 0) GO TO 10
C
C         CALCUL DES COMPOSANTES DE X(N+1) DS UNE BASE DE V.P
C         (X(N+1),V(II)
C
          PSCAL(1) = 0.D0
          PSCAL(2) = 0.D0
          DO 8 II=1,J
          DO 8 I=1,3
             PSCAL(II) = PSCAL(II)+VPROP(I,IVECT)*VPROP(I,II)
    8     CONTINUE
          DO 9 I=1,3
          DO 9 II=1,J
             VPROP(I,IVECT) = VPROP(I,IVECT)-PSCAL(II)*VPROP(I,II)
    9     CONTINUE
C
   10     CONTINUE
          NORM = 0.D0
          DO 11 I=1,3
             NORM = NORM+VPROP(I,IVECT)*VPROP(I,IVECT)
   11     CONTINUE
C
C        NORMALISATION
C
          DO 12 I=1,3
             VPROP(I,IVECT) = VPROP(I,IVECT)/SQRT(NORM)
             X(I) = VPROP(I,IVECT)
   12     CONTINUE
          IF(ICONVE .EQ. 1) GO TO 14
          ITERAX = ITERAX+1
          IF(ITERAX .LE. 15) GO TO 5
          WRITE (IMPRIM,1001)
          IRES=1
          RETURN
C
C         CORRECTION SI A-LAMDA*I TROP PETIT
C
   13     CONTINUE
          IF(DLAM(IVECT) .EQ. 0.D0) DLAM(IVECT) = 1.D-10
          DLAM(IVECT) = DLAM(IVECT)*(1-EVAL1)
          A(1)        = A(1)+DLAM(IVECT)*EVAL1
          A(3)        = A(3)+DLAM(IVECT)*EVAL1
          A(6)        = A(6)+DLAM(IVECT)*EVAL1
          EVAL1       = EVAL1*3.
          GO TO 4
   14     CONTINUE
C
C         LE VECTEUR PROPRE EST TROUVE
C
          IF ( ABS(IMPRE) .GE. 5 ) WRITE (IMPRIM,1000) IVECT,ITERAX
C
C         TRANSLATION DE LA VALEUR PROPRE
C
          DLAM(IVECT) = DLAM(IVECT)+ROP
          IF(IVECT .EQ. 2) GO TO 1
C
C     INITIALISER LE CALCUL DU SECOND VECTEUR PROPRE PAR UN VECT
C     ORTHOGONAL AU PREMIER
C
          DO 15 I=1,3
             IF(ABS(VPROP(I,1)) .LT. 1.D-04) GO TO 15
             IN = I
             GO TO 16
   15     CONTINUE
   16     CONTINUE
          X(IP(IN))     = -VPROP(IN,1)
          X(IN)         = VPROP(IP(IN),1)
          X(IP(IP(IN))) = 0.D0
C
    1 CONTINUE
C
C LE TROISIEME VECTEUR PROPRE EST LE PRODUIT VECTORIEL DES PRECEDENTS
C
      VPROP(1,3) = VPROP(2,1)*VPROP(3,2)-VPROP(3,1)*VPROP(2,2)
      VPROP(2,3) = VPROP(3,1)*VPROP(1,2)-VPROP(1,1)*VPROP(3,2)
      VPROP(3,3) = VPROP(1,1)*VPROP(2,2)-VPROP(2,1)*VPROP(1,2)
C
C NORMALISATION DU TROISIEME VECTEUR
C
      NORM = 0.D0
      DO 17 I=1,3
   17    NORM = NORM + VPROP(I,3) * VPROP(I,3)
      NORM = SQRT(NORM)
      DO 18 I=1,3
         DLAM(I)    = DLAM(I) * DNORM
   18    VPROP(I,3) = VPROP(I,3) / NORM
      END
