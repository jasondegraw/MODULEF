      SUBROUTINE  VPM2DD(AS,VP1,VP2,XV1,YV1,IRES)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C               SOUS-PROGRAMME VPM2DD
C               ---------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES VALEURS ET VECTEURS PROPRES D-UNE MATRICE 2X2
C ----- SYMETRIQUE EN DOUBLE PRECISION
C PARAMETRES D'ENTREE :
C ---------------------
C AS        : LES COEFFICIENTS DE LA MATRICE RANGES DANS L'ORDRE
C                        ( AS(1)     AS(2) )
C                        ( AS(4)     AS(3) )
C PARAMETRES DE SORTIE :
C ----------------------
C VP1,VP2   : LES VALEURS PROPRES
C XV1,YV1   : COMPOSANTES DU VECTEUR PROPRE ASSOCIE A LA PLUS GRANDE
C             VALEUR PROPRE EN MODULE
C IRES      : 0 SI OK  #0 SI VALEUR PROPRE COMPLEXE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MARINA VIDRASCU     INRIA     MAI 1979
C ....................................................................
      DOUBLE PRECISION AS,A,VP1,VP2,XV1,YV1,DELTA,AA,DNORM
      DIMENSION A(4),AS(4)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(/' %% ERREUR VPM2DD : VALEUR PROPRE COMPLEXE ',
     +        ' DELTA : ',G15.7)
C         
      IRES=0
      DNORM  = 0.D+00
      DO 1 I = 1 , 4
      DNORM  = DMAX1(DNORM,DABS(AS(I)))
    1 CONTINUE
      IF (DNORM .LT. 1.D-12) THEN
C  COEFFICIENTS DE LA MATRICE AS NULS.
        VP1    = 0.D0
        VP2    = 0.D0
        XV1    = 1.D0
        YV1    = 0.D0
        RETURN
      END IF
      DO 2 I=1 , 4
        A(I) = AS(I) / DNORM
    2 CONTINUE
      AA    = -(A(1) + A(3))
      DELTA = AA*AA - 4*(A(1)*A(3) - A(2)*A(4))
      IF (DELTA .LT. 0)THEN
        WRITE (IMPRIM,100) DELTA
        IRES=1
      ENDIF
C
      IF (DABS(AA) .LT. 1.D-12) GO TO 5
      IF (AA) 4,5,6
C
    4 VP1 = (-AA + DSQRT(DELTA))/2.D0
      GO TO 7
C
    5 VP1 = DSQRT(DELTA)/2.D0
      VP2 = -DSQRT(DELTA)/2.D0
      GO TO 8
C
    6 VP1 = (-AA - DSQRT(DELTA))/2.D0
    7 VP2 = (-A(2)*A(4) + A(1)*A(3))/VP1
C
C   LES VECTEURS PROPRES
C
    8 AA = A(1) - VP1
      VP1 = VP1 * DNORM
      VP2 = VP2 * DNORM
      IF(DABS( DABS(AA)+DABS(A(2)) )  .LT. 1.D-12) GO TO 10
      IF(DABS(AA)-DABS(A(2))) 9,10,12
C
    9 XV1 = 1.D0
      YV1 = -AA / A(2)
      RETURN
   10 IF (DABS(VP2) .GT. DABS(VP1)) GO TO 11
      XV1 = 1.D0
      YV1 = 0.D0
      RETURN
   11 XV1 = 0.D0
      YV1 = 1.D0
      RETURN
C
   12 XV1 = -A(2) / AA
      YV1 = 1.D0
      END
