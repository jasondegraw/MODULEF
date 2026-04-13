      SUBROUTINE  VPM2DR(AS,VP1,VP2,XV1,YV1,IRES)
      REAL AS(4),VP1,VP2,XV1,YV1
      INTEGER IRES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C               SOUS-PROGRAMME VPM2DR
C               ---------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES VALEURS ET VECTEURS PROPRES D-UNE MATRICE 2X2
C ----- SYMETRIQUE EN SIMPLE PRECISION
C
C PARAMETRES D'ENTREE :
C ---------------------
C AS        : LES COEFFICIENTS DE LA MATRICE RANGES DANS L'ORDRE
C                        ( AS(1)     AS(2) )
C                        ( AS(4)     AS(3) )
C
C PARAMETRES DE SORTIE :
C ----------------------
C VP1,VP2   : LES VALEURS PROPRES
C XV1,YV1   : COMPOSANTES DU VECTEUR PROPRE ASSOCIE A LA PLUS GRANDE
C             VALEUR PROPRE EN MODULE
C  IRES     : 0 SI CALCULS OK
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MARINA VIDRASCU     INRIA     MAI 1979
C ....................................................................
      DOUBLE PRECISION  A(4),AA,DELTA,XNORM
      INTEGER I,IMPRIM
      INTEGER IINFO
      EXTERNAL IINFO

  100 FORMAT(/' %% ERREUR VPM2DR : VALEUR PROPRE COMPLEXE ',
     +        ' DELTA : ',G15.7)
C      
      IRES=0
      IMPRIM=IINFO('I')
      XNORM = 0.D0
      DO 1 I=1,4
        XNORM = MAX(XNORM,DBLE(ABS(AS(I))))
    1 CONTINUE
      IF (XNORM .LT. 1.D-7) THEN
C  COEFFICIENTS DE LA MATRICE AS NULS.
        VP1    = 0.
        VP2    = 0.
        XV1    = 1.
        YV1    = 0.
        RETURN
      ENDIF
      DO 2 I=1,4
        A(I) = AS(I)/XNORM
    2 CONTINUE
      AA=-(DBLE(A(1))+DBLE(A(3)))
      DELTA=AA**2 - 4.D0*(A(1)*A(3)-A(2)*A(2))
      IF(DELTA.GE.0.D0) GO TO 3
      WRITE (IMPRIM,100) DELTA
      IRES=1
      DELTA=0.D0
C
    3 IF (ABS(AA) .LT. 1.D-7) GOTO 5
      IF(AA)4,5,6
C
    4 VP1=(-AA+SQRT(DELTA))/2.D0
      GO TO 7
C
    5 VP1=SQRT(DELTA)/2.D0
      VP2=-SQRT(DELTA)/2.D0
      GO TO 8
C
    6 VP1=(-AA-SQRT(DELTA))/2.D0
    7 VP2=(-A(2)*A(2)+A(1)*A(3))/VP1
C
C   LES VECTEURS PROPRES
C
    8 AA=A(1)-VP1
      VP1 = VP1 * XNORM
      VP2 = VP2 * XNORM
      IF(ABS(AA)+ABS(A(2)) .LT. 1.E-7) GO TO 10
      IF(ABS(AA)-ABS(A(2))) 9,10,12
C
    9 XV1=1.
      YV1=-AA/A(2)
      RETURN
   10 IF (ABS(VP2) .GT. ABS(VP1)) GO TO 11
      XV1=1.
      YV1=0.
      RETURN
   11 XV1=0.
      YV1=1.
      RETURN
C
   12 XV1=-A(2)/AA
      YV1=1.
      END
