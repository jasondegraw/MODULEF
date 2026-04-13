      SUBROUTINE EM3P1V(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VOL,LVOL,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. EM3P1V
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  CALCUL DE LA MATRICE ELEMENTAIRE VISCO-ELASTIQUE DE MASSE
C  ---      TETR3P1V (TETRAEDRE P1 DROIT COMPLEXE)
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   :  ( SANS EFFET ICI)
C   NMMAST  : NOMBRE DE MOTS DE LA MATRICE
C   NTYTA   : SON TYPE
C   NINDI   : NOMBRE DE SES INDICES
C   NSTOC   : SON MODE DE STOCKAGE ( 0 DIAGONALE , 1 SYMETRIQUE)
C   X,Y,Z   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   VOL     : TABLEAU DES DONNEES PHYSIQUES
C   LVOL    : LONGUEUR DE CE TABLEAU
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   AE      : MATRICE ELEMENTAIRE DE MASSE ( DIAGONALE )
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : NADIA LABED PARIS 6 1992
C ...................................................................
      DOUBLE PRECISION AE,VOL,V,DELTA
      DIMENSION AE(*),X(*),Y(*),Z(*),VOL(*),NOTEL(*)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,DELTA,NZX(1018)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST  = 24*NBREMO
      NSTOC   = 0
      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
      NTYTA   = 5
      NINDI   = 1
      LVOL    = NBREMO
      RETURN
    2 CONTINUE
C
C  CALCUL DU DETERMINANT
C
      IF (INDICV) 3,3,4
    3 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA)
C
      INDICV =1
    4 CONTINUE
C
C  MATRICE DE MASSE ELEMENTAIRE
C
      DO 5 I=1,24
      AE(I) =0.D0
    5 CONTINUE
C
      V  = VOL(1) * DELTA / .24D+02
      DO 6 I=1,12
      AE(2*I-1) = V 
      AE(2*I)   = - V
    6 CONTINUE
      END
