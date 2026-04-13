      SUBROUTINE ESDKTP(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     +                  X,Y,SURFAF,LSURFA,NDSM,BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT   : CALCUL DES SECONDS MEMBRES DE L ELEMENT DE PLAQUE
C ---     TRIA-DKTP (J.L. BATOZ).
C PARAMETRES D'ENTREE  :
C -------------------
C  NOCAL   : NO D'APPEL DU SP  1: INITIALISATION DES CARACTERISTIQUES
C                                 DE LA MATRICE DE RIGIDITE
C                              2: CALCUL DE CETTE MATRICE
C  NMMAST  : NBRE DE MOTS DE LA MATRICE
C  NSTOC   : CODE DE STOCKAGE (ICI 1=SYMMETRIQUE)
C  NTYTA   : TYPE DE LA MATRICE (5  :REELLE DOUBLE PRECISION)
C  NINDI   : NBRE D'INDICES (1)
C  SURFAF  : VALEURS DES CHARGES AUX 3 SOMMETS DE L'ELEMENTS
C  LSURFF  : NBRE DE MOTS DU TABLEAU SURFAF
C  X       : ABSCISSE DES SOMMETS DE L'ELEMENT
C  Y       : ORDONNEE DES SOMMETS DE L'ELEMENT
C  NDSM    : NBRE DE SECONDS MEMBRES (= NBRE DE CAS DE CHARGE)
C PARAMETRE DE SORTIE  :
C -------------------
C  BE     : BE(NDSM,9) LES NDSM SECONDS MEMBRES ELEMENTAIRES.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGAMMEUR  : A. HASSIM INRIA JUILLET 83
C ....................................................................
      DOUBLE PRECISION SURFAF,BE,X23,X31,X12,Y23,Y31,Y12,DELTA,D
      DIMENSION X(3),Y(3),BE(NDSM,9),SURFAF(*)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X23,X31,X12,Y23,Y31,Y12,DELTA,
     +              NWW(1006)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 9*NBREMO * NDSM
      NSTOC  = -1
      IF(NOCAL-1) 1 , 1 , 2
    1 NINDI  = 2
      LSURFA = 3*NBREMO * NDSM
      RETURN
    2 IF(INDS) 3 , 3 , 4
    3 X23    = X(2) - X(3)
      Y23    = Y(2) - Y(3)
      X31    = X(3) - X(1)
      Y31    = Y(3) - Y(1)
      X12    = X(1) - X(2)
      Y12    = Y(1) - Y(2)
      DELTA  = X31 * Y12 - X12 * Y31
      INDS   = 2
    4 CONTINUE
C  BOUCLE SUR LES NDSM DECONDS MEMBRES
      CALL AZEROD(NDSM,9,1,BE)
      D       = DELTA/6.D0
      DO 6 I  = 1 , NDSM
      J1      = I
      J2      = NDSM + I
      J3      = 2 * NDSM + I
      BE(I,1) = SURFAF(J1) * D
      BE(I,4) = SURFAF(J2) * D
      BE(I,7) = SURFAF(J3) * D
    6 CONTINUE
      END
