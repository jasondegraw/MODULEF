      SUBROUTINE EMARGA(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SURFAC,LSURFA,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE DE L ELEMENT
C  ---      DE COQUE TRIA_ARGA (ARGYRIS-GANEV)
C  PARAMETRES D'ENTREE  :
C  -------------------
C  NOCAL   : NO D'APPEL DU SP  1: INITIALISATION DES CARACTERISTIQUES
C                                 DE LA MATRICE DE RIGIDITE
C                              2: CALCUL DE CETTE MATRICE
C  NMMAST  : NBRE DE MOTS DE LA MATRICE
C  NSTOC   : CODE DE STOCKAGE (ICI 1=SYMMETRIQUE)
C  NTYTA   : TYPE DE LA MATRICE (5  :REELLE DOUBLE PRECISION)
C  NINDI   : NBRE D'INDICES (1)
C  SURFAC  : SURFAC(1) = DENSITE VOLUMIQUE
C            SURFAC(2) = EPAISSEUR
C  LSURFA  : NBRE DE MOTS DU TABLEAU SURFAC
C  X ,Y    : ABSCISSE DES SOMMETS DE L'ELEMENT
C  PARAMETRE DE SORTIE  :
C  --------------------
C  AE     : MATRICE DE MASSE STOCKEE DE FACON SYMETRIQUE DE HAUT EN
C           BAS ET DE LA GAUCHE VERS LA DROITE.
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A. HASSIM  INRIA  FEVRIER 84
C ...................................................................
      DOUBLE PRECISION SURFAC(2),X21,X31,Y21,Y31,DELTA,BG,AE(1326),
     +      CB(3),POIDS,TDA,TDG,ARGLAM(21),GANLAM(15),
     +      ARGMAS(21,21),GANMAS(15,15),AEA(231),AEG(120),AUXA(21,21),
     +      AUXG(15,15)
      DIMENSION X(3),Y(3),NPERMU(51)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X21,X31,Y21,Y31,DELTA,
     +              BG(2,3),TDA(21,21),NWW(116)
      COMMON/GEOMGA/IFIL1(7560),TDG(15,15),INDEP
      DATA NPERMU/1,2,3, 13,14,15, 25,26,27, 37,38, 42,43, 47,48,
     +            4,5,6, 16,17,18, 28,29,30, 39,40, 44,45, 49,50,
     + 7,8,9,10,11,12, 19,20,21,22,23,24, 31,32,33,34,35,36, 41,46,51/
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 1326 
      NSTOC  = 1
      IF(NOCAL-1)1,1,2
    1 NINDI  = 1
      LSURFA = 2*NBREMO
      RETURN
    2 IF(INDS)3,3,4
    3 X21 = X(2) - X(1)
      X31 = X(3) - X(1)
      Y21 = Y(2) - Y(1)
      Y31 = Y(3) - Y(1)
      DELTA = X21*Y31-X31*Y21
C  CALCUL DE TRANSPOSEE DE [D]*[A] ARGYRIS-BERNADOU (CF. 3.1.22)
C    '     '     '       ' [D]*[A] GANEV.
C    '     '     '       ' [BG]                     (CF. 3.1.22)
      CALL CADAGA(X,Y,2,TDG)
    4 CONTINUE
C
C  BOUCLE SUR LES POINTS D INTEGRATION NUMERIQUES
C  (SCHEMA A 12 POINTS UTILISE POUR RIGIDITE (POLYNOMES DEGRES 6))
C
      CALL AZEROD(21,21,1,ARGMAS)
      CALL AZEROD(15,15,1,GANMAS)
      DO 9 I = 1,12
C  ON RECUPERE LES 3 COOR. BARYC. CB(3) ET LE POIDS DU NOEUD I
          CALL INTE12(CB,POIDS,I)
          POIDS = .5D0*POIDS*DABS(DELTA)*SURFAC(1)*SURFAC(2)
C  CALCUL DU VECTEUR [ALAMBD] (CF. FG.1.5.2 BERNADOU)
          CALL CADLAM(CB,ARGLAM,GANLAM,6)
C  CALCUL DU NOYAU DE LA MATRICE ELEMENTAIRE (ARGYRIS)
          DO 6 K = 1,21
            DO 5 L    = 1,21
            ARGMAS(K,L) = ARGMAS(K,L) + POIDS * ARGLAM(K) * ARGLAM(L)
    5       CONTINUE
    6     CONTINUE
C  CALCUL DU NOYAU DE LA MATRICE ELEMENTAIRE (GANEV)
          DO 8 K = 1,15
            DO 7 L    = 1,15
            GANMAS(K,L) = GANMAS(K,L) + POIDS * GANLAM(K) * GANLAM(L)
    7       CONTINUE
    8     CONTINUE
    9 CONTINUE
C  CALCUL DE LA MATRICE DE MASSE ELEMENTAIRE (ARGYRIS ET GANEV)
      CALL TABAYD(21,21,TDA,ARGMAS,AEA,AUXA,1)
      CALL TABAYD(15,15,TDG,GANMAS,AEG,AUXG,1)
C  RANGEMENT PAR INC. VARIATIONNELLES ==> RANGEMENT PAR NOEUD ( D.L.)
      CALL AZEROD(1326,1,1,AE)
      DO 11 I = 1,15
        I1    = NPERMU(I)
        I2    = NPERMU(I+15)
          DO 10 J = I,15
             J1      = NPERMU(J)
             J2      = NPERMU(J+15)
             INCV1   = ( J  * (J -1) ) / 2 + I
C  BLOC 1 ( I1 ET J1 )
             K1      = ( J1 * (J1-1) ) / 2 + I1
             AE(K1)  = AEG(INCV1)
C  BLOC 2 ( I2 ET J2 )
             K1      = ( J2 * (J2-1) ) / 2 + I2
             AE(K1)  = AEG(INCV1)
   10     CONTINUE
   11 CONTINUE
      DO 13 I = 1,21
        I3    = NPERMU(I+30)
          DO 12 J = I,21
             J3      = NPERMU(J+30)
             INCV1   = ( J  * (J -1) ) / 2 + I
C  BLOC 3 ( I3 ET J3 )
             K1      = ( J3 * (J3-1) ) / 2 + I3
             AE(K1)  = AEA(INCV1)
   12     CONTINUE
   13 CONTINUE
C
      END
