      SUBROUTINE EMDKTP(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SURFAC,
     +                  LSURFA,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE DE L ELEMENT DE
C  ---     PLAQUE  TRIA-DKTP (DISCRETE KIRCHHOFF THEORY)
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
C  X , Y   : ABSCISSE ET ORDONNEE DES SOMMETS DE L'ELEMENT
C PARAMETRE DE SORTIE  :
C -------------------
C  AE     : MATRICE DE MASSE STOCKE DE FACON SYMETRIQUE DE HAUT EN BAS
C           ET DE LA GAUCHE VERS LA DROITE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGAMMEUR  : A. HASSIM INRIA JUILLET 83 (IDEM EMHERR J.VAZEILLES)
C ....................................................................
      DOUBLE PRECISION SURFAC(2),AE(45),X23,X31,X12,Y23,Y31,Y12,DELTA,
     +                 D,DS,HT,RNU,P(2,2,3),H(3,3),A(3,3),D1,D2,D3,D4,
     +                 D5,DD,AA,BB,AL,BE,R1,AAL,BBE,DK,ROH,R(9,9)
      DIMENSION X(3),Y(3),Q(45)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X23,X31,X12,Y23,Y31,Y12,DELTA,
     +              NWW(1006)
      DATA Q/0.960317E-01,0.103175E-01,0.153770E-02,0.103175E-01,
     + 0.942460E-03,0.153770E-02,0.353175E-01,0.674603E-02,0.376984E-02,
     + 0.960317E-01,0.376984E-02,0.644841E-03,0.545635E-03,0.103175E-01,
     + 0.153770E-02,0.674603E-02,0.124008E-02,0.644841E-03,0.103175E-01,
     + 0.942460E-03,0.153770E-02,0.353175E-01,0.376984E-02,0.674603E-02,
     + 0.353175E-01,0.674603E-02,0.376984E-02,0.960317E-01,0.674603E-02,
     + 0.644841E-03,
     + 0.124008E-02,0.376984E-02,0.644841E-03,0.545635E-03,0.103175E-01,
     + 0.153770E-02,0.376984E-02,0.545635E-03,0.644841E-03,0.674603E-02,
     + 0.124008E-02,0.644841E-03,0.103175E-01,0.942460E-03,0.153770E-02/
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 45*NBREMO
      NSTOC  = 1
      IF(NOCAL .LE. 1) THEN
        NINDI  = 1
        LSURFA = 2*NBREMO
        RETURN
      END IF
      IF(INDS .EQ. 0) THEN
        X23    = X(2) - X(3)
        Y23    = Y(2) - Y(3)
        X31    = X(3) - X(1)
        Y31    = Y(3) - Y(1)
        X12    = X(1) - X(2)
        Y12    = Y(1) - Y(2)
        DELTA  = X31 * Y12 - X12 * Y31
        INDS   = 2
      END IF
      CALL AZEROD(1,9,9,R)
      R(1,1) = 1
      R(4,4) = 1
      R(7,7) = 1
      R(2,2) =-Y12
      R(2,3) = X12
      R(3,2) = Y31
      R(3,3) = -X31
      R(5,5) =-Y23
      R(5,6) = X23
      R(6,5) = Y12
      R(6,6) =-X12
      R(8,8) =-Y31
      R(8,9) = X31
      R(9,8) = Y23
      R(9,9) =-X23
      ROH = SURFAC(1)*SURFAC(2)*DABS(DELTA)
      N = 0
      DO 4 I = 1 , 9
      DO 4 J = 1 , I
        N = N + 1
        AE(N) = 0.
        DO 3 K = 1 , 9
        DO 3 L = 1 , 9
          IF(K .LT. L) THEN
            KK = (L-1)*L/2 + K
          ELSE
            KK = (K-1)*K/2 + L
          END IF
          AE(N) = AE(N) + R(K,I) * Q(KK) * R(L,J)
    3   CONTINUE
        AE(N) = AE(N) * ROH
    4 CONTINUE
      END
