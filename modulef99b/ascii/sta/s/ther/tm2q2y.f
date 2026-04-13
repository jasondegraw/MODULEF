         SUBROUTINE TM2Q2Y(NBPOL,NPI,POIDS,POL,DP,X,Y,SUR,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. TM2Q2Y
C                    -----------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE MASSE
C    ---    ELEMENT : Q2  LAGRANGE
C    PARAMETRE D ENTREE :
C    -------------------
C    NBPOL  : NOMBRE DE POLYNOME DE BASE
C    NPI    : NOMBRE DE POINTS D INTEGRATION
C    POIDS  : LES POIDS DE LA FORMULE D INTEGRATION
C    POL    : VALEURS DES POLYNOMES AUX POINTS D I.N.
C    DP     : IDEM POUR LES DERIVES DES POLYNOMES
C    X,Y    : COORDONNEES DES POINTS DE L ELEMENT
C    SUR    : TABLEAU DE CONTENANT LA MASSE VOLUMIQUE DU QUADRANGLE
C    PARAMETRE RESULTAT :
C    -------------------
C    AE     : MATRICE DE MASSE STOCKEE DE FACON SYMETRIQUE DE HAUT EN
C             BAS ET DE GAUCHE A DROITE .
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :     B CARDOT  .INRIA.
C  ....................................................................
      DIMENSION SUR(*),AE(*),POIDS(*),POL(9,*),DP(2,9,*),X(*),Y(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,DELTA(9),F11(9),F12(9),F21(9),
     +              F22(9),NXX(975)
C
C    -----   CALCUL DE DELTA AUX NPI NOEUDS  -----
C
      IF ( INDICS ) 1,1,5
    1 CONTINUE
      CALL TRANS(X,Y,F11,F12,F21,F22,DELTA)
      INDICS = 1
    5 CONTINUE
C
C    -----   CALCUL DE AE(.)  -----
C
         DO 10 J=1,NBPOL
            IFIN = J
            DO 10  I=1,IFIN
               KK = J * ( J -1 ) / 2 + I
               DO 9 K=1,NPI
                  AE(KK) = AE(KK) + POL(I,K) * POL(J,K) * DELTA(K)
     +                   * SUR(1) * POIDS(K)
    9          CONTINUE
   10    CONTINUE
C
      END
