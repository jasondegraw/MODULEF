      SUBROUTINE TR2P1S(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     &                SUR,LSUR,POIN,LPOIN,NOREF,AE)
C
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                          S.P. TR2P1S
C                          -----------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE RAIDEUR
C   ---    INTERPOLATION LAGRANGE DEGRE 1
C   PARAMETRE D ENTREE :
C   -------------------
C   NDIM   : DIMENSION DE L ESPACE
C   NOCAL  : 1 POUR LE PREMIER PASSAGE, 2 POUR LE DEUXIEME APPEL
C   NOTEL  : >0 ISOTROPE
C            <0 ANISOTROPE
C   NMMAST : NOMBRE DE MOTS DE LA MATRICE DE RAIDEUR
C   NTYTA  : TYPE DE LA MATRICE
C   NINDI  : NOMBRE DE CES INDICES
C   NSTOC  : >0 MATRICE SYMETRIQUE
C            <0         NON SYMETRIQUE
C   X,Y    : COORDONNEES DES POINTS DE  L ELEMENT
C   SUR,POIN : TABLEAUX CONTENANT LES DONNEES
C   LSUR,LPOIN : LONGUEUR DE SUR ET POIN RESPECTIVEMENT
C   CAS NDIM = 2   TABLEAUX SUR : MATRICE DE CONDUCTIVITE
C                          ARET : COEFFICIENT D ECHANGE
C   NOREF  : TABLEAUX DES NUMEROS DE REFERENCES DES ARETES
C   PARAMETRE RESULTAT :
C   ------------------
C   AE     : MATRICE DE RAIDEUR STOCKEE DE FACON SYMETRIQUE DE HAUT EN
C            BAS ET DE GAUCHE A DROITE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : FAVIE J.M. BERNARD D. (LEPT-ENSAM 1991)
C  ................................................................
C
      DIMENSION AE(2,2),X(*),Y(*),NOREF(*),SUR(*),POIN(*)
      COMMON/THELA0/IN1,IN2,INDICA,IN4,S21,NWW(1019)
      COMMON/AZITA/IEAZIT
      IEAZIT = 1
      NSTOC   = -1
      NMMAST  = 4
      IF (NOCAL - 1) 1,1,2
1     NTYTA   = 2
      NINDI   = 2
      LSUR= 4
      LPOIN   = 1
      RETURN
2     CONTINUE
C
      IF (INDICA) 4,4,5
4     S21=SQRT((X(2)-X(1))*(X(2)-X(1))+(Y(2)-Y(1))*(Y(2)-Y(1)))
      INDICA = 1
5     CONTINUE
C
C     CALCUL DE AE
C
      AE(1,1) = SUR(1)/S21
      AE(1,2) = -AE(1,1)
      AE(2,1) = AE(1,2)
      AE(2,2) = AE(1,1)
C     CALCUL COEFFS POUR LA CONVECTION
      AE(1,1) = AE(1,1) - SUR(2)/2.
      AE(1,2) = AE(1,2) + SUR(2)/2.
      AE(2,1) = AE(2,1) - SUR(2)/2.
      AE(2,2) = AE(2,2) + SUR(2)/2.
C     CALCUL DES COEFFICIENTS POUR LE SCHEMA DECENTRE
      FACCOM = SUR(3)*SUR(2)
      AE(1,1) = AE(1,1) + FACCOM
      AE(1,2) = AE(1,2) - FACCOM
      AE(2,1) = AE(2,1) - FACCOM
      AE(2,2) = AE(2,2) + FACCOM
C
C     SOMMATION AVEC LES CONTRIBUTIONS DES BORDS
C
      IF (NOREF(1))  9,9,8
8     AE(1,1) = AE(1,1) - POIN(1)
9     IF (NOREF(2))  11,11,10
10    AE(2,2) = AE(2,2) + POIN(2)
11    CONTINUE
      END
