      SUBROUTINE TM2P1S(NOCAL,NMMAST,NTYTA,NINDI,
     &                  NSTOC,X,Y,SUR,LSUR,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P.  TM2P1S
C                    ------------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE THERMIQUE
C   ---   PLEINE OU DIAGONALE ( NOTEL)
C         INTERPOLATION LAGRANGE DEGRE 1 SUR LE SEGMENT
C   PARAMETRE D ENTREE :
C   -------------------
C   NOCAL  : 1 POUR LE PREMIER PASSAGE,INITIALISATIONS A FAIRE, 2 SINON
C   NOTEL  : 1 ISOTROPE MATRICE DE MASSE PLEINE
C            2 ISOTROPE MATRICE DE MASSE DIAGONALE
C            <0 ANISOTROPE
C   NMMAST : NOMBRE DE MOTS DE LA MATRICE DE MASSE
C   NTYTA  : TYPE DE LA MATRICE
C   NINDI  : NOMBRE DE CES INDICES
C   NSTOC  : >0 MATRICE SYMETRIQUE
C            =0         DIAGONALE
C            <0         NON SYMETRIQUE
C   X,Y    : COORDONNEES DES POINTS DE  L ELEMENT
C   SUR    : TABLEAU CONTENANT LES DONNEES SURFACIQUES
C   LSUR: LONGUEUR DE SUR
C   PARAMETRE RESULTAT :
C   -------------------
C   AE    : SI NOTEL = 1
C          MATRICE DE MASSE STOCKEE DE FACON SYMETRIQUE DE HAUT EN BAS
C          ET DE GAUCHE A DROITE : 6 COEFFICIENTS
C           SI NOTEL = 2
C          MATRICE DE MASSE DIAGONALE  3 COEFFICIENTS DIAGONAUX
C           SI NOTEL < 0  CAS ANISOTROPE ( SANS INCIDENCE ICI )
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : FAVIE J.M. BERNARD D. (LEPT-ENSAM 1991)
C  ................................................................
C
      DIMENSION AE(2,2),X(*),Y(*),SUR(*)
C
      COMMON/THELA0/IN1,IN2,INDICA,IN4,S21,NWW(1019)
C
      NMMAST = 4
      NSTOC  = -1
      IF (NOCAL - 1) 1,1,2
1     CONTINUE
      NTYTA = 2
      NINDI = 2
      LSUR= 3
      RETURN
2     IF (INDICA) 3,3,4
3     S21=SQRT((X(2)-X(1))*(X(2)-X(1))+(Y(2)-Y(1))*(Y(2)-Y(1)))
      INDICA = 1
4     CONTINUE
C     CALCUL DE LA MATRICE DE MASSE
C
      SRAP=S21*SUR(1)/2.
      AE(1,1)=2./3.
      AE(1,2)=1./3.
      AE(2,1)=1./3.
      AE(2,2)=2./3.
C     COEFFS POUR LE DECENTRAGE
      C1=SUR(2)/2.
      C2=SUR(3)/12.
      AE(1,1)=AE(1,1)-C1-C2
      AE(1,2)=AE(1,2)-C1+C2
      AE(2,1)=AE(2,1)+C1+C2
      AE(2,2)=AE(2,2)+C1-C2
C
      DO 40 I=1,2
        DO 40 J=1,2
   40   AE(I,J)=AE(I,J)*SRAP
      END
