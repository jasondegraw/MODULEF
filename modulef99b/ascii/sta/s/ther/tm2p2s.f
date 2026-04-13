      SUBROUTINE TM2P2S(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     &                     X,Y,SUR,LSUR,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P.  TM2P2S
C                    ------------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE THERMIQUE
C   ---   PLEINE OU DIAGONALE ( NOTEL)
C         INTERPOLATION LAGRANGE DEGRE 2 SUR LE SEGMENT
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
      DIMENSION AE(3,3),X(*),Y(*),SUR(*)
      COMMON/THELA0/IN1,IN2,INDICA,IN4,S21,NWW(1019)
C
      NMMAST = 9
      NSTOC  = -1
      IF(NOCAL-1) 1,1,2
    1 CONTINUE
      NTYTA  = 2
      NINDI  = 2
      LSUR= 5
      RETURN
    2 IF(INDICA) 3,3,4
    3 S21 =SQRT((X(2)-X(1))*(X(2)-X(1))+(Y(2)-Y(1))*(Y(2)-Y(1)))
      INDICA = 1
    4 CONTINUE
C  -----   CALCUL DE LA MATRICE DE MASSE   -----
C     COEFFS NORMAUX
      SRAP=SUR(1)*S21/30.
      AE(1,1)=4.
      AE(1,2)=-1.
      AE(1,3)=2.
      AE(2,2)=4.
      AE(2,3)=2.
      AE(3,3)=16.
      DO 36 I=1,2
        DO 36 J=I+1,3
   36   AE(J,I)=AE(I,J)
C     COEFFS POUR LE DECENTRAGE EN ALFA
      C1=SUR(2)*5./4.
      C2=SUR(3)*5.
      AE(1,1)=AE(1,1)-C1
      AE(1,2)=AE(1,2)+C1
      AE(2,1)=AE(2,1)-C1
      AE(2,2)=AE(2,2)+C1
      AE(1,3)=AE(1,3)+C2
      AE(2,3)=AE(2,3)-C2
C     COEFFS POUR LE DECENTRAGE EN BETA
      C1=9.*SUR(4)/8
      C2=9.*SUR(5)/2.
      C3=3.*SUR(4)
      AE(1,1)=AE(1,1)-C1
      AE(1,2)=AE(1,2)-C1
      AE(1,3)=AE(1,3)-C3
      AE(2,1)=AE(2,1)-C1
      AE(2,2)=AE(2,2)-C1
      AE(2,3)=AE(2,3)-C3
      AE(3,1)=AE(3,1)+C2
      AE(3,2)=AE(3,2)+C2
      AE(3,3)=AE(3,3)+12.*SUR(5)
C
      DO 37 I=1,3
        DO 37 J=1,3
   37   AE(I,J)=AE(I,J)*SRAP
      END
