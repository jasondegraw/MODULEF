      SUBROUTINE TR2P2S(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     &                  X,Y,SUR,LSUR,POIN,LPOIN,NOREF,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                          S.P. TR2P2S
C                          -----------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE RAIDEUR
C   ---    INTERPOLATION LAGRANGE DEGRE 2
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
      DIMENSION AE(3,3),X(*),Y(*),NOREF(*),SUR(*),POIN(*),C(18)
      DIMENSION BE(3,3)
      COMMON/THELA0/IN1,IN2,INDICA,IN4,S21,NWW(1019)
      COMMON/AZITA/IEAZIT

      IEAZIT =1
C
      NSTOC   = -1
      NMMAST  = 9
      IF(NOCAL-1) 1,1,23
    1 NTYTA   = 2
      NINDI   = 2
      LSUR= 6
      LPOIN   = 1
      RETURN
   23 CONTINUE
      IF (INDICA) 24,24,25
   24 S21 = SQRT((X(2)-X(1))**2+(Y(2)-Y(1))**2)
      INDICA=1
   25 CONTINUE
      SRAP = SUR(1)/S21
C     COEFFS MATRICE DE CONDUCTION
      AE(1,1)=7.
      AE(1,2)=1.
      AE(1,3)=-8
      AE(2,2)=7.
      AE(2,3)=-8.
      AE(3,3)=16.
      DO 30 I=1,2
        DO 30 J=I,3
   30   AE(J,I)=AE(I,J)
      DO 31 I=1,3
        DO 31 J=1,3
   31   AE(I,J)=AE(I,J)/3.
C     COEFFS DECENTRAGE CONDUCTION
      C1=7.*SUR(5)
      C2=28.*SUR(6)
      BE(1,1)=C1
      BE(1,2)=C1
      BE(1,3)=-2.*C1
      DO 32 J=1,3
   32 BE(2,J)=BE(1,J)
      BE(3,1)=-C2
      BE(3,2)=-C2
      BE(3,3)=2.*C2
      DO 33 I=1,3
        DO 33 J=1,3
   33   AE(I,J)=(AE(I,J)+BE(I,J)/10.)*SRAP
C     COEFFS CONVECTION
      SRAP=SUR(2)/6.
      C1=4.*SUR(4)
      C2=21./20.*SUR(5)
      C3=21./5.*SUR(6)
      BE(1,1)=SUR(3)+C2
      BE(1,2)=SUR(3)-C2
      BE(1,3)=-2.*SUR(3)
      DO 34 J=1,3
   34 BE(2,J)=BE(1,J)
      BE(3,1)=-C1-C3
      BE(3,2)=-C1+C3
      BE(3,3)=2.*C1
C COEFFS CONVECTION CENTREE
      BE(1,1)=BE(1,1)-3.
      BE(1,2)=BE(1,2)-1.
      BE(1,3)=BE(1,3)+4.
      BE(2,1)=BE(2,1)+1.
      BE(2,2)=BE(2,2)+3
      BE(2,3)=BE(2,3)-4
      BE(3,1)=BE(3,1)-4
      BE(3,2)=BE(3,2)+4
      DO 36 I=1,3
        DO 36 J=1,3
   36   AE(I,J)=AE(I,J)+BE(I,J)*SRAP
C CC
C
C    ----- SOMMATION AVEC LES CONTRIBUTIONS DES BORDS  -----
C
C
      IF( NOREF(1) ) 9,9,8
    8 AE(1,1) = AE(1,1) - POIN(1)
    9 IF( NOREF(2) ) 11,11,10
   10 AE(2,2) = AE(2,2) + POIN(2)
   11 CONTINUE
      END
 
