      SUBROUTINE TMHT10(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SUR,LSUR,AE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE
C   ---  POUR UN PROBLEME THERMIQUE . METHODE P1 NON CONFORME
C   PARAMETRE D'ENTREE : VOIR TM2P1D
C   ------------------
C   PARAMETRES RESULTAT :
C   -------------------
C   AE : TABLEAU DE SORTIE OU EST STOCKEE LA PARTIE
C        TRIANGULAIRE INFERIEURE DE LA MATRICE ELEMENTAIRE
C        DE MASSE DE HAUT EN BAS ET DE GAUCHE A DROITE
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : F. HERMELINE LAN189
C   ..........................................................
      DIMENSION AE(*),X(*),Y(*),SUR(*),NOTELM(*)
      COMMON/THELA0/IV,IS,IL,IP,X21,Y21,X31,Y31,X32,Y32,DELTA,
     +              D1,D2,D3,NW(1010)
C
      NMMAST = 3
      NSTOC  = 0
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA  = 2
         NINDI  = 1
         LSUR   = 1
         RETURN
      END IF
C     -- CALCUL DU JACOBIEN DELTA
      IF (IS .LE. 0 ) THEN
         X21 = X(2)-X(1)
         Y21 = Y(2)-Y(1)
         X32 = X(3)-X(2)
         Y32 = Y(3)-Y(2)
         X31 = X(3)-X(1)
         Y31 = Y(3)-Y(1)
         DELTA = X21*Y31-X31*Y21
         D1 = SQRT(X21*X21+Y21*Y21)
         D2 = SQRT(X32*X32+Y32*Y32)
         D3 = SQRT(X31*X31+Y31*Y31)
         IS = 1
      END IF
C     -- CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = ( X(1) + X(2) + X(3) ) / 3.
         YG = ( Y(1) + Y(2) + Y(3) ) / 3.
         LONG = 1
         N    = 0
         CALL SPUTTH('CAPA',NDSDE,XG,YG,N,LONG,SUR)
      END IF
      AE(1) = DELTA*SUR(1)/6.
      AE(2) = AE(1)
      AE(3) = AE(1)
      END
