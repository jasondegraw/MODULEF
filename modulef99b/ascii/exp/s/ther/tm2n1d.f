         SUBROUTINE TM2N1D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                     NDSDE,X,Y,SUR,LSUR,ltrav,AE,lvect,xar,yar,
     +                     delta,indice)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE THERMIQUE
C   ---   PLEINE OU DIAGONALE
C         INTERPOLATION LAGRANGE DEGRE 1 SUR LE TRIANGLE DROIT
C   PARAMETRES D''ENTREE :
C   --------------------
C   NOCAL  : 1 POUR LE PREMIER PASSAGE,INITIALISATIONS A FAIRE, 2 SINON
C   NOTELM : 1 ISOTROPE MATRICE DE MASSE PLEINE     ( + 20 )
C            2 ISOTROPE MATRICE DE MASSE DIAGONALE  ( + 20 )
C            < 0  ANISOTROPE                        ( - 20 )
C   NMMAST : NOMBRE DE MOTS DE LA MATRICE DE MASSE
C   NTYTA  : TYPE DE LA MATRICE
C   NINDI  : NOMBRE DE SES INDICES
C   NSTOC  : > 0 MATRICE SYMETRIQUE
C            = 0         DIAGONALE
C            < 0         NON SYMETRIQUE
C   NDSDE  : NUMERO DE SOUS-DOMAINE DE L''ELEMENT
C   X,Y    : COORDONNEES DES POINTS DE  L''ELEMENT
C   SUR    : TABLEAU CONTENANT LES DONNEES SURFACIQUES
C   LSUR   : LONGUEUR DE SUR ( EN MOTS ) , SUR(1) = CAPACITE CALORIFIQUE
C   PARAMETRE RESULTAT :
C   -------------------
C   AE    : SI NOTELM = 1
C          MATRICE DE MASSE STOCKEE DE FACON SYMETRIQUE DE HAUT EN BAS
C          ET DE GAUCHE A DROITE : 6 COEFFICIENTS
C           SI NOTELM = 2
C          MATRICE DE MASSE DIAGONALE  3 COEFFICIENTS DIAGONAUX
C           SI NOTELM < 0  CAS ANISOTROPE ( SANS INCIDENCE ICI )
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : DANIELE LEROY  PL GEORGE  A PERRONNET . INRIA .
c                modifie 1999 M. Vidrascu
C  ....................................................................
      DIMENSION AE(lvect,*),X(LVECT,3),Y(LVECT,3),SUR(lvect),NOTELM(*),
     *          XAR(LVECT,4),YAR(LVECT,4),IP(3),DELTA(LVECT),INDICE(4,4)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,NWW(1020)
      COMMON/PAQUET/IPAQUE
      DATA IP /2,3,1/
C
      IPAQUE  = 1
      
      IF ( NOTELM(1) .EQ. 2 .OR. NOTELM(1) .EQ. 22 ) then
          NMMAST = 3*lvect
          NSTOC  = 0
      else
          NMMAST = 6*LVECT
          NSTOC  = 1
      endif
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA  = 2
         NINDI  = 2
         LSUR   = 1
         ltrav  = 9*lvect
         RETURN
      END IF
      IF ( INDICS .LE. 0 ) THEN
         DO 1 I  = 1,3
         DO 1 LV = 1,LVECT
            XAR(LV,I) = X(LV,IP(I)) - X(LV,I)
            YAR(LV,I) = Y(LV,IP(I)) - Y(LV,I)
  1      CONTINUE
         DO 2 LV = 1,LVECT
            DELTA(LV) = XAR(LV,3)*YAR(LV,1) - XAR(LV,1)*YAR(LV,3)
  2      CONTINUE
         INDICS = 1
      END IF
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         DO 21 LV = 1,LVECT
            XAR(LV,4)     = ( X(LV,1) + X(LV,2) + X(LV,3) ) / 3.
            YAR(LV,4)     = ( Y(LV,1) + Y(LV,2) + Y(LV,3) ) / 3.
  21     CONTINUE
         LONG = 1
         N    = 0
         CALL SPUVTH('CAPA',NDSDE,Xar(1,4),yar(1,4),N,LONG,lvect,SUR)
      END IF
      IF (NOTELM(1) .EQ. 1 .OR. NOTELM(1) .EQ. 21 ) then

C        --   MATRICE DE MASSE PLEINE NOTELM = 1

        DO 3 LV = 1,LVECT
         AE(LV,1) = SUR(LV) * DELTA(LV) /12.
         AE(LV,2) = SUR(LV) * DELTA(LV) /24.
         AE(LV,3) = SUR(LV) * DELTA(LV) /12.
         AE(LV,4) = SUR(LV) * DELTA(LV) /24.
         AE(LV,5) = SUR(LV) * DELTA(LV) /24.
         AE(LV,6) = SUR(LV) * DELTA(LV) /12.
 3      continue
      else

C       --   MATRICE DE MASSE DIAGONALE NOTELM = 2

        DO 4 N=1,3
        do 4 lv =1 ,lvect
          AE(lv,N) = sur(lv) * delta(lv) /6
 4      CONTINUE

      endif
      INDICE(1,1) = LVECT
      IF ( NOTELM(1) .EQ. 2 .OR. NOTELM(1) .EQ. 22 ) then
          INDICE(1,2) = 3
      ELSE
          INDICE(1,2) = 6
      ENDIF
      INDICE(1,4) = 2
      END
