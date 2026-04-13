      SUBROUTINE TM2Q2D(M,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SUR,LSUR,LCPT,NFPOBA,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE MASSE
C    ---    INTERPOLATION LAGRANGE Q2
C    PARAMETRES D''ENTREE :
C    -------------------
C    NFPOBA : FICHIER POBA
C    PARAMETRE RESULTAT :
C    -------------------
C    AE     : MATRICE DE MASSE STOCKEE DE FACON SYMETRIQUE DE HAUT EN
C             BAS ET DE GAUCHE A DROITE : 45 COEFFICIENTS
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :     B CARDOT  .INRIA.
C  ....................................................................
      DIMENSION M(*),X(*),Y(*),SUR(*),AE(*),NOTELM(*)
      DATA IA2Q2D/0/
C
      NO2Q2D = ICHAR4('2T30')
      NSTOC    = 1
      NMMAST   = 45
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA    = 2
         NINDI    = 1
         LSUR     = 1
         CALL FINDEL(M,2,NO2Q2D,IA2Q2D,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(NO2Q2D,IA2Q2D)
      IF ( IA2Q2D .LE. 0 ) CALL FINDEL(M,2,NO2Q2D,IA2Q2D,NFPOBA)
C
      NBPOLY = M(IA2Q2D     )
      NPI    = M(IA2Q2D + 1 )
      IAPOID =  IA2Q2D + 2
      IAPOL  =  IAPOID + NPI
      IADP   =  IAPOL  + NPI*NBPOLY
C     -- LE S.P. DE CALCUL PROPREMENT DIT
      CALL AZEROR(1,1,45,AE)
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = X(9)
         YG = Y(9)
         LONG = 1
         N    = 0
         CALL SPUTTH('CAPA',NDSDE,XG,YG,N,LONG,SUR)
      END IF
      CALL TM2Q2Y(NBPOLY,NPI,M(IAPOID),M(IAPOL),M(IADP),X,Y,SUR,AE)
      END
