      SUBROUTINE TM2Q2C(M,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SUR,LSUR,LCPT,NFPOBA,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE MASSE
C    ---    INTERPOLATION LAGRANGE Q2' SUR UN QUADRANGLE ISOPARAMETRIQUE
C    PARAMETRES D''ENTREE :
C    --------------------
C    NFPOBA : FICHIER POBA
C    PARAMETRE RESULTAT :
C    -------------------
C    AE     : MATRICE DE MASSE STOCKEE DE FACON SYMETRIQUE DE HAUT EN
C             BAS ET DE GAUCHE A DROITE : 36 COEFFICIENTS
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :     PL GEORGE  .INRIA.
C  ....................................................................
      DIMENSION M(*),X(*),Y(*),SUR(*),AE(*) ,NOTELM(*)
      DATA IA2Q2C/0/
C
      NO2Q2C   = ICHAR4('2T25')
      NSTOC    = 1
      NMMAST   = 36
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA    = 2
         NINDI    = 1
         LSUR     = 1
         CALL FINDEL(M,2,NO2Q2C,IA2Q2C,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(NO2Q2C,IA2Q2C)
      IF ( IA2Q2C .LE. 0 ) CALL FINDEL(M,2,NO2Q2C,IA2Q2C,NFPOBA)
C
      NBPOLY = M(IA2Q2C     )
      NPI    = M(IA2Q2C + 1 )
      IAPOID =  IA2Q2C + 2
      IAPOL  =  IAPOID + NPI
      IADP   =  IAPOL  + NPI*NBPOLY
C     -- LE S.P. DE CALCUL PROPREMENT DIT
      CALL AZEROR(1,1,36,AE)
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = - ( X(1)+X(2)+X(3)+X(4) )  + 2. * ( X(5)+X(6)+X(7)+X(8) )
         YG = - ( Y(1)+Y(2)+Y(3)+Y(4) )  + 2. * ( Y(5)+Y(6)+Y(7)+Y(8) )
         XG = XG / 4.
         YG = YG / 4.
         LONG = 1
         N    = 0
         CALL SPUTTH('CAPA',NDSDE,XG,YG,N,LONG,SUR)
      END IF
      CALL TM2Q2X(NBPOLY,NPI,M(IAPOID),M(IAPOL),M(IADP),X,Y,SUR,AE)
      END
