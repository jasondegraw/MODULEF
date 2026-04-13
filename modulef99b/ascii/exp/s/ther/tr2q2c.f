      SUBROUTINE TR2Q2C(M,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SUR,LSUR,ARET,LARET,NOREF,LCPT,NFPOBA,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT : CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE RAIDEUR
C    ---   INTERPOLATION LAGRANGE Q2' SUR UN QUADRANGLE ISOPARAMETRIQUE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PARAMETRE D''ENTREE :  VOIR TR2P1D
C    -------------------
C    NFPOBA : FICHIER POBA
C    PARAMETRE RESULTAT :
C    ------------------
C    AE     : MATRICE DE RAIDEUR STOCKEE DE FACON SYMETRIQUE DE HAUT EN
C             BAS ET DE GAUCHE A DROITE :  36  COEFFICIENTS
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :    PL GEORGE  . INRIA . OCTOBRE 1982
C  ....................................................................
      DIMENSION M(*),X(*),Y(*),AE(*),SUR(*),ARET(*),NOREF(*),NOTELM(*)
      DATA IA2Q2C/0/
C
      NO2Q2C = ICHAR4('2T25')
      NMMAST = 36
      NSTOC  = 1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA = 2
         NINDI = 1
         LSUR  = 3
         LARET = 3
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
C
C  ------ LE S.P. DE CALCUL PROPREMENT DIT  -----
C
      CALL AZEROR(1,1,36,AE)
      CALL TR2Q2X(NBPOLY,NPI,M(IAPOID),M(IAPOL),M(IADP),NOTELM,NDSDE,
     +            X,Y,SUR,ARET,NOREF,AE)
      END
