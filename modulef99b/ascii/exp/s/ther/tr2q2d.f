      SUBROUTINE TR2Q2D(M,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SUR,LSUR,ARET,LARET,NOREF,LCPT,NFPOBA,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT : CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE RAIDEUR
C    ---   INTERPOLATION LAGRANGE Q2
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PARAMETRE D''ENTREE :  VOIR TR2P1D
C    -------------------
C    NFPOBA : FICHIER POBA
C    PARAMETRE RESULTAT :
C    ------------------
C    AE     : MATRICE DE RAIDEUR STOCKEE DE FACON SYMETRIQUE DE HAUT EN
C             BAS ET DE GAUCHE A DROITE :  45  COEFFICIENTS
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :    B CARDOT  . INRIA . JUILLET 85
C  ....................................................................
      DIMENSION M(*),X(*),Y(*),AE(*),SUR(*),ARET(*),NOREF(*),NOTELM(*)
      DATA IA2Q2D/0/
C
      NO2Q2D = ICHAR4('2T30')
      NMMAST = 45
      NSTOC  = 1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA = 2
         NINDI = 1
         LSUR  = 3
         LARET = 3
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
C
C  ------ LE S.P. DE CALCUL PROPREMENT DIT  -----
C
      CALL AZEROR(1,1,45,AE)
      CALL TR2Q2Y(NBPOLY,NPI,M(IAPOID),M(IAPOL),M(IADP),NOTELM,NDSDE,
     +            X,Y,SUR,ARET,NOREF,AE)
      END
