      SUBROUTINE ERAP2C(M,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,NFPOBA,LCPT,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DE RAIDEUR DE L ELEMENT TRIA AP2C
C  ---   TRIANGLE P2 AXISYMETRIQUE THERMO-ELASTIQUE
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ERXDOC
C  ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA  1984   F. BAY
C  ...................................................................
      DOUBLE PRECISION SURFAM,AE
      DIMENSION M(*),R(*),Z(*),SURFAM(*),AE( *),NOTELM(*)
      DATA IA2P25/0/
C
      N2P25 = ICHAR4('2P25')
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 78 * NBREMO
      NSTOC  = 1
C
      IF(NOCAL.LE.1) THEN
        NINDI  = 1
        LSURFM = 10 * NBREMO
        RETURN
      ENDIF
C
      IF(LCPT-1) 3 , 3 , 4
C
    3 CALL FINDEL(M,NTYTA,N2P25,IA2P25,NFPOBA)
      GOTO 5
C
C     RECHERCHE DE L ADRESSE DES TABLEAUX 2P25,DP25 DANS M
C
    4 CALL FINDIA(N2P25,IA2P25)
      IF ( IA2P25 .LE. 0) GOTO 3
C
    5 NBPOLY = M(IA2P25 + 1)
      NPI    = M(IA2P25 + 2)
      IAPOID = IA2P25 + 6
      IAP25  = IAPOID + NBREMO * NPI
      IADP25 = IAP25  + NBREMO * NPI * NBPOLY
C
      CALL ERAP2X(NBPOLY,NPI,M(IAPOID),M(IAP25),
     +           M(IADP25),SURFAM,NDSDE,R,Z,NOTELM,AE)
      END
