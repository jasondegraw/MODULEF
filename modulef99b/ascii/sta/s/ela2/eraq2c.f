      SUBROUTINE ERAQ2C(M,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,NFPOBA,LCPT,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DE RAIDEUR DE L ELEMENT QUAD AQ2C
C  ---   QUADRANGLE Q2 AXISYMETRIQUE THERMO-ELASTIQUE
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ERXDOC
C  ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA  1985
C  ...................................................................
      DOUBLE PRECISION SURFAM,AE
      DIMENSION M(*),R(*),Z(*),SURFAM(*),AE( *),NOTELM(*)
      DATA IA2Q25/0/
C
      N2Q25 = ICHAR4('2Q25')
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 136 * NBREMO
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
    3 CALL FINDEL(M,NTYTA,N2Q25,IA2Q25,NFPOBA)
      GOTO 5
C
C     RECHERCHE DE L ADRESSE DES TABLEAUX 2Q25,DQ25 DANS M
C
    4 CALL FINDIA(N2Q25,IA2Q25)
      IF ( IA2Q25 .LE. 0) GOTO 3
C
    5 NBPOLY = M(IA2Q25 + 1 )
      NPI    = M(IA2Q25 + 2)
      IAPOID = IA2Q25 + 6
      IAQ25  = IAPOID + NBREMO * NPI
      IADQ25 = IAQ25  + NBREMO * NPI * NBPOLY
C
      CALL ERAQ2X(NBPOLY,NPI,M(IAPOID),M(IAQ25),
     +           M(IADQ25),SURFAM,NDSDE,R,Z,NOTELM,AE)
      END
