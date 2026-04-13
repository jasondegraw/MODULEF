      SUBROUTINE ESAQ2C(M,NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,SURFAF,LSURFF,
     +                  ARETEF,LARETF,NOPTIO,TETA,NOREF,NDSM,NFPOBA,
     +                  LCPT,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES NDSM SECONDS MEMBRES DE L ELEMENT QUAD AQ2C
C  ---   QUADRANGLE Q2 AXISYMETRIQUE THERMO-ELASTIQUE
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ESXDOC
C  ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA  1985
C  ...................................................................
      DOUBLE PRECISION SURFAM(*),SURFAF(*),ARETEF(NDSM,*),
     +                 BE(NDSM,16),TETA(*)
      DIMENSION M(*),R(*),Z(*),NOTELM(*),NOTELF(*),NOREF(*)
      DATA IA2Q25/0/
C
      N2Q25 = ICHAR4('2Q25')
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = NDSM * 16 * NBREMO
      NSTOC  = -1
C
      IF(NOCAL.LE.1) THEN
        NINDI  = 2
        LSURFM = 10 * NBREMO
        IF ( NOPTIO.EQ.3 .OR. NOPTIO.EQ.2 ) LSURFM = LSURFM + 4*NBREMO
        LSURFF = NDSM * 18 * NBREMO
        IF ( NOPTIO .GE. 3 ) LSURFF = LSURFF + 16 * NBREMO * NDSM
        LARETF = 6 * NBREMO * NDSM
        RETURN
      ENDIF
C
      IF(LCPT-1) 3 , 3 , 4
C
    3 CALL FINDEL(M,NTYTA,N2Q25,IA2Q25,NFPOBA)
      GO TO 5
C
C     RECHERCHE DE L ADRESSE DES TABLEAUX 2Q25,DQ25 DANS M
C
    4 CALL FINDIA(N2Q25,IA2Q25)
      IF ( IA2Q25 .LE. 0) GO TO 3
C
    5 NBPOLY = M(IA2Q25 + 1)
      NPI    = M(IA2Q25 + 2)
      IAPOID = IA2Q25 + 6
      IAQ25  = IAPOID + NBREMO * NPI
      IADQ25 = IAQ25  + NBREMO * NPI * NBPOLY
C
      CALL ESAQ2X(NBPOLY,NPI,M(IAPOID),M(IAQ25),M(IADQ25),NOTELM,
     +            NOTELF,SURFAM,NOPTIO,TETA,SURFAF,
     &            SURFAF(NDSM * 18 + 1),
     +            ARETEF,R,Z,NDSDE,NOREF,NDSM,BE)
      END
