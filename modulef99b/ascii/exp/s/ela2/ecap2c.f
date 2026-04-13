      SUBROUTINE ECAP2C(M,NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,SURFAF,LSURFF,NOPTIO,
     +                  NOREF,NDSM,NFPOBA,LCPT,ICNTR1,CNTR2,CNTR3)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES CONTRAINTES ELEMENTAIRES DE L ELEMENT TRIA AP2C
C  ---   TRIANGLE P2 AXISYMETRIQUE THERMO-ELASTIQUE
C  PARAMETRES : VOIR BROCHURE 95
C  ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE INRIA 1984   F. BAY
C  ...................................................................
      DOUBLE PRECISION SURFAM(*),SURFAF(*),CNTR3(*)
      DIMENSION M(*),R(*),Z(*),CNTR2(6),ICNTR1(10),NOTELM(*),NOREF(*),
     +          NOTELF(*)
      DATA IA2P25/0/
C
      N2P25 = ICHAR4('2P25')
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 16 +144*NBREMO    
C  155 * NBREMO
      IF(NOPTIO .EQ. 3   .OR.  NOPTIO .EQ. 4) 
     &              NMMAST = NMMAST +12*NBREMO*NDSM
      IF(NOPTIO .EQ. 3   .OR.  NOPTIO .EQ. 2) 
     &              NMMAST = NMMAST +72 * NBREMO
      NSTOC  = -1
      IF(NOCAL.LE.1) THEN
        NINDI  = 1
        LSURFM = 10 * NBREMO
        IF(NOPTIO .EQ. 3   .OR.  NOPTIO .EQ. 2) 
     1          LSURFM = LSURFM + 4*NBREMO
        LSURFF = 14 * NBREMO * NDSM
        IF ( NOPTIO .GE. 3 ) LSURFF = LSURFF + 12 * NBREMO * NDSM
        RETURN
      ENDIF
C
      IF ( LCPT-1 ) 3 , 3 , 4
C
    3 CALL FINDEL(M,NTYTA,N2P25,IA2P25,NFPOBA)
      GO TO 5
C
C     RECHERCHE DE L ADRESSE DES TABLEAUX 2P25 ET DP26 DANS M
C
    4 CALL FINDIA(N2P25,IA2P25)
      IF ( IA2P25 .LE. 0) GO TO 3
C
    5 NBPOLY = M(IA2P25 + 1)
      NPI    = M(IA2P25 + 2)
      IAPOID = IA2P25 + 6
      IAP25  = IAPOID + NBREMO * NPI
      IADP25 = IAP25  + NBREMO * NPI * NBPOLY
C
      CALL ECAP2X(NBPOLY,NPI,M(IAPOID),
     +           M(IAP25),M(IADP25),NOTELM,
     +           NOTELF,SURFAM,SURFAF(14*NDSM+1),NOPTIO,
     +           R,Z,NDSDE,NOREF,NDSM,ICNTR1,CNTR2,CNTR3)
      END
