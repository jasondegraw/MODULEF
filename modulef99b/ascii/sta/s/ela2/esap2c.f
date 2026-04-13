      SUBROUTINE ESAP2C(M,NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,SURFAF,LSURFF,
     +                  ARETEF,LARETF,NOPTIO,TETA,NOREF,NDSM,NFPOBA,
     +                  LCPT,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES NDSM SECONDS MEMBRES DE L ELEMENT TRIA AP2C
C  ---   TRIANGLE P2 AXISYMETRIQUE THERMO-ELASTIQUE
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ESXDOC
C  ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA  1984    F. BAY
C  ...................................................................
      DOUBLE PRECISION SURFAM(*),SURFAF(*),ARETEF(NDSM,*),
     +                 BE(NDSM,12),TETA(*)
      DIMENSION M(*),R(*),Z(*),NOTELM(*),NOTELF(*),NOREF(*)
      DATA IA2P25/0/
C
      N2P25 = ICHAR4('2P25')
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = NDSM * 12 * NBREMO
      NSTOC  = -1
C
      IF(NOCAL.LE.1) THEN
        NINDI  = 2
        LSURFM = 10 * NBREMO
        IF ( NOPTIO .EQ. 3  .OR.  NOPTIO .EQ. 2 ) 
     &         LSURFM = LSURFM + 4*NBREMO
        LSURFF = NDSM * 14 * NBREMO
        IF ( NOPTIO .GE. 3 ) LSURFF = LSURFF + 12 * NBREMO * NDSM
        LARETF = 6 * NBREMO  * NDSM
        RETURN
      ENDIF
C
    2 IF(LCPT-1) 3 , 3 , 4
C
    3 CALL FINDEL(M,NTYTA,N2P25,IA2P25,NFPOBA)
      GO TO 5
C
C     RECHERCHE DE L ADRESSE DES TABLEAUX 2P25,DP25 DANS M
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
      CALL ESAP2X(NBPOLY,NPI,M(IAPOID),M(IAP25),M(IADP25),NOTELM,
     +            NOTELF,SURFAM,NOPTIO,TETA,SURFAF,SURFAF(14*NDSM+1),
     +            ARETEF,R,Z,NDSDE,NOREF,NDSM,BE)
      END
