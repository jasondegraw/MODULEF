      SUBROUTINE ESAP1D(M,NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,SURFAF,LSURFF,  
     +                  ARETEF,LARETF,NOPTIO,TETA,NOREF,NDSM,NFPOBA,
     +                  LCPT,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES NDSM SECONDS MEMBRES DE L ELEMENT TRIA AP1D
C  ---   TRIANGLE P1 AXISYMETRIQUE THERMO-ELASTIQUE
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ESXDOC
C  ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA  1984
C  ...................................................................
      DOUBLE PRECISION SURFAM(*),SURFAF(*),ARETEF(NDSM,*),
     +                 BE(NDSM,6),TETA(*)
      DIMENSION M(*),R(*),Z(*),NOTELM(*),NOTELF(*),NOREF(*)
      DATA IA2P13/0/
C
      N2P13 = ICHAR4('2P13')
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = NDSM * 6* NBREMO
      NSTOC  = -1
C
      IF(NOCAL.LE.1) THEN
C
        NINDI  = 2
        LSURFM = 10 * NBREMO
        IF ( NOPTIO .EQ. 3  .OR.  NOPTIO .EQ. 2 ) 
     &                 LSURFM = LSURFM + 4*NBREMO
        LSURFF = NDSM * 2 * NBREMO
        IF ( NOPTIO .GE. 3 ) LSURFF = LSURFF + 4 * NBREMO * NDSM
        LARETF = 4 * NBREMO * NDSM
        RETURN
      ENDIF
C
      IF(LCPT-1) 3 , 3 , 4
C
    3 CALL FINDEL(M,NTYTA,N2P13,IA2P13,NFPOBA)
      GO TO 5
C
C     RECHERCHE DE L ADRESSE DES TABLEAUX 2P13 ET DP13 DANS M
C
    4 CALL FINDIA(N2P13,IA2P13)
      IF(IA2P13 .LE. 0) GO TO 3
C
    5 NBPOLY = M(IA2P13 + 1)
      NPI    = M(IA2P13 + 2)
      IAPOID = IA2P13 + 6
      IAP13  = IAPOID + NBREMO * NPI
      IADP13 = IAP13  + NBREMO * NPI * NBPOLY
C
      CALL ESAP1X(NBPOLY,NPI,M(IAPOID),M(IAP13),M(IADP13),NOTELM,NOTELF,
     +           SURFAM,NOPTIO,TETA,SURFAF,SURFAF(8*NDSM+1),ARETEF,
     +           R,Z,NDSDE,NOREF,NDSM,BE)
      END
