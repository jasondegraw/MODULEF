      SUBROUTINE EMAP1D(M,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,NFPOBA,LCPT,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DE MASSE DE L ELEMENT TRIA AP1D
C  ---   TRIANGLE P1 AXISYMETRIQUE THERMO-ELASTIQUE
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DOC EMXDOC
C  ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA 1984
C  ...................................................................
      DOUBLE PRECISION SURFAM,AE
      DIMENSION M(*),R(*),Z(*),SURFAM(1),AE(21),NOTELM(*)
      DATA IA2P13/0/
C
      N2P13 = ICHAR4('2P13')
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 21 * NBREMO
      NSTOC  = 1
C
      IF(NOCAL.LE.1) THEN
        NINDI  = 1
        LSURFM = NBREMO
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
      CALL EMAP1X(NBPOLY,NPI,M(IAPOID),M(IAP13),M(IADP13),
     +           SURFAM,NDSDE,R,Z,NOTELM,AE)
      END
