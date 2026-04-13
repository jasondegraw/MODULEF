      SUBROUTINE TRAP2C(M,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,ARETEM,LARETM,NOREF,
     +                  NFPOBA,LCPT,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE DE RAIDEUR DE L ELEMENT TRIA AP2C
C ---   TRIANGLE P2 AXISYMETRIQUE  THERMO-ELASTIQUE
C PARAMETRES D ENTREE : VOIR BROCHURE 95
C -------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL GEORGE INRIA 1985
C ......................................................................
      DIMENSION M(*),R(*),Z(*),SURFAM(*),AE( *),NOTELM(*),
     +          ARETEM(*),NOREF(*)
      DATA IA2P25/0/
C
      N2P25 = ICHAR4('2P25')
      NMMAST   = 21
      NSTOC    = 1
      NTYTA    = 2
C
      IF ( NOCAL .LE. 1 ) THEN
         NINDI    = 1
         LSURFM   = 3
         LARETM   = 3
         CALL FINDEL(M,5,N2P25,IA2P25,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(N2P25,IA2P25)
      IF ( IA2P25 .LE. 0 ) CALL FINDEL(M,5,N2P25,IA2P25,NFPOBA)
C
      NBPOLY   = M(IA2P25 + 1 )
      NPI      = M(IA2P25 + 2 )
      IAPOID   = IA2P25   + 6
      IAP25    = IAPOID   + 2 * NPI
      IADP25   = IAP25    + 2 * NBPOLY * NPI
C
      CALL TRAP2X(NBPOLY,NPI,M(IAPOID),M(IAP25),M(IADP25),
     +           SURFAM,ARETEM,NOREF,NDSDE,R,Z,NOTELM,AE)
      END
