      SUBROUTINE TRAP1D(M,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,ARETEM,LARETM,NOREF,
     +                  NFPOBA,LCPT,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE DE RAIDEUR DE L ELEMENT TRIA AP1D
C ---   TRIANGLE P1 AXISYMETRIQUE  THERMO-ELASTIQUE
C PARAMETRES D ENTREE : VOIR BROCHURE 95
C -------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL GEORGE INRIA 1985
C ......................................................................
      DIMENSION M(*),R(*),Z(*),SURFAM(*),AE( *),NOTELM(*),
     +          ARETEM(*),NOREF(*)
      DATA IA2P13/0/
C
      N2P13 = ICHAR4('2P13')
      NMMAST   = 6
      NSTOC    = 1
      NTYTA    = 2
C
      IF ( NOCAL .LE. 1 ) THEN
         NINDI    = 1
         LSURFM   = 3
         LARETM   = 2
         CALL FINDEL(M,5,N2P13,IA2P13,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(N2P13,IA2P13)
      IF ( IA2P13 .LE. 0 ) CALL FINDEL(M,5,N2P13,IA2P13,NFPOBA)
C
      NBPOLY   = M(IA2P13 + 1)
      NPI      = M(IA2P13 + 2)
      IAPOID   = IA2P13   + 6
      IAP13    = IAPOID   + 2 * NPI
      IADP13   = IAP13    + 2 * NBPOLY * NPI
C
      CALL TRAP1X(NBPOLY,NPI,M(IAPOID),M(IAP13),M(IADP13),
     +           SURFAM,ARETEM,NOREF,NDSDE,R,Z,NOTELM,AE)
      END
