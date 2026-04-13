      SUBROUTINE TRAQ2C(M,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,ARETEM,LARETM,NOREF,
     +                  NFPOBA,LCPT,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE DE RAIDEUR DE L ELEMENT QUAD AQ2C
C ---   QUADRANGLE Q2 AXISYMETRIQUE  THERMO-ELASTIQUE
C PARAMETRES D ENTREE : VOIR BROCHURE 95
C -------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL GEORGE INRIA 1985
C ......................................................................
      DIMENSION M(*),R(*),Z(*),SURFAM(*),AE( *),NOTELM(*),
     +          ARETEM(*),NOREF(*)
      DATA IA2Q25/0/
C
      N2Q25 = ICHAR4('2Q25')
      NMMAST   = 36
      NSTOC    = 1
      NTYTA    = 2
C
      IF ( NOCAL .LE. 1 ) THEN
         NINDI    = 1
         LSURFM   = 3
         LARETM   = 3
         CALL FINDEL(M,5,N2Q25,IA2Q25,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(N2Q25,IA2Q25)
      IF ( IA2Q25 .LE. 0 ) CALL FINDEL(M,5,N2Q25,IA2Q25,NFPOBA)
C
      NBPOLY   = M(IA2Q25 + 1)
      NPI      = M(IA2Q25 + 2)
      IAPOID   = IA2Q25   + 6
      IAQ25    = IAPOID   + 2 * NPI
      IADQ25   = IAQ25    + 2 * NBPOLY * NPI
C
      CALL TRAQ2X(NBPOLY,NPI,M(IAPOID),M(IAQ25),M(IADQ25),
     +           SURFAM,ARETEM,NOREF,NDSDE,R,Z,NOTELM,AE)
      END
