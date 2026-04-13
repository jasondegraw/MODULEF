      SUBROUTINE TRAQ1C(M,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,ARETEM,LARETM,NOREF,
     +                  NFPOBA,LCPT,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE DE RAIDEUR DE L ELEMENT QUAD AQ1C
C ---   QUADRANGLE Q1 AXISYMETRIQUE ISOPARAMETRIQUE THERMO-ELASTIQUE
C PARAMETRES D ENTREE : VOIR BROCHURE 95
C -------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J. ERHEL  SNCF  MAI 80
C ......................................................................
      DIMENSION M(*),R(*),Z(*),SURFAM(*),AE( *),NOTELM(*),
     +          ARETEM(*),NOREF(*)
      DATA IA2Q13/0/
C
      N2Q13 = ICHAR4('2Q13')
      NMMAST   = 10
      NSTOC    = 1
      NTYTA    = 2
C
      IF ( NOCAL .LE. 1 ) THEN
         NINDI    = 1
         LSURFM   = 3
         LARETM   = 2
         CALL FINDEL(M,5,N2Q13,IA2Q13,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(N2Q13,IA2Q13)
      IF ( IA2Q13 .LE. 0 ) CALL FINDEL(M,5,N2Q13,IA2Q13,NFPOBA)
C
      NBPOLY   = M(IA2Q13 + 1)
      NPI      = M(IA2Q13 + 2)
      IAPOID   = IA2Q13   + 6
      IAQ13    = IAPOID   + 2 * NPI
      IADQ13   = IAQ13    + 2 * NBPOLY * NPI
C
      CALL TRAQ1X(NBPOLY,NPI,M(IAPOID),M(IAQ13),M(IADQ13),
     +           SURFAM,ARETEM,NOREF,NDSDE,R,Z,NOTELM,AE)
      END
