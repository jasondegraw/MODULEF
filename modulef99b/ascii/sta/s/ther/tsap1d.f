       SUBROUTINE TSAP1D(M,NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,SURFAF,LSURFF,
     +                  ARETEF,LARETF,IEDUDT,DUDT,NOREF,NDSM,NFPOBA,
     +                  LCPT,BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES NDSM SECONDS MEMBRES DE L ELEMENT TRIA AP1D
C ---   TRIANGLE P1 AXISYMETRIQUE  THERMIQUE
C PARAMETRES D ENTREE : VOIR BROCHURE 95
C -------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL GEORGE INRIA 1985
C ......................................................................
      DIMENSION M(*),R(*),Z(*),SURFAM(*),SURFAF(NDSM,*),BE(NDSM,*),
     +          NOTELM(*),NOTELF(*),DUDT(NDSM,*),ARETEF(*),NOREF(*)
      DATA IA2P13/0/
      DATA NPIA/2/
C
      N2P13 = ICHAR4('2P13')
      NMMAST = NDSM * 3
      NSTOC  = -1
      NTYTA  = 2
C
      IF ( NOCAL .LE. 1 ) THEN
         NINDI  = 2
         LSURFM = 7
         IF(IEDUDT.EQ.0) LSURFM = 3
         LSURFF = NDSM
         LARETF = NDSM * NPIA
         CALL FINDEL(M,5,N2P13,IA2P13,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(N2P13,IA2P13)
      IF ( IA2P13 .LE. 0 ) CALL FINDEL(M,5,N2P13,IA2P13,NFPOBA)
C
      NBPOLY = M(IA2P13 + 1)
      NPI    = M(IA2P13 + 2)
      IAPOID = IA2P13 + 6
      IAP13  = IAPOID + 2*NPI
      IADP13 = IAP13 + 2*NBPOLY*NPI
C
      CALL TSAP1X(NBPOLY,NPI,M(IAPOID),M(IAP13),M(IADP13),NOTELM,NOTELF,
     +            SURFAM,SURFAM(4),IEDUDT,DUDT,SURFAF,ARETEF,
     +            R,Z,NDSDE,NOREF,NDSM,BE)
      END
