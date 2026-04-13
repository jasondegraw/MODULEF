      SUBROUTINE TSAP2C(M,NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,SURFAF,LSURFF,
     +                  ARETEF,LARETF,IEDUDT,DUDT,NOREF,NDSM,NFPOBA,
     +                  LCPT,BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES NDSM SECONDS MEMBRES DE L ELEMENT TRIA AP2C
C ---   TRIANGLE P2 AXISYMETRIQUE  THERMIQUE
C PARAMETRES D ENTREE : VOIR BROCHURE 95
C -------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL GEORGE INRIA 1985
C ......................................................................
      DIMENSION M(*),R(*),Z(*),SURFAM(*),SURFAF(NDSM,*),BE(NDSM,*),
     +          NOTELM(*),NOTELF(*),DUDT(NDSM,*),ARETEF(*),NOREF(*)
      DATA IA2P25/0/
      DATA NPIA/3/
C
      N2P25 = ICHAR4('2P25')
      NMMAST = NDSM * 6
      NSTOC  = -1
      NTYTA  = 2
C
      IF ( NOCAL .LE. 1 ) THEN
         NINDI  = 2
         LSURFM = 7
         IF(IEDUDT.EQ.0) LSURFM = 3
         LSURFF = NDSM * 7
         LARETF = NDSM * NPIA
         CALL FINDEL(M,5,N2P25,IA2P25,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(N2P25,IA2P25)
      IF ( IA2P25 .LE. 0 ) CALL FINDEL(M,5,N2P25,IA2P25,NFPOBA)
C
      NBPOLY = M(IA2P25 + 1)
      NPI    = M(IA2P25 + 2)
      IAPOID = IA2P25 + 6
      IAP25  = IAPOID + 2*NPI
      IADP25 = IAP25 + 2*NBPOLY*NPI
C
      CALL TSAP2X(NBPOLY,NPI,M(IAPOID),M(IAP25),M(IADP25),NOTELM,NOTELF,
     +            SURFAM,SURFAM(4),IEDUDT,DUDT,SURFAF,ARETEF,
     +            R,Z,NDSDE,NOREF,NDSM,BE)
      END
