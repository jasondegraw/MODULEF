      SUBROUTINE TSAQ2C(M,NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,SURFAF,LSURFF,
     +                  ARETEF,LARETF,IEDUDT,DUDT,NOREF,NDSM,NFPOBA,
     +                  LCPT,BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES NDSM SECONDS MEMBRES DE L ELEMENT QUAD AQ2C
C ---   QUADRANGLE Q2 AXISYMETRIQUE  THERMIQUE
C PARAMETRES D ENTREE : VOIR BROCHURE 95
C -------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL GEORGE INRIA 1985
C ......................................................................
      DIMENSION M(*),R(*),Z(*),SURFAM(*),SURFAF(NDSM,*),BE(NDSM,*),
     +          NOTELM(*),NOTELF(*),DUDT(NDSM,*),ARETEF(*),NOREF(*)
      DATA IA2Q25/0/
      DATA NPIA/3/
C
      N2Q25 = ICHAR4('2Q25')
      NMMAST = NDSM * 8
      NSTOC  = -1
      NTYTA  = 2
C
      IF ( NOCAL .LE. 1 ) THEN
         NINDI  = 2
         LSURFM = 7
         IF(IEDUDT.EQ.0) LSURFM = 3
         LSURFF = NDSM * 9
         LARETF = NDSM * NPIA
         CALL FINDEL(M,5,N2Q25,IA2Q25,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(N2Q25,IA2Q25)
      IF ( IA2Q25 .LE. 0 ) CALL FINDEL(M,5,N2Q25,IA2Q25,NFPOBA)
C
      NBPOLY = M(IA2Q25 + 1)
      NPI    = M(IA2Q25 + 2)
      IAPOID = IA2Q25 + 6
      IAQ25  = IAPOID + 2*NPI
      IADQ25 = IAQ25 + 2*NBPOLY*NPI
C
      CALL TSAQ2X(NBPOLY,NPI,M(IAPOID),M(IAQ25),M(IADQ25),NOTELM,NOTELF,
     +            SURFAM,SURFAM(4),IEDUDT,DUDT,SURFAF,ARETEF,
     +            R,Z,NDSDE,NOREF,NDSM,BE)
      END
