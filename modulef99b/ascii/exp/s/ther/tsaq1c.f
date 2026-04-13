      SUBROUTINE TSAQ1C(M,NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,R,Z,SURFAM,LSURFM,SURFAF,LSURFF,
     +                  ARETEF,LARETF,IEDUDT,DUDT,NOREF,NDSM,NFPOBA,
     +                  LCPT,BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES NDSM SECONDS MEMBRES DE L ELEMENT QUAD AQ1C
C ---   QUADRANGLE Q1 AXISYMETRIQUE ISOPARAMETRIQUE THERMIQUE
C PARAMETRES D ENTREE : VOIR BROCHURE 95
C -------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J. ERHEL  SNCF  MAI 80
C ......................................................................
      DIMENSION M(*),R(*),Z(*),SURFAM(*),SURFAF(NDSM,*),BE(NDSM,*),
     +          NOTELM(*),NOTELF(*),DUDT(NDSM,*),ARETEF(*),NOREF(*)
      DATA IA2Q13/0/
      DATA NPIA/2/
C
      N2Q13 = ICHAR4('2Q13')
      NMMAST = NDSM * 4
      NSTOC  = -1
      NTYTA  = 2
C
      IF ( NOCAL .LE. 1 ) THEN
         NINDI  = 2
         LSURFM = 7
         IF(IEDUDT.EQ.0) LSURFM = 3
         LSURFF = NDSM * 4
         LARETF = NDSM * NPIA
         CALL FINDEL(M,5,N2Q13,IA2Q13,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(N2Q13,IA2Q13)
      IF ( IA2Q13 .LE. 0 ) CALL FINDEL(M,5,N2Q13,IA2Q13,NFPOBA)
C
      NBPOLY = M(IA2Q13 + 1)
      NPI    = M(IA2Q13 + 2)
      IAPOID = IA2Q13 + 6
      IAQ13  = IAPOID + 2*NPI
      IADQ13 = IAQ13 + 2*NBPOLY*NPI
C
      CALL TSAQ1X(NBPOLY,NPI,M(IAPOID),M(IAQ13),M(IADQ13),NOTELM,NOTELF,
     +            SURFAM,SURFAM(4),IEDUDT,DUDT,SURFAF,ARETEF,
     +            R,Z,NDSDE,NOREF,NDSM,BE)
C
      END
