      SUBROUTINE IMCTFR (M,NFCTFR,NICTFR,IMPR)
C
C***********************************************************************
C     BUT : IMPRESSION DES TABLEAUX DE LA S.D. CTFR DECRIVANT LES
C           DONNEES D'UN PROBLEME DE CONTACT/FROTTEMENT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL         EUXENE
      INTEGER         M(*),NCCTFR(43)
      COMMON /ALCTFR/ NECTFR,NCTF0,IACTF0,LCTF0,NCTF1,IACTF1,LCTF1,
     .                       NCTF2,IACTF2,LCTF2,NCTF3,IACTF3,LCTF3,
     .                       NCTF4,IACTF4,LCTF4,NCTF5,IACTF5,LCTF5,
     .                       NCTF6,IACTF6,LCTF6,NCTF7,IACTF7,LCTF7,
     .                       NCTF8,IACTF8,LCTF8,NCTF9,IACTF9,LCTF9,
     .                       NCTFA,IACTFA,LCTFA,NCTFB,IACTFB,LCTFB,
     .                       NCTFC,IACTFC,LCTFC,NCTFD,IACTFD,LCTFD
      EQUIVALENCE (NCCTFR(1),NECTFR)
C
      IF (IMPR.LE.0)  RETURN
      LCCTFR = 43
      IMPRIM = IINFO ('I')
C
C - - RESTAURATION DE LA S.D. EN MEMOIRE
C
      CALL SDREST (M,'CTFR',NFCTFR,NICTFR,NCCTFR,LCCTFR,NCOM,IACOM)
C
C - - IMPRESSION DES TABLEAUX CTF0, CTF1 ET CTF2
C
      IF (IMPR.GE.2)  CALL IMTA01 (M,M(IACTF0),M(IACTF1),IMPR)
C
C - - IMPRESSION DU TABLEAU CTF2
C
      CALL IMCTF2 (M(IACTF2))
C
C - - IMPRESSION DES TABLEAUX CTF3 A CTFC
C
      NBNC = M(IACTF2  )
      NOE  = M(IACTF2+9)
      EUXENE = .FALSE.
      IF (LCTFC.EQ.4*NOE)  EUXENE = .TRUE.
      CALL READRE (1,'**T1',IATR1,NOE,M,NS)
      CALL READRE (1,'**T2',IATR2,NOE,M,NS)
      IF (NBNC.GT.0)  THEN
         CALL READRE (1,'**T3',IATR3,NBNC,M,NS)
C
         CALL IMCT3C (M(IACTF2),M(IACTF3),M(IACTF4),M(IACTF5),M(IACTF6),
     .                M(IACTF7),M(IACTF8),M(IACTF9),M(IACTFA),M(IACTFB),
     .                M(IACTFC),M(IATR1),M(IATR2),M(IATR3),IMPR,EUXENE)
C
         CALL TUER ('**T3',M)
      END IF
      CALL TUER ('**T2',M)
      CALL TUER ('**T1',M)
C
C - - IMPRESSION DU TABLEAU CTFD
C
      CALL IMCTFD (NOE,M(IACTFD),IMPR)
C
      END
