      SUBROUTINE COCT02 (M,NICTFR)
C
C***********************************************************************
C     BUT : ECRITURE DES TABLEAUX GENERAUX DE LA STRUCTURE DE DONNEES
C           CTFR DES DONNEES DU CONTACT / FROTTEMENT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR4,KDATE*6,KINFO*80,NOM,NOMCRE*24,TITRAGE*80
      LOGICAL         ACTGFR,CDFROT,CDUNS,MIXBLR
      INTEGER         M(*),NCHAR(28),NCCTFR(43)
      COMMON /ALCTFR/ NECTFR, NCTF0,IACTF0,LCTF0, NCTF1,IACTF1,LCTF1,
     .                        NCTF2,IACTF2,LCTF2, NCTF3,IACTF3,LCTF3,
     .                        NCTF4,IACTF4,LCTF4, NCTF5,IACTF5,LCTF5,
     .                        NCTF6,IACTF6,LCTF6, NCTF7,IACTF7,LCTF7,
     .                        NCTF8,IACTF8,LCTF8, NCTF9,IACTF9,LCTF9,
     .                        NCTFA,IACTFA,LCTFA, NCTFB,IACTFB,LCTFB,
     .                        NCTFC,IACTFC,LCTFC, NCTFD,IACTFD,LCTFD
      COMMON /CTFPAR/ CTFPA1,NOE,CTFPA2(2),NBZCS,NBZC,NBZF,NBNC,NBNF,
     .                CTFPA3(6)
      COMMON /CTFLOG/ CTFLO1(2),CDUNS,CTFLO2,CDFROT,ACTGFR,MIXBLR,
     .                CTFLO3(8)
      EQUIVALENCE     (NCHAR(1),TITRAGE),(NCHAR(23),NOMCRE)
      EQUIVALENCE     (NCCTFR(1),NECTFR)
C
C - - TABLEAU CTF0
C
      LCTF0 = 32
      NOM   = CHAR4 (NCTF0)
      CALL READRE (1,NOM,IACTF0,LCTF0,M,NS)
C
      TITRAGE   = KINFO  ('TITRE')
      KDATE     = KINFO  ('DATE')
      NCHAR(21) = ICHAR4 (KDATE(5:6) // '/' // KDATE(3:3))
      NCHAR(22) = ICHAR4 (KDATE(4:4) // '/' // KDATE(1:2))
      NOMCRE    = KINFO  ('UTILISATEUR')
      DO 1 I=1,28
    1 M(IACTF0-1+I) = NCHAR(I)
      M(IACTF0+28) = ICHAR4 ('CTFR')
      M(IACTF0+29) = NICTFR
      M(IACTF0+30) = 0
      M(IACTF0+31) = 0
C
C - - TABLEAU CTF1
C
      IACTF1 = 0
      LCTF1  = 0
C
C - - TABLEAU CTF2
C
      LCTF2 = 12
      NOM   = CHAR4 (NCTF2)
      CALL READRE (1,NOM,IACTF2,LCTF2,M,NS)
C
      M(IACTF2   ) =  NBNC
      M(IACTF2+ 1) =  NBZC
      M(IACTF2+ 2) = NBZCS
      M(IACTF2+ 3) =  NBNF
      M(IACTF2+ 4) =  NBZF
      M(IACTF2+ 5) =     0
      IF (CDUNS )  M(IACTF2+5) = 1
      M(IACTF2+ 6) =     0
      IF (CDFROT)  M(IACTF2+6) = 1
      M(IACTF2+ 7) =     0
      IF (ACTGFR)  M(IACTF2+7) = 1
      M(IACTF2+ 8) =     0
      IF (MIXBLR)  M(IACTF2+8) = 1
      M(IACTF2+ 9) =   NOE
      M(IACTF2+10) =     3
      M(IACTF2+11) =     7
C
C - - TABLEAU DE SAUVEGARDE DU COMMUN
C
      CALL SAUCSD (M,'CTFR',NICTFR,NCCTFR,43,NCSD,IACSD)
C
      END
