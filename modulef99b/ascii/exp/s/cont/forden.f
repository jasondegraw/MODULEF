      SUBROUTINE FORDEN (M)
C
C***********************************************************************
C     BUT : CALCUL DES CONTRAINTES NORMALES, DES FORCES ET DENSITES DE
C           FORCES POUR LES NOEUDS DE CONTACT, A PARTIR DES RESIDUS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUILLET 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL         PROF
      INTEGER         M(*)
      COMMON /ALMUA / NEMUA ,NMUA0,IAMUA0,LMUA0, NMUA1,IAMUA1,LMUA1,
     .                       NMUA2,IAMUA2,LMUA2, NMUA3,IAMUA3,LMUA3,
     .                       NMUA4,IAMUA4,LMUA4, NMUA5,IAMUA5,LMUA5
      COMMON /ALAMAT/ NEAMAT,NAMA0,IAMAT0,LAMA0, NAMA1,IAMAT1,LAMA1,
     .                       NAMA2,IAMAT2,LAMA2, NAMA3,IAMAT3,LAMA3,
     .                       NAMA4,IAMAT4,LAMA4, NAMA5,IAMAT5,LAMA5,
     .                       NAMA6,IAMAT6,LAMA6
      COMMON /ALB   / NEB   ,NB0  ,IAB0  ,LB0  , NB1  ,IAB1  ,LB1  ,
     .                       NB2  ,IAB2  ,LB2   ,NB3  ,IAB3  ,LB3  ,
     .                       NB4  ,IAB4  ,LB4
      COMMON /ALCTFR/ NECTFR, NCTF0,IACTF0,LCTF0, NCTF1,IACTF1,LCTF1,
     .                        NCTF2,IACTF2,LCTF2, NCTF3,IACTF3,LCTF3,
     .                        NCTF4,IACTF4,LCTF4, NCTF5,IACTF5,LCTF5,
     .                        NCTF6,IACTF6,LCTF6, NCTF7,IACTF7,LCTF7,
     .                        NCTF8,IACTF8,LCTF8, NCTF9,IACTF9,LCTF9,
     .                        NCTFA,IACTFA,LCTFA, NCTFB,IACTFB,LCTFB,
     .                        NCTFC,IACTFC,LCTFC, NCTFD,IACTFD,LCTFD
      COMMON /CTFPAR/ NTDL,CTFPA1(14)
      COMMON /CTFLOG/ PROF,CTFLO1(14)
C
C - - RECUPERATION DES DEPLACEMENTS U(N,T), CALCUL DES RESIDUS
C
      CALL TROUVE (NTY,'*DNT',IAUNT , LUNT,NUMC,M)
      CALL READRE (5,'*RF0',IARESI,2*NTDL,M,NSS)
C
      IF (PROF)  THEN
         CALL TROUVE (NTY,'*LD0',IALIGN,LLIG,NUMC,M)
         CALL TROUVE (NTY,'*CD0',IACOLN,LCOL,NUMC,M)
*
         CALL RESGLP (M(IAMUA5),M(IAMUA4),M(IALIGN),M(IACOLN),M(IAUNT),
     .                M(IAB4  ),M(IARESI))
      ELSE
         CALL RESGLM (M(IAMAT6),M(IAMAT4),M(IAMAT5),M(IAUNT),
     .                M(IAB4  ),M(IARESI))
      END IF
C
C - - CALCUL DES FORCES ET DENSITES DE FORCES (N,T)
C
      CALL RECTXN (M,3,3)
      CALL TROUVE (NTY,'*X30',IACOOR, LX30,NUMC,M)
C
      CALL FORDNT (M(IACTF3),M(IACTF4),M(IACTF5),M(IACTF7),M(IACTF8),
     .             M(IACTF9),M(IACTFA),M(IACTFB),M(IACTFD),M(IACOOR),
     .             M(IAUNT ),M(IARESI))
C
      CALL SUPTXN (M)
      CALL TUER   ('*DNT',M)
      CALL TUER   ('*RF0',M)
C
      END
