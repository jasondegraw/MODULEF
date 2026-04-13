      SUBROUTINE IMREAC (M)
C
C***********************************************************************
C     BUT : CALCUL DES REACTIONS (X,Y) SUR LES NOEUDS BLOQUES EN C.L.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUILLET 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL         CDUNIL,PROF
      INTEGER         M(*)
      COMMON /ALB   / NEB   ,NB0  ,IAB0  ,LB0  , NB1  ,IAB1  ,LB1  ,
     .                       NB2  ,IAB2  ,LB2   ,NB3  ,IAB3  ,LB3  ,
     .                       NB4  ,IAB4  ,LB4
      COMMON /ALBDCL/ NEBDCL, NBDC0,IABDC0,LBDC0, NBDC1,IABDC1,LBDC1,
     .                        NBDC2,IABDC2,LBDC2, NBDC3,IABDC3,LBDC3,
     .                        NBDC4,IABDC4,LBDC4, NBDC5,IABDC5,LBDC5,
     .                        NBDC6,IABDC6,LBDC6
      COMMON /ALCTFR/ NECTFR, NCTF0,IACTF0,LCTF0, NCTF1,IACTF1,LCTF1,
     .                        NCTF2,IACTF2,LCTF2, NCTF3,IACTF3,LCTF3,
     .                        NCTF4,IACTF4,LCTF4, NCTF5,IACTF5,LCTF5,
     .                        NCTF6,IACTF6,LCTF6, NCTF7,IACTF7,LCTF7,
     .                        NCTF8,IACTF8,LCTF8, NCTF9,IACTF9,LCTF9,
     .                        NCTFA,IACTFA,LCTFA, NCTFB,IACTFB,LCTFB,
     .                        NCTFC,IACTFC,LCTFC, NCTFD,IACTFD,LCTFD
      COMMON /ALAMAT/ NEAMAT, NAMA0,IAMAT0,LAMA0 ,NAMA1,IAMAT1,LAMA1,
     .                        NAMA2,IAMAT2,LAMA2 ,NAMA3,IAMAT3,LAMA3,
     .                        NAMA4,IAMAT4,LAMA4 ,NAMA5,IAMAT5,LAMA5,
     .                        NAMA6,IAMAT6,LMAT6
      COMMON /ALMUA / NEMUA , NMUA0,IAMUA0,LMUA0, NMUA1,IAMUA1,LMUA1,
     .                        NMUA2,IAMUA2,LMUA2, NMUA3,IAMUA3,LMUA3,
     .                        NMUA4,IAMUA4,LMUA4, NMUA5,IAMUA5,LMUA5
      COMMON /CTFPAR/ NTDL,CTFPA1(2),NB,CTFPA2(11)
      COMMON /CTFLOG/ PROF,CTFLO1(2),CDUNIL,CTFLO2(11)
C
      IF (NB.LE.0)  RETURN
C
C - - RECUPERATION DE LA S.D. BDCL
C
      CALL ANEMZO (M,5)
C
C - - PASSAGE DE MATR-D ET B-D EN REPERES (X,Y)
C
      IF (PROF)  THEN
         IAMATR = IAMUA5
         IAMAXA = IAMUA4
         CALL TROUVE (NTY,'*LD0',IALIGN,LLIGN,NUMC,M)
         CALL TROUVE (NTY,'*CD0',IACOLN,LCOLN,NUMC,M)
C
         IF (CDUNIL)  CALL ROTINP (M(IAMATR),M(IAMAXA),M(IALIGN),
     .                             M(IACOLN),M(IACTF3),M(IACTF4),
     .                             M(IACTF5))
      ELSE
         IAMATR = IAMAT6
         IAMAXA = IAMAT4
         IALIGN = IAMAT5
C
         IF (CDUNIL)  CALL ROTINM (M(IAMAXA),M(IALIGN),M(IAMATR),
     .                             M(IACTF3),M(IACTF4),M(IACTF5))
      END IF
      IF (CDUNIL)  CALL ROTINB (M(IAB4),M(IACTF3),M(IACTF4),M(IACTF5))
      CALL TROUVE (NTY,'*DXY',IAUXY ,LUXY,NUMC,M)
C
C - - RESIDUS ET REACTIONS SUR LES NOEUDS BLOQUES
C
      CALL IMREAG (M(IAMATR),M(IAMAXA),M(IALIGN),M(IACOLN),M(IAUXY ),
     .             M(IAB4  ),M(IABDC3),M(IACTF3),M(IACTF4))
C
      CALL TUER ('*DXY',M)
      CALL ACABAM (M,5,0)
C
      END
