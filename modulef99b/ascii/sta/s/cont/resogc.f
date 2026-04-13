      SUBROUTINE RESOGC (M)
C
C***********************************************************************
C     BUT : RESOUDRE LE PROBLEME PAR LA METHODE DU GRADIENT CONJUGUE
C           PRECONDITIONNE POUR LES PROBLEMES DE CONTACT AVEC
C           FROTTEMENT DE TRESCA.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  S. BARBARIN  CNRS-LMA, SEPTEMBRE 1991               :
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
     .                       NB2  ,IAB2  ,LB2  , NB3  ,IAB3  ,LB3  ,
     .                       NB4  ,IAB4  ,LB4
      COMMON /ALCTFR/ NECTFR,NCTF0,IACTF0,LCTF0, NCTF1,IACTF1,LCTF1,
     .                       NCTF2,IACTF2,LCTF2, NCTF3,IACTF3,LCTF3,
     .                       NCTF4,IACTF4,LCTF4, NCTF5,IACTF5,LCTF5,
     .                       NCTF6,IACTF6,LCTF6, NCTF7,IACTF7,LCTF7,
     .                       NCTF8,IACTF8,LCTF8, NCTF9,IACTF9,LCTF9,
     .                       NCTFA,IACTFA,LCTFA, NCTFB,IACTFB,LCTFB,
     .                       NCTFC,IACTFC,LCTFC, NCTFD,IACTFD,LCTFD
      COMMON /CTFPAR/ NTDL,CTFPA1(14)
      COMMON /CTFLOG/ PROF,CTFLO1(14)
C
      NDTDL = 2*NTDL
      IMPRE = IINFO ('BAVARD')
      IW    = IINFO ('I')
      IF (IMPRE.GT.0) WRITE (IW,'(1X,72(''&'')/'' MODULE RESOGC : RESOLU
     .TION PAR LA METHODE DU GRADIENT CONJUGUE''///)')
C
C - - DONNEES DE LA RESOLUTION
C
**      CALL DOREGC
C
C - - RECUPERATION DE LA MATRICE A POUR LA RESOLUTION
C
      CALL ANEMZO (M,11)
      IF (PROF) THEN
         CALL TROUVE (NTY,'*LR0',IALIGN,LLIG,NUMC,M)
         CALL TROUVE (NTY,'*CR0',IACOLN,LCOL,NUMC,M)
      END IF
C
C - - RECUPERATION DU SECOND MEMBRE POUR LES RESIDUS
C
      CALL ANEMZO (M, 8)
      IASM   = IAB4
C
C - - RECUPERATION DU SECOND MEMBRE POUR LA RESOLUTION
C
      CALL ANEMZO (M,10)
      IASMCL = IAB4
C
C - - RECUPERATION DU VECTEUR DEPLACEMENT UNT (B-S) POUR LA RESOLUTION
C
      CALL ANEMZO (M,12)
      IAUNT  = IAB4
C
C - - RECUPERATION DES TABLEAUX DE LA S.D. CTFR DU CONTACT/FROTTEMENT
C
      CALL ANEMZO (M, 6)
C
C - - RECUPERATION DU RESIDU ET TABLEAUX DE TRAVAIL
C
      CALL READRE (5,'*RE0',IARES,NDTDL,M,NSS)
      CALL READRE (5,'*AP0',IAAP ,NDTDL,M,NSS)
      CALL READRE (5,'*C_0',IAC0 ,NDTDL,M,NSS)
      CALL READRE (5,'*RS0',IARS0,NDTDL,M,NSS)
      CALL READRE (5,'*RS1',IARS1,NDTDL,M,NSS)
      CALL READRE (5,'*Z_0',IAZ0 ,NDTDL,M,NSS)
      CALL READRE (5,'*Z_1',IAZ1 ,NDTDL,M,NSS)
      CALL READRE (5,'*V_0',IAV  ,NDTDL,M,NSS)
      CALL READRE (5,'**T0',IAW  ,NDTDL,M,NSS)
C
C - - RESOLUTION PAR GRADIENT CONJUGUE
C
      INDICE = 1
      IF (INDICE.EQ.1)  THEN
         WRITE (IW,'(//''  %% RESOLUTION PAR LA METHODE DU GRADIENT CONJ
     .UGUE NON IMPLEMENTEE...'')')
         CALL ARRET (310)
      END IF
      IF (PROF)  THEN
**         CALL GRACFP (M,M(IAMUA5),M(IAMUA4),M(IALIGN),M(IACOLN),
**     .                  M(IACTFD),M(IAUNT ),M(IASMCL),M(IASM  ),
**     .                  M(IARES ),M(IACTF6),M(IACTF7),M(IACTFA),
**     .                  M(IACTFB),M(IACTFC),M(IAAP  ),M(IAC0  ),
**     .                  M(IARS0 ),M(IARS1 ),M(IAZ0  ),M(IAZ1  ),
**     .                  M(IAV   ),M(IAW   ))
      ELSE
**         CALL GRACFM (M,M(IAMAT6),M(IAMAT4),M(IAMAT5),M(IACTFD),
**     .                  M(IAUNT ),M(IASMCL),M(IASM  ),M(IARES ),
**     .                  M(IACTF6),M(IACTF7),M(IACTFA),M(IACTFB),
**     .                  M(IACTFC),M(IAAP  ),M(IAC0  ),M(IARS0 ),
**     .                  M(IARS1 ),M(IAZ0  ),M(IAZ1  ),M(IAV   ),
**     .                  M(IAW   ))
      END IF
C
C - - TERMINAISON DU TRAVAIL
C
      CALL TUER   ('**T0',M)
      CALL TUER   ('*V_0',M)
      CALL TUER   ('*Z_1',M)
      CALL TUER   ('*Z_0',M)
      CALL TUER   ('*RS1',M)
      CALL TUER   ('*RS0',M)
      CALL TUER   ('*C_0',M)
      CALL TUER   ('*AP0',M)
      CALL TUER   ('*RE0',M)
      CALL ACABAM (M, 6,1)
      CALL ACABAM (M, 8,0)
      CALL ACABAM (M,10,0)
      CALL ACABAM (M,11,0)
      CALL ACABAM (M,12,1)
C
      IF (IMPRE.GT.0)  WRITE (IW,'(//'' FIN DU MODULE RESOGC''/1X,72(''&
     .'')/)')
        END
