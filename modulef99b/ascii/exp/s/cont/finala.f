      SUBROUTINE FINALA (M)
C
C***********************************************************************
C     BUT : RESULTATS :
C           - RESTITUTION DES DEPLACEMENTS GLOBAUX EN COORDONNEES (X,Y),
C           - CONTRAINTES ELEMENTAIRES,
C           - REACTIONS SUR LES NOEUDS BLOQUES EN C.-L.,
C           - RESIDU (N,T) FINAL ET FORCES ET DENSITES DE FORCES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUILLET 1990                 :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR4
      LOGICAL         CDUNIL
      INTEGER         M(*),NCBS(16)
      COMMON /ALCTFR/ NECTFR, NCTF0,IACTF0,LCTF0, NCTF1,IACTF1,LCTF1,
     .                        NCTF2,IACTF2,LCTF2, NCTF3,IACTF3,LCTF3,
     .                        NCTF4,IACTF4,LCTF4, NCTF5,IACTF5,LCTF5,
     .                        NCTF6,IACTF6,LCTF6, NCTF7,IACTF7,LCTF7,
     .                        NCTF8,IACTF8,LCTF8, NCTF9,IACTF9,LCTF9,
     .                        NCTFA,IACTFA,LCTFA, NCTFB,IACTFB,LCTFB,
     .                        NCTFC,IACTFC,LCTFC, NCTFD,IACTFD,LCTFD
      COMMON /ALB   / NEB   , NB0  ,IAB0  ,LB0  , NB1  ,IAB1  ,LB1  ,
     .                        NB2  ,IAB2  ,LB2   ,NB3  ,IAB3  ,LB3  ,
     .                        NB4  ,IAB4  ,LB4
      COMMON /CTFPAR/ NTDL,CTFPA1(14)
      COMMON /CTFLOG/ CTFLO1(3),CDUNIL,CTFLO2(11)
      EQUIVALENCE     (NCBS(1),NEB)
C
      IMPRE  = IINFO ('BAVARD')
      IMPRIM = IINFO ('I')
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'(1X,72(''&'')/'' FINALA : TRAITEME
     .NT DES RESULTATS''///)')
C
      NDTDL = 2*NTDL
C
C - - RECUPERATION DES S.D. CTFR ET B-S (DEPLACEMENTS (N,T))
C
      CALL ANEMZO (M, 6)
      CALL ANEMZO (M,12)
C
C - - CONSERVATION DES DEPLACEMENTS GLOBAUX UNT EN COORDONNEES (N,T),
C - - RESTITUTION  DES DEPLACEMENTS GLOBAUX UXY EN COORDONNEES (X,Y)
C
      IF (CDUNIL)  THEN
         CALL READRE (5,'*DNT',IAUNT,NDTDL,M,NSS)
         CALL TRTATA (M(IAB4),M(IAUNT),NDTDL)
         CALL CHGBMG (M(IACTF3),M(IACTF4),M(IACTF5),M(IAB4))
      END IF
      CALL IMPDEP (M(IACTF6),M(IAB4))
      CALL READRE (5,'*DXY',IAUXY,NDTDL,M,NSS)
      CALL TRTATA (M(IAB4),M(IAUXY),NDTDL)
C
C - - CALCUL DES CONTRAINTES ELEMENTAIRES
C
      CALL CONST1 (M)
C
C - - IMPRESSION DES REACTIONS SUR LES NOEUDS BLOQUES DANS LE
C - - SYSTEME GLOBAL (X,Y)
C
      IF (IMPRE.GE.10)  THEN
         CALL ANEMZO (M, 8)
         CALL ANEMZO (M, 9)
C
         CALL IMREAC (M)
C
         CALL ACABAM (M, 8,0)
         CALL ACABAM (M, 9,0)
      END IF
      CALL ACABAM (M,12,1)
C
C - - CALCUL DU RESIDU ET DES FORCES ET DENSITES DE FORCES EN
C - - REPERES (NORMALE,TANGENTE)
C
      IF (CDUNIL)  THEN
         CALL ANEMZO (M, 8)
         CALL ANEMZO (M, 9)
C
         CALL FORDEN (M)
C
         CALL ACABAM (M, 8,0)
         CALL ACABAM (M, 9,0)
      END IF
C
      CALL ACABAM (M,6,0)
C
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'(//'' FIN DU MODULE FINALA''/1X,72
     .(''&'')/)')
C
      END
