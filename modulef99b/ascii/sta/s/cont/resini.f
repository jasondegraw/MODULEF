      SUBROUTINE RESINI (M)
C
C***********************************************************************
C     BUT : INITIALISATIONS ET CREATION DE LA S.D. B-S DES DEPLACEMENTS
C           SOLUTIONS DU PROBLEME.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AOUT 1990                    :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR4
      LOGICAL         AITKEN,CDFROT,CONDNS,LEMKE,SDEX
      INTEGER         M(*)
      REAL            BIDON(1)
      COMMON /ALB   / NEB1(14),IAB4,LB4
      COMMON /ALCTFR/ NECTF1(20),IACTF6,NECTF2(20),IACTFD,LCTFD
      COMMON /CTFPAR/ NTDL,CTFPA1(14)
      COMMON /CTFLOG/ CTFLO1(4),CDFROT,CTFLO2(2),CONDNS,CTFLO3,LEMKE,
     .                AITKEN,CTFLO4(4)
      COMMON /CTFRES/ NIRES1(21)
      COMMON /CTFROT/ ITFR,EPSFR,VALEPS(8)
      COMMON /CTFINT/ CTFIN1(2),NLIGA1,CTFIN2(7),NTEST
      COMMON /CTFEVO/ ITER,CTFEV1(9)
C
      IMPRE  = IINFO ('BAVARD')
      NDTDL  = 2*NTDL
      NTEST  = -1
      ITER   =  1
C
      CALL VTZERO (21,NIRES1)
C
C - - DETERMINATION DES VALEURS DE EPSFR DANS VALEPS
C
      IF (CDFROT .AND. .NOT.LEMKE)  THEN
         VALEPS(1) = 1.0E-02
         VALEPS(2) =  .5E-02
         VALEPS(3) = 1.0E-03
         VALEPS(4) =  .5E-03
         VALEPS(5) = 1.0E-04
         VALEPS(6) =  .5E-04
         VALEPS(7) = 1.0E-05
         VALEPS(8) =  .5E-05
         ITFR      = 1
         EPSFR     = 1.0E-02
      END IF
C
C - - INITIALISATION DE LA S.D. B-S DE NIVEAU NIBS (DEPLACEMENTS)
C
      CALL RETORN (M,12,NFBS,NIBS,SDEX)
      IF (.NOT.SDEX)  THEN
         CALL READRE (5,CHAR4 (INCANO ('B  4',NIBS,3)),IAB4,NDTDL,M,NSS)
         CALL VTZERO (NDTDL,M(IAB4))
*
         CALL BAVARD (0)
         NVEC  = -1
         ND    =  2
         NFBS0 =  0
         NTAB  =  0
         CALL COSDB  (M,NVEC,M(IAB4),BIDON,NDTDL,ND,NFBS0,NIBS,NTAB)
         CALL BAVARD (IMPRE)
         CALL ACABAM (M,12,1)
      END IF
C
C - - INITIALISATION DU VECTEUR DEL DE AITKEN
C
      IF (AITKEN)  THEN
         CALL READRE (5,'*DL0',IADEL ,NDTDL,M,NSS)
         CALL INIDEL (M(IADEL))
      END IF
C
C - - INITIALITIONS POUR LA CONDENSATION : NBNS, NLIGA1, NBELA1 ET
C - - MISE A ZERO DU VECTEUR U3 SOLUTION DU SYSTEME CONDENSE
C
      IF (CONDNS)  THEN
         CALL ANEMZO (M,6)
         CALL CANBNS (M(IACTF6),M(IACTFD))
         LU3 = NLIGA1
         IF (LEMKE)  LU3 = LU3-2
         CALL READRE (2,'*U_3',IAU3,LU3,M,NSS)
         CALL VTZERO (LU3,M(IAU3))
         CALL ACABAM (M,6,0)
      END IF
C
      END
