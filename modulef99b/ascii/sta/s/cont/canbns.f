      SUBROUTINE CANBNS (IDNC,NTYP)
C
C***********************************************************************
C     BUT : CALCUL DE L'ORDRE EFFECTIF DU SYSTEME CONDENSE COMPTE TENU
C           DES CONDITIONS MIXTES BLOCAGES-ROTATIONS POUR LESQUELLES ON
C           ENLEVE LES EQUATIONS BLOQUEES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL         CDFROT,CDUNS,LEMKE,MIXBLR
      INTEGER         IDNC(2,NBNC),NTYP(NTDL,2)
      COMMON /CTFPAR/ NTDL,CTFPA1(6),NBNC,NBNF,CTFPA2,NBNS,CTFPA3(4)
      COMMON /CTFLOG/ CTFLO1(2),CDUNS,CTFLO2,CDFROT,CTFLO3,MIXBLR,
     .                CTFLO4(2),LEMKE,CTFLO5(5)
      COMMON /CTFINT/ IBID1,CTFIN1,NLIGA1,NBELA1,CTFIN2(7)
C
C - - ORDRE INITIAL DU SYSTEME CONDENSE
C
      NBNS   = 2*NBNC
C
C - - ELIMINATION DES EQUATIONS BLOQUEES
C
      IF (MIXBLR)  THEN
         DO 1 I=1,NBNC
         IEQF = 2*IDNC(1,I)
         IF (NTYP(IEQF,1).LT.0)  NBNS=NBNS-1
    1    CONTINUE
      END IF
C
C - - CALCUL DE NLIGA1 (NOMBRE DE LIGNE DE LA MATRICE CONDENSEE A1)
C - - ET DE NBELA1 (SON NOMBRE DE COLONNES)
C
      IF (LEMKE)  THEN
         NBNFLK = 0
         IF (CDFROT)  THEN
            NBNFLK = NBNF
            IF (CDUNS)  NBNFLK = NBNFLK/2
         END IF
         NLIGA1 = NBNS + NBNFLK + 2
         NBELA1 = NLIGA1*(NLIGA1-2)
      ELSE
         NLIGA1 = NBNS
         NBELA1 = NBNS*NBNS
      END IF
C
      END
