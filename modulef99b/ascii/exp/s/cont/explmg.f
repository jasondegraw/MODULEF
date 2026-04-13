      SUBROUTINE EXPLMG (M,ITRAV,MNNO,MNMAE,MNPO)
C
C***********************************************************************
C     BUT : DETERMINATION DES VALEURS MAXIMALES DES PARAMETRES :
C           NNO, NMAE, NPO ET NEFR,
C           DANS LE TABLEAU NOP5 D'UNE S.D. NOPO BIDIMENSIONNELLE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1990                 :
C-----------------------------------------------------------------------
C
      INTEGER         ITRAV(*),M(*)
      COMMON /ALNOPO/ NENOPO, NNOP0,IANOP0,LNOP0, NNOP1,IANOP1,LNOP1,
     .                        NNOP2,IANOP2,LNOP2, NNOP3,IANOP3,LNOP3,
     .                        NNOP4,IANOP4,LNOP4, NNOP5,IANOP5,LNOP5
      COMMON /CTFPAR/ CTFPA1(2),NE,CTFPA2(6),NEFR,CTFPA3(5)
      COMMON /CTFINT/ IBID1,NMAT,CTFIN1(9)
C
      IA     = IANOP5
      NMAT   = M(IANOP2+2)
      NCOPNP = M(IANOP2+3)
      MNNO   = 0
      MNMAE  = 0
      MNPO   = 0
      NEFR   = 0
C
      DO 1 IELE=1,NE
*
      CALL LINOPO (M,IA,NCOPNP,NCGE,NMAE,NDSDE,NNO,ITRAV,NPO,ITRAV,
     .             INING,ITRAV)
*
      IF (NNO.GT.MNNO)  MNNO = NNO
      IF (NMAE.GT.0)  THEN
         NEFR = NEFR+1
         IF (NMAE.GT.MNMAE)  MNMAE = NMAE
      END IF
      IF (NCOPNP.EQ.0)  THEN
         IF (NPO.GT.MNPO)  MNPO = NPO
      END IF
    1 CONTINUE
C
      END
