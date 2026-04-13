      SUBROUTINE NOREFE (M,MNNO,MNMAE,IMAT,NREF,NOP,NELR,NPARAM)
C
C***********************************************************************
C     BUT : LECTURE DU TABLEAU NOP5 D'UNE S.D. NOPO :
C           DETERMINATION DES TABLEAUX NREF, NOP, NELR, NPARAM, IMAT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1990                 :
C-----------------------------------------------------------------------
C
      INTEGER         M(*),IMAT(NE),NELR(MNMAE,*),NOP(MNNO,NE),NOPOI(1),
     .                     NPARAM(3,NE),NREF(NOE)
      COMMON /ALNOPO/ NENOPO, NNOP0,IANOP0,LNOP0, NNOP1,IANOP1,LNOP1,
     .                        NNOP2,IANOP2,LNOP2, NNOP3,IANOP3,LNOP3,
     .                        NNOP4,IANOP4,LNOP4, NNOP5,IANOP5,LNOP5
      COMMON /CTFPAR/ CTFPA1,NOE,NE,CTFPA2(6),NEFR,CTFPA3(5)
C
      CALL VTZERO (NOE       ,NREF)
      CALL VTZERO (MNMAE*NEFR,NELR)
      NCOPNP = M(IANOP2+3)
C
      IA   = IANOP5
      NCOL = 1
C
      DO 2 IELE=1,NE
*
      CALL LINOPO (M,IA,NCOPNP,NCGE,NMAE,NDSDE,NNO,NOP(1,IELE),
     .                            NPO,NOPOI,INING,NELR(1,NCOL))
*
      IMAT(IELE) = NDSDE
*
      IF (NMAE.GT.0)  THEN
         NELR(1,NCOL) = IELE
         IDEC         = 1
         IF (INING.EQ.2)  IDEC = IDEC+NCGE
         DO 1 I=1,NCGE
    1    NREF(NOP(I,IELE)) = NELR(IDEC+I,NCOL)
         NCOL              = NCOL+1
      END IF
*
      NPARAM(1,IELE) = NMAE
      NPARAM(2,IELE) = NNO
      NPARAM(3,IELE) = INING
    2 CONTINUE
C
      END
