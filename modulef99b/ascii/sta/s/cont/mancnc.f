      SUBROUTINE MANCNC (NUREF,NOP,NELR,NPARAM,
     .                   INUMND,INUMRF,INUMR0,NBNOD)
C
C***********************************************************************
C     BUT : TROBAR, S'EXISTISSON, LOS NOSES EXTREMITATS DE ZONAS DE
C           CONTACTE QUE SON PAS REFERENCIATS DE CONTACTE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1992                 :
C-----------------------------------------------------------------------
C
      INTEGER         INUMND(2*NBZC),INUMR0(2*NBZC),INUMRF(2*NBZC),
     .                NELR(7,NEFR),NOP(3,NE),NPARAM(3,NE),NUREF(NBZC)
      COMMON /CTFPAR/ CTFPA1(2),NE,CTFPA2(2),NBZC,CTFPA3(3),NEFR,
     .                CTFPA4(5)
C
      NBNOD = 0
      DO 2 I=1,NBZC
      NUMREF = NUREF(I)
      DO 1 J=1,NEFR
      NEL = NELR(1,J)
      IF (NPARAM(3,NEL).EQ.2)  THEN
         IF (NELR(2,J).EQ.NUMREF)  THEN
            IF (NELR(5,J).NE.NUMREF)  THEN
               NBNOD         = NBNOD + 1
               INUMND(NBNOD) = NOP(1,NEL)
               INUMRF(NBNOD) = NELR(5,J)
               INUMR0(NBNOD) = NUMREF
               GOTO 1
            ELSE IF (NELR(6,J).NE.NUMREF)  THEN
               NBNOD         = NBNOD + 1
               INUMND(NBNOD) = NOP(2,NEL)
               INUMRF(NBNOD) = NELR(6,J)
               INUMR0(NBNOD) = NUMREF
               GOTO 1
            END IF
         ELSE IF (NELR(3,J).EQ.NUMREF)  THEN
            IF (NELR(6,J).NE.NUMREF)  THEN
               NBNOD         = NBNOD + 1
               INUMND(NBNOD) = NOP(2,NEL)
               INUMRF(NBNOD) = NELR(6,J)
               INUMR0(NBNOD) = NUMREF
               GOTO 1
            ELSE IF (NELR(7,J).NE.NUMREF)  THEN
               NBNOD         = NBNOD + 1
               INUMND(NBNOD) = NOP(3,NEL)
               INUMRF(NBNOD) = NELR(7,J)
               INUMR0(NBNOD) = NUMREF
               GOTO 1
            END IF
         ELSE IF (NELR(4,J).EQ.NUMREF)  THEN
            IF (NELR(7,J).NE.NUMREF)  THEN
               NBNOD         = NBNOD + 1
               INUMND(NBNOD) = NOP(3,NEL)
               INUMRF(NBNOD) = NELR(7,J)
               INUMR0(NBNOD) = NUMREF
               GOTO 1
            ELSE IF (NELR(5,J).NE.NUMREF)  THEN
               NBNOD         = NBNOD + 1
               INUMND(NBNOD) = NOP(1,NEL)
               INUMRF(NBNOD) = NELR(5,J)
               INUMR0(NBNOD) = NUMREF
               GOTO 1
            END IF
         END IF
      END IF
    1 CONTINUE
    2 CONTINUE
C
      END
