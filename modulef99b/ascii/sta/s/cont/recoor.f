      SUBROUTINE RECOOR (NTYCOO,NOP4S,NOP4D,COORD)
C
C***********************************************************************
C     BUT : RECUPERATION DES COORDONNEES DES NOEUDS EN DOUBLE PRECISION
C           DANS LE TABLEAU COORD D'IDENTIFICATEUR '*X3N'.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AOUT 1990                    :
C-----------------------------------------------------------------------
C
      REAL             NOP4S(NTDL)
      DOUBLE PRECISION COORD(NTDL),NOP4D(NTDL)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
C
      IF (NTYCOO.EQ.2)   THEN
         DO 1 I=1,NTDL
    1    COORD(I) = DBLE (NOP4S(I))
      ELSE
         CALL TRTATA (NOP4D,COORD,2*NTDL)
      END IF
C
      END
