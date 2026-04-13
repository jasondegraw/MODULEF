      SUBROUTINE NUMATE (M,NOMATR)
C
C***********************************************************************
C     BUT : RECUPERATION DES NUMEROS DE SOUS-DOMAINES D'UN MAILLAGE
C           COMPORTANT PLUSIEURS MATERIAUX.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1990                 :
C-----------------------------------------------------------------------
C
      INTEGER         M(*),NOMATR(NMAT)
      COMMON /CTFPAR/ CTFPA1(2),NE,CTFPA2(12)
      COMMON /CTFINT/ IBID1,NMAT,CTFIN1(9)
C
      CALL RECTXN (M,6,6)
      CALL TROUVE (NTY,'*X60',IAIMAT,LX60,NUMC,M)
C
      NOMATR(1) =  M(IAIMAT)
      M(IAIMAT) = -M(IAIMAT)
      IAIMAT    =  IAIMAT-1
      DO 1 I=2,NE
      IF (M(IAIMAT+I).EQ.NOMATR(1))  M(IAIMAT+I) = - M(IAIMAT+I)
    1 CONTINUE
C
      DO 4 K=2,NMAT
      DO 2 I=2,NE
      IF (M(IAIMAT+I).GT.0)  THEN
         NOMATR(K)   =  M(IAIMAT+I)
         M(IAIMAT+I) = -M(IAIMAT+I)
         DO 3 J=I+1,NE
         IF (M(IAIMAT+J).EQ.NOMATR(K))  M(IAIMAT+J) = -M(IAIMAT+J)
    3    CONTINUE
         GOTO 4
      END IF
    2 CONTINUE
    4 CONTINUE
C
      CALL SUPTXN (M)
C
      DO 5 I=1,NMAT-1
      DO 5 J=1,NMAT-I
      L = J+1
      IF (NOMATR(J).GT.NOMATR(L))  THEN
         K         = NOMATR(J)
         NOMATR(J) = NOMATR(L)
         NOMATR(L) = K
      END IF
    5 CONTINUE
C
      END
