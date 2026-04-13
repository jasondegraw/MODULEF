      SUBROUTINE REFEB4 (M,LISREF,LOXN,DF,SM)
C
C***********************************************************************
C     BUT : CALCUL DU SECOND MEMBRE SM A PARTIR DES DENSITES LINEIQUES
C           DE FORCES DONNEES PAR REFERENCES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AVRIL 1990                   :
C-----------------------------------------------------------------------
C
      CHARACTER*4      CHAR4
      LOGICAL          AXISYM,LOXN(NBFRON)
      INTEGER          M(*),LISREF(NBFRON),NBORD(2),ZONE
      REAL             DF(2*NBFRON)
      DOUBLE PRECISION COOEXT(4),SM(NTDL)
      COMMON /CTFPAR/  NTDL,NOE,NE,CTFPA1(6),NEFR,CTFPA2(4),NIVGRI
      COMMON /CTFLOG/  CTFLO1,AXISYM,CTFLO2(13)
      COMMON /CTFINT/  IBID1,CTFIN1(7),NBFRON,CTFIN2(2)
C
      MNNO  =  3
      MNMAE =  7
      CALL RECTXN (M,1,5)
      CALL READRE (1,CHAR4 (INCANO ('*X1 ',NIVGRI,4)),IANREF, NOE,M,NSS)
      CALL READRE (1,CHAR4 (INCANO ('*X2 ',NIVGRI,4)),IANOP ,3*NE,M,NSS)
      CALL READRE (5,CHAR4 (INCANO ('*X3 ',NIVGRI,4)),IACOOR,2*NTDL,
     .                                                            M,NSS)
      CALL READRE (1,CHAR4 (INCANO ('*X4 ',NIVGRI,4)),IANELR,MNMAE*NEFR,
     .                                                            M,NSS)
      CALL READRE (1,CHAR4 (INCANO ('*X5 ',NIVGRI,4)),IANPAR,3*NE,M,NSS)
      CALL READRE (1,'**P3',IAGAMA,  2*NEFR,M,NSS)
      CALL READRE (5,'**P4',IACOOL,  8*NEFR,M,NSS)
C
      IADF  = -1
      DO 1 ZONE=1,NBFRON
*
      CALL RECCHR (LISREF(ZONE),MNMAE,MNNO,M(IACOOR),M(IANREF),
     .             M(IANOP ),M(IANELR),M(IANPAR),M(IAGAMA),M(IACOOL),
     .             COOEXT,NBORD,NBNDCH)
C
      IADF = IADF+2
      IF (AXISYM)  THEN
         CALL CHREVO (NBNDCH,M(IACOOR),M(IAGAMA),M(IACOOL),COOEXT,
     .                NBORD ,LOXN(ZONE),DF(IADF),SM)
      ELSE
         CALL CHELPL (NBNDCH,M(IACOOR),M(IAGAMA),M(IACOOL),COOEXT,
     .                NBORD ,LOXN(ZONE),DF(IADF),SM)
      END IF
    1 CONTINUE
      CALL TUER   ('**P3',M)
      CALL TUER   ('**P4',M)
      CALL SUPTXN (M)
C
      END
