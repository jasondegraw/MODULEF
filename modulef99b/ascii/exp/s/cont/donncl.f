      SUBROUTINE DONNCL (M)
C
C***********************************************************************
C     BUT : LECTURE DES DONNEES DECRIVANT LES CONDITIONS AUX LIMITES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      LOGICAL          CLIMNN
      INTEGER          M(*)
      COMMON /CTFPAR/  CTFPA1(11),VTG,CTFPA2(3)
      COMMON /CTFLOG/  CTFLO1(14),CLIMNN
      COMMON /CTFINT/  IBID1,CTFIN1,NDSR,CTFIN2(6),NBCLRF,NBNDBL
      COMMON /CTFMMG/  IBID2,CTFMM1(6),NBRFX,NBRFY,NTYPE,NBFR
C
C - - LECTURE DES DONNEES PAR REFERENCES
C
      CALL LIBENT (NBRFX)
      CALL LIBENT (NBRFY)
      IF (NBRFX.LT.0)  NBRFX = 0
      IF (NBRFY.LT.0)  NBRFY = 0
*
      NBFR = NBRFX + NBRFY
      CALL READRE (1,'=NOF',IANOFR,2*NBFR,M,NSS)
C
      IF (NBRFX.GT.0)  THEN
         DO 1 I=1,NBRFX
         CALL LIBENT (NUREF)
         CALL RMNOFR (I,NUREF,1,M(IANOFR))
    1    CONTINUE
      END IF
      IF (NBRFY.GT.0)  THEN
         DO 2 I=1,NBRFY
         CALL LIBENT (NUREF)
         CALL RMNOFR (NBRFX+I,NUREF,2,M(IANOFR))
    2    CONTINUE
      END IF
C
      CALL LIBRSP (VTG)
      CALL LIBLOG (CLIMNN)
C
      NBCLRF = 0
      IF (CLIMNN)  THEN
         CALL LIBENT (NBCLRF)
         IF (NBCLRF.GT.0)  THEN
            CALL TYPMOT (NTYPE,NBREMO)
            CALL READRE (NTYPE,'=VAL',IAVAL ,NBREMO*NBFR,M,NSS)
            CALL VTZERO (NBREMO*NBFR,M(IAVAL))
*
            DO 3 I=1,NBCLRF
            CALL LIBENT (NUREF)
            CALL RECOXY (NUREF,M(IANOFR),IDLX,IDLY)
            VBDL1 = 0.
            VBDL2 = 0.
            IF (IDLX.EQ.1)  CALL LIBRSP (VBDL1)
            IF (IDLY.EQ.1)  CALL LIBRSP (VBDL2)
            CALL REMVAL (NUREF,VBDL1,VBDL2,M(IANOFR),M(IAVAL),M(IAVAL))
    3       CONTINUE
         END IF
      END IF
C
C - - LECTURE DES DONNEES COMPLEMENTAIRES PAR NOEUDS ISOLES
C
      NBNDBL = 0
      INDIC  = 0
      IF (CLIMNN)  THEN
         CALL LIBENT (NBNDBL)
         IF (NBNDBL.GT.0)  THEN
            CALL READRE (    1,'=:TN',IANUND,4*NBNDBL,M,NSS)
            CALL READRE (NTYPE,'=:TV',IAVALN,4*NBNDBL,M,NSS)
            DO 4 I=1,NBNDBL
            CALL LIBENT (NUNOD )
            CALL LIBENT (IDL   )
            CALL LIBRSP (VALEUR)
            CALL REMNOD (I,NUNOD,IDL,VALEUR,M(IANUND),M(IAVALN),
     .                                                M(IAVALN),INDIC)
    4       CONTINUE
         END IF
      END IF
C
      IF (NBCLRF.LE.0 .AND. INDIC.EQ.0)  CLIMNN = .FALSE.
C
      END
