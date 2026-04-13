      SUBROUTINE NWAMAT (AMAT4,AMAT5,AMAT6,TAB4,TAB5,TAB6,NTCOEF)
C
C***********************************************************************
C     BUT : COMPLETER LES LIGNES DE LA MATRICE DE RIGIDITE POUR UN
C           STOCKAGE MORSE DE TYPE 'NON SYMETRIQUE'.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUIN 1991                    :
C-----------------------------------------------------------------------
C
      INTEGER          AMAT4(NTDL+1),AMAT5(*),TAB4(NTDL+1),TAB5(*)
      DOUBLE PRECISION AMAT6(*),TAB6(*)
      COMMON /ALAMAT/  NEAMA1(21),LAMAT6
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
C
      TAB4(1) = 0
      IFINO   = 0
      IFINC   = 0
*
      DO 4 IEQ=1,NTDL
      NBCOEF      = AMAT4(IEQ+1)-AMAT4(IEQ)
      IDEBO       = IFINO+1
      IFINO       = IFINO+NBCOEF
      IDEBC       = IFINC+1
      IFINC       = IFINC+NBCOEF
      TAB4(IEQ+1) = TAB4(IEQ)+NBCOEF
*
      KO = IDEBO-1
      KC = IDEBC-1
      DO 1 I=1,NBCOEF-1
      TAB5(KC+I) = AMAT5(KO+I)
    1 TAB6(KC+I) = AMAT6(KO+I)
*
      IFINI  = IFINO
      DO 3 JEQ=IEQ+1,NTDL
      IDEBI  = IFINI+1
      IFINI  = IFINI+AMAT4(JEQ+1)-AMAT4(JEQ)
      NBPLUS = -1
      DO 2 I=IDEBI,IFINI
      IF (AMAT5(I).EQ.IEQ)  THEN
         NBPLUS             = NBPLUS+1
         TAB5(IFINC+NBPLUS) = JEQ
         TAB6(IFINC+NBPLUS) = AMAT6(I)
      END IF
    2 CONTINUE
      NBPLUS      = NBPLUS+1
      TAB4(IEQ+1) = TAB4(IEQ+1)+NBPLUS
      IFINC       = IFINC+NBPLUS
      TAB5(IFINC) = AMAT5(IFINO)
      TAB6(IFINC) = AMAT6(IFINO)
      NTCOEF      = NTCOEF+NBPLUS
    3 CONTINUE
      IF (NTCOEF.GT.LAMAT6)  THEN
         WRITE (IINFO ('I'),'(/'' %% ERREUR NWAMAT :''/4X,''LA DIMENSION
     . ESTIMEE DES TABLEAUX DE TRAVAIL EST INSUFFISANTE...'')')
         CALL ARRET (300)
      END IF
    4 CONTINUE
      TAB5(IFINC)  = AMAT5(IFINO)
      TAB6(IFINC)  = AMAT6(IFINO)
C
      CALL TRTATA (TAB4,AMAT4,NTDL+1)
C
      END
