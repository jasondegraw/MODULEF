      SUBROUTINE MUA2PD(NTDL,MEMEPR,ALFA1,NPROF1,MU1,A1,
     +                              ALFA2,NPROF2,MU2,A2, MU3,A3)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : FORMER A3 COMBINAISON LINEAIRE DES MATRICES A1 ET A2
C  ---   A3 = ALFA1 * A1 + ALFA2 * A2  MATRICES STOCKEES PROFIL
C       A1 EST SYMETRIQUE OU DIAGONALE OU NON SYMETRIQUE
C       A2 EST SYMETRIQUE OU DIAGONALE OU NON SYMETRIQUE
C       A3 EST DU TYPE RESULTANT DE LA COMBINAISON LINEAIRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES : VOIR MUA2PR  BIBLIOTHEQUE RESR
C  ----------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 PARIS  ET IRIA OCTOBRE 1979
C  ....................................................................
      DOUBLE PRECISION ALFA1,ALFA2,A1,A2,A3
      DIMENSION MU1(*),A1(*),MU2(*),A2(*),MU3(*),A3(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    4 FORMAT(' %% ERREUR MUA2PD : MEME PROFIL MEMEPR ',I5,
     +' MAIS A1 A',I9,' VARIABLES '/' A2',I9,' ET CODE NPROF1 ET 2 : ',
     +  2I4/)
C
      NTDL1 = NTDL + 1
      IF(NPROF1.NE.0 .OR. NPROF2.NE.0) GOTO 1
C
C     A1 ET A2 SONT DIAGONALES
C     ------------------------
      CALL CL2VED(NTDL,ALFA1,A1,ALFA2,A2, A3)
      GOTO 1000
C
    1 IF(MEMEPR.EQ.0) GOTO 2
C
C     A1 ET A2 ONT MEME PROFIL
C     ------------------------
      IF(MU1(NTDL1) .EQ. MU2(NTDL1) .AND. NPROF1 .EQ. NPROF2) GOTO 3
      WRITE (IMPRIM,4) MEMEPR,MU1(NTDL1),MU2(NTDL1),NPROF1,NPROF2
      STOP
C
    3 CALL CL2VED(MU1(NTDL1),ALFA1,A1,ALFA2,A2, A3)
      GOTO 1000
C
C     A1 ET A2 N ONT PAS MEME PROFIL
C     ------------------------------
    2 IF(NPROF1 .NE. NPROF2) GOTO 9
      IF(NPROF1 .LT. 0) GOTO 5
C
C     A1 ET A2 SONT SYMETRIQUES
C     ------------------------
      CALL A2SPD(NTDL,ALFA1,MU1,A1,ALFA2,MU2,A2,MU3,A3)
      GOTO 1000
C
C     A1 ET A2 NON SYMETRIQUES
C     ------------------------
    5 CALL A2NSPD(NTDL,ALFA1,MU1,A1,ALFA2,MU2,A2,MU3,A3)
      GOTO 1000
    9 IF (NPROF1 .NE. 0 .AND. NPROF2 .NE. 0) GOTO 6
      IF(NPROF2 .EQ. 0) GOTO 7
C
C     A1 EST DIAGONALE A2 EST NON DIAGONALE
C     -------------------------------------
      CALL A2DPD (NTDL,ALFA1,MU1,A1,ALFA2,MU2,A2,MU3,A3)
      GOTO 1000
C
C     A2 EST DIAGONALE A1 EST NON DIAGONALE
C     -------------------------------------
    7 CALL A2DPD (NTDL,ALFA2,MU2,A2,ALFA1,MU1,A1, MU3,A3)
      GOTO 1000
C
    6 IF(NPROF2 .LT. 0) GOTO 8
C
C     A1 NON SYMETRIQUE A2 SYMETRIQUE
C     -------------------------------
      CALL A2NSSD(NTDL,ALFA1,MU1,A1,ALFA2,MU2,A2,MU3,A3)
      GOTO 1000
C
C     A2 NON SYMETRIQUE A1 SYMETRIQUE
C     -------------------------------
    8 CALL A2NSSD(NTDL,ALFA2,MU2,A2,ALFA1,MU1,A1,MU3,A3)
 1000 RETURN
      END
