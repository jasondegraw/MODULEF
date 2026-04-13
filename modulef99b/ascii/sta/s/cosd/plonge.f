      SUBROUTINE PLONGE(IPLONG,TAE5,DTAE5,NMMAST,NBREMO,NPROV,L1,L2)
C **********************************************************************
C
C        UTILITAIRE PLONGE
C        -----------------
C
C **********************************************************************
C BUT:TRANSFORMER UNE MATRICE DIAGONALE EN UNE TRIANGULAIRE
C ---
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C ......................................................................
      DOUBLE PRECISION DTAE5
      DIMENSION TAE5(*),DTAE5(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
 1000 FORMAT(1X,130('%')/'ERREUR:S.P PLONGE:NPROV=',I5,'ET NBREMO=',I5  #F
     + /1X,130('%')/)                                                   #F
C1000 FORMAT(1X,130('%')/'ERROR:S.P PLONGE:NPROV=',I5,'AND NBREMO=',I5  #GB
C    + /1X,130('%')/)                                                   #GB
C
      LL1=L1+1
      LL2=NMMAST/NBREMO
      GOTO (1,2) ,NBREMO
    1 CONTINUE
      IF(NPROV.NE.1) GOTO 100
      DO 10 I=LL1,LL2
      TAE5(I)=0.
   10 CONTINUE
C
       GO TO (11,12,13),IPLONG
C
   11  CONTINUE
C
C  IPLONG=1    DIAG DS SYMETRIQUE
C
C
      DO 111 I=1,L1
      J1=L1-I+1
      J2=J1*(J1+1)/2
      TAE5(J2)=TAE5(J1)
      IF(J2.NE.J1) TAE5(J1)=0.
  111 CONTINUE
      GO TO 99
C
   12  CONTINUE
C
C    IPLONG=2 DIAG DS NON SYMETRIQUE
C
      DO 112 I=1,L1
         J1=L1-I+1
         J2=(J1-1)*L1+J1
         TAE5(J2)=TAE5(J1)
         IF(J2.NE.J1)TAE5(J1)=0.
  112 CONTINUE
       GO TO 99
C
   13 CONTINUE
C
C    IPLONG=3  SYM DS NON.SYM
C
C    RESTOCKER LA PARTIE SYMETRIQUE
C
      INDIC=L1
      DO 113 J=1,L2
           J1=L2-J+1
           DO 113 I=1,J1
              I1=J1-I+1
              TAE5(L2*(J1-1)+I1)=TAE5(INDIC)
              INDIC=INDIC-1
  113  CONTINUE
C
C     SYMETRISER
C
      DO 114 J=1,L2
      DO 114 I=J,L2
             TAE5(L2*(J-1)+I)=TAE5(L2*(I-1)+J)
  114 CONTINUE
      GO TO 99
    2 CONTINUE
      IF ((NPROV.NE.2) .AND. (NPROV.NE.4)) GOTO 100
      DO 20 I=LL1,LL2
      DTAE5(I)=0.D0
   20 CONTINUE
C
       GO TO (21,22,23),IPLONG
C
   21  CONTINUE
C
C  IPLONG=1    DIAG DS SYMETRIQUE
C
C
C
      DO 211 I=1,L1
      J1=L1-I+1
      J2=J1*(J1+1)/2
      DTAE5(J2)=DTAE5(J1)
      IF(J2.NE.J1) DTAE5(J1)=0.D0
  211 CONTINUE
       GO TO 99
C
   22  CONTINUE
C
C    IPLONG=2 DIAG DS NON SYMETRIQUE
C
      DO 212 I=1,L1
         J1=L1-I+1
         J2=(J1-1)*L1+J1
         DTAE5(J2)=DTAE5(J1)
         IF(J2.NE.J1)DTAE5(J1)=0.D0
  212 CONTINUE
       GO TO 99
C
   23 CONTINUE
C
C    IPLONG=3  SYM DS NON.SYM
C
C    RESTOCKER LA PARTIE SYMETRIQUE
C
      INDIC=L1
      DO 213 J=1,L2
           J1=L2-J+1
           DO 213 I=1,J1
              I1=J1-I+1
              DTAE5(L2*(J1-1)+I1)=DTAE5(INDIC)
              INDIC=INDIC-1
  213  CONTINUE
C
C     SYMETRISER
C
      DO 214 J=1,L2
      DO 214 I=J,L2
             DTAE5(L2*(J-1)+I)=DTAE5(L2*(I-1)+J)
  214 CONTINUE
   99 RETURN
  100 WRITE (IMPRIM,1000) NPROV,NBREMO
      STOP
      END
