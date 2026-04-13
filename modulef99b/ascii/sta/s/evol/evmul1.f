      SUBROUTINE EVMUL1(M,NQ,MOD,LMOD,DT,T,INDF,F,CF,UM,CM,UK,CK,LR,R,
     +   FONINT,TEMPS)
C  .................................................................
C  SUBOUTINE EVMUL1
C  .................................................................
C   BUT :  CALCUL DU SECOND MEMBRE DU SYSTEME AU TEMPS TN. LA MATRICE
C          DE MASSE EST CONSTANTE .VALIDITE 1IER ORDRE,2ND ORDRE AVEC
C          OU SANS DAMPING.
C          METHODE MULTIPAS A NQ PAS.MOD ET LMOD GERENT LA CONGRUENCE
C          (POSITION ET LONGUEUR MAXI)
C  .................................................................
C  P.L. GEORGE . INRIA   OCTOBRE 1980
C  .................................................................
      DIMENSION M(*),F(*),UM(*),UK(*),CF(*),CM(*),CK(*),R(*)
      LOGICAL FONINT
      EXTERNAL TEMPS
      NQ1=NQ-1
      UN=1.
      ZERO=0.
      MOD=MOD+1
      IF (MOD.GT.LMOD) MOD=1
      DO 1 K=1,LR
      R(K)=0.000
    1 CONTINUE
      BET=0.000
C
C  CONTRIBUTION DES SECONDS MEMBRES
C
      IF (INDF.EQ.0) GO TO 3
      JFM=MOD
      DO 2 K=1,NQ
      JF=1+(JFM-1)*LR
      ALF=CF(K)
      CALL CL2TBR(LR,ALF,F(JF),UN,R,R)
      JFM=JFM+1
      IF (JFM.GT.LMOD) JFM=1
    2 CONTINUE
      GO TO 5
    3 CONTINUE
      DO 4 K=1,NQ
      ALF=CF(K)
      TT=T-(NQ-K)*DT
      IF (FONINT) THEN
         BET=BET+ALF*TEMP1(M,TT)
      ELSE
         BET=BET+ALF*TEMPS(TT)
      END IF
    4 CONTINUE
      CALL CL2TBR(LR,BET,F,ZERO,F,R)
    5 CONTINUE
C
C  CONTRIBUTION DE M*UN+I
C
      JMM=MOD
      DO 6 K=1,NQ1
      JM=1+(JMM-1)*LR
      ALF=-CM(K)
      CALL CL2TBR(LR,ALF,UM(JM),UN,R,R)
      JMM=JMM+1
      IF (JMM.GT.LMOD) JMM=1
    6 CONTINUE
C
C  CONTRIBUTION DE K*UN+I OU KN+I*UN+I
C
      JKM=MOD
      DO 7 K=1,NQ1
      JK=1+(JKM-1)*LR
      ALF=-CK(K)
      CALL CL2TBR(LR,ALF,UK(JK),UN,R,R)
      JKM=JKM+1
      IF (JKM.GT.LMOD) JKM=1
    7 CONTINUE
C
C  DANS R,LONGUEUR LR ON A LE SECOND MEMBRE
C
      END
