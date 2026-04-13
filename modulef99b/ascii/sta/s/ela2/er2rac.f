      SUBROUTINE ER2RAC(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SUR,LSUR,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE RAIDEUR
C  ---   SEGM2RAC  ( POUTRES U,V,TETA)
C  PARAMETRES :
C  ----------
C  SUR(1,2,3,4,5,6,7) : MODULE DE YOUNG 1,INERTIE 1 ,SECTION 1,
C                       MODULE DE YOUNG 2,INERTIE 2 ,SECTION 2,
C                       COEFFICIENT DE RAIDEUR A L ELASTICITE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : S.  FAYOLLE   -             INRIA    1985
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION X(3),Y(3),XX(2),YY(2)
      DOUBLE PRECISION SUR(*),AE(*),TAB(21),AL,COT,SOT,C2,S2,CS
      COMMON/THELA0/I,INDICS,K,L,COT,SOT,C2,S2,CS,AL,NWW(1008)
C
  100 FORMAT(//,1X,'ERREUR ER2RAC : EL=',F6.2,' CAS CHARNIERE LIBRE PAS
     + ENCORE PROGRAMME ')
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      IMPRIM = IINFO('I')
      NMMAST = 55*NBREMO
      NSTOC = 1
      IF(NOCAL-1) 1,1,2
    1 NINDI = 1
      LSUR = 7*NBREMO
      RETURN
C
    2 LSUR1 = 3*NBREMO
      XX(1) = X(1)
      XX(2) = X(2)
      YY(1) = Y(1)
      YY(2) = Y(2)
      CALL ER2POR(NOCAL,NMMAS1,NTYTA,NINDI,NSTOC,XX,YY,SUR,LSUR1,AE)
      INDICS=0
      DO 3 II=1,3
        DO 3 J=1,4
          J1 =J+6
          K=(J1*(J1-1))/2+II
          AE(K)=0.D00
    3 CONTINUE
      XX(1) = X(3)
      XX(2) = X(2)
      YY(1) = Y(3)
      YY(2) = Y(2)
      CALL ER2POR(NOCAL,NMMAS1,NTYTA,NINDI,NSTOC,XX,YY,SUR(4),LSUR1,TAB)
      INDICS=0
C
      AE(10)=AE(10)+TAB(10)
      AE(14)=AE(14)+TAB(14)
      AE(15)=AE(15)+TAB(15)
      AE(25)=TAB(19)
      AE(26)=TAB(20)
      AE(28)=TAB(21)
      AE(32)=TAB(7)
      AE(33)=TAB(11)
      AE(35)=TAB(16)
      AE(36)=TAB(1)
      AE(40)=TAB(8)
      AE(41)=TAB(12)
      AE(43)=TAB(17)
      AE(44)=TAB(2)
      AE(45)=TAB(3)
      AE(49)=TAB(9)
      AE(50)=TAB(13)
      AE(52)=TAB(18)
      AE(53)=TAB(4)
      AE(54)=TAB(5)
      AE(55)=TAB(6)
C
C    CAS CHARNIERE ELASTIQUE
C
      EL=SUR(7)
      IF ( EL .LT. 0. ) THEN
        WRITE (IMPRIM,100) EL
        STOP
      ELSE
        IF ( EL .GT. 0. ) THEN
          AE(21)=AE(21)+EL
          AE(27)=-EL
          AE(28)=AE(28)+EL
        END IF
      END IF
C
      AE(34)=0.
      AE(42)=0.
      AE(51)=0.
      END
