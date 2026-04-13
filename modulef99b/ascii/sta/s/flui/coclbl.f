      SUBROUTINE COCLBL (M,CLB,NTAF,NBELF,FX,FY,NDL)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
C ======================================================================
C     IN:
C        NBELF =   NB D ARETES FRONTIERES
C        M     =   SUPER TABLEAU
C        NTAF  =   TABLEAU DE POINTEUR
C        NDL   =   TABLEAU DE POINTEUR DES DL
C                    NDL(I)=0  <=>  NOEUD I INTERNE A L''ELEMENT
C                    NDL(I)<0  <=>  NOEUD I BLOQUER -NDL(I)=NB 1 DL DE I
C                    NDL(I)>0  <=>  NOEUD I LIBRE    NDL(I)=NB 1 DL DE I
C             ________________________________________
C     OUT:
C        CLB   = CONDITIONS LIMITE BLOQUE DANS LA NOUVELLE BASE
C        NTAF  = TABLEAU DETRUIT EN PARTIR
C ======================================================================
      EXTERNAL FX,FY
      DIMENSION  M(*),CLB(*),NTAF(3,NBELF),NDL(*)
      DIMENSION  NO(9),NP(4),C(2,4),NR(8)
      COMMON /XXFLUX/ ALPHA,BETA,ALPBET
C ..................................................
C    ALPBET=ALPHA/BETA
C    ALPHA=1/6,BETA=2/3 SI Q2 OU P2
C    ALPHA=1/4,BETA=1/2 SI 4P1 (P1 ISO P2)
C ..................................................
      DO 10 I=1,NBELF
       IA=IABS(NTAF(1,I))
       CALL CLNOPD(M,M,IA,NCGE,NDSDE,NNO,NO,NPO,NP,C,NR)
       J=NTAF(2,I)
       IADJ=NTAF(3,I)
       IF(IADJ.GT.0) NTAF(1,IADJ)=-NTAF(1,IADJ)
       NA=NO(J)
       LS1=J-NPO
       LS2=MOD(LS1,NPO)+1
       NS1=NO(LS1)
       NS2=NO(LS2)
       V1=FX(C(1,LS1),C(2,LS1),NR(LS1))
       V2=FY(C(1,LS1),C(2,LS1),NR(LS1))
       W1=FX(C(1,LS2),C(2,LS2),NR(LS2))
       W2=FY(C(1,LS2),C(2,LS2),NR(LS2))
       I1=MOD(-NDL(NS1),1000000)
       CLB(I1+1)=V1
       CLB(I1+2)=V2
       I2=MOD(-NDL(NS2),1000000)
       CLB(I2+1)=W1
       CLB(I2+2)=W2
       A1=(C(1,LS1)+C(1,LS2))*.5
       A2=(C(2,LS1)+C(2,LS2))*.5
       X=FX(A1,A2,NR(J))+ALPBET*(V1+W1)
       Y=FY(A1,A2,NR(J))+ALPBET*(V2+W2)
       TX=C(1,LS2)-C(1,LS1)
       TY=C(2,LS2)-C(2,LS1)
       IF(TX) 4,2,5
    2  IF(TY) 4,3,5
    3  PRINT 1000,C,NO
 1000 FORMAT (' L ELEMENT EST DEGENERE ',/,' LES COORDONNEES DE L',
     +    ' ELEMENT SONT : ',/,4(2(1X,E12.6),/),
     +    ' LES NOEUDS DE L ELEMENT SONT : ',7(1X,I5),/
     +    ' STOP DANS LE SOUS PROGRAMME COCLBL ')
       STOP
    4  TX=-TX
       TY=-TY
    5  D=SQRT(TX*TX+TY*TY)
       B=(TX*X+TY*Y)/D
       CLB(-NDL(NA))=B
   10 CONTINUE
C
C              CALCUL DES VALEURS DES PETITS TOURBILLONS
C
      IY=0
C ......................................................................
   30 CONTINUE
      IF(IY.GE.NBELF) RETURN
      DO 35 I=1,NBELF
       IF(NTAF(1,I).GT.0) GOTO 45
   35 CONTINUE
      DO 40 I=1,NBELF
       IF(NTAF(1,I).NE.0) GOTO 45
   40 CONTINUE
C ???????????????????????????????????????????????????
      RETURN
   45 CONTINUE
      IY=IY+1
      IA=IABS(NTAF(1,I))
      NTAF(1,I)=0
      CALL CLNOPD (M,M,IA,NCGE,NDSDE,NNO,NO,NPO,NP,C,NR)
      NS=NO(NTAF(2,I)-NPO)
      F=0
      NDS=MOD(-NDL(NS),1000000)
      CLB(NDS)=F
C
C       FIN D''INITIALISATION
C ......................................................................
   50 I=NTAF(3,I)
      IF(I.EQ.0) GOTO 30
      IY=IY+1
      IA=IABS(NTAF(1,I))
      IF(IA.EQ.0) GOTO 30
      NTAF(1,I)=0
      CALL CLNOPD (M,M,IA,NCGE,NDSDE,NOO,NO,NPO,NP,C,NR)
      LA=NTAF(2,I)
      LS1=LA-NPO
      LS2=MOD(LS1,NPO)+1
      NS1=NO(LS1)
      XM=(C(1,LS1)+C(1,LS2))*.5
      YM=(C(2,LS1)+C(2,LS2))*.5
      YN=C(1,LS2)-C(1,LS1)
      XN=C(2,LS1)-C(2,LS2)
C
C    CALCULE DU   FLUX
C
      FLUX=XN*(ALPHA*(FX(C(1,LS1),C(2,LS1),NR(LS1))+
     +                FX(C(1,LS2),C(2,LS2),NR(LS2)))+
     +         BETA*  FX(XM,YM,NR(LA)))+
     +     YN*(ALPHA*(FY(C(1,LS1),C(2,LS1),NR(LS1))+
     +                FY(C(1,LS2),C(2,LS2),NR(LS2)))+
     +         BETA*  FY(XM,YM,NR(LA)))
      F=FLUX+F
      NDS=MOD(-NDL(NS1),1000000)
      CLB(NDS)=F
      GOTO 50
      END
