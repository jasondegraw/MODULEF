      SUBROUTINE AFQ2D0 (M,F,NPI,NDL,MU,A,B,NI,NBELPF,CLB,ALPHA,BETA)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
C ----------------------------------------------------------------------
C     IN:
C        M        SUPER TABLEAU
C        F        FORMULE INTEGRATION
C        NDL(I)   NUMERO DU PREMIER DL DU NOEUD I
C        MU       POINTEUR DU PROFILE DE A
C        NI       NOMBRE INCONNUE
C        NBELPF   TAILLE DE LA MATRICE A STOKER
C        CLB      CONDITIONS LIMITES BLOQUER
C
C     OUT:
C        A        MATRICE STOKER SOUS FORME PROFILE
C                    A(U,V)= ALPHA (U,V) + BETA (GRAD U ,GRAD V)
C        B        CONTRIBUTION DES CONDITIONS LIMITES SUR LE SECOND
C                   MEMBRE
C ----------------------------------------------------------------------
      DIMENSION M(*),F(31,NPI),MU(0:NI),B(NI),A(NBELPF),NDL(*),CLB(*)
      DIMENSION NO(9),NP(4),NR(9),NUM(2,16),C(2,4)
      DIMENSION AA(136),D(16,4,9),DJ(9),VX(16,9),VY(16,9)
      COMMON /ALNOPO/ NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1
     +                      ,NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3
     +                      ,NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      NE=M(IANOP2+4)
      IA=IANOP5
      DO 1 I=1,NBELPF
    1  A(I)=0.
      DO 2 I=1,NI
    2  B(I)=0.
      BETA2=2.D0*BETA
      DO 100 IE=1,NE
       CALL CLNOPD (M,M,IA,NCGE,NDSDE,NNO,NO,NPO,NP,C,NR)
C ======================================================================
C                        CONSTRUCTION DE LA MATRICE LOCALE
C ======================================================================
       CALL Q2DIV0 (C,F,NPI,D,DJ,VX,VY)
       DO 5 I=1,136
    5   AA(I)=0.
       DO 10 IP=1,NPI
        BET = BETA2 *F(3,IP)/DJ(IP)
        ALP = ALPHA*F(3,IP)*DJ(IP)
        IB=0
        DO 10 I=1,16
         E12=(D(I,2,IP)+D(I,3,IP))*.5D0
         D(I,2,IP)=E12
         D(I,3,IP)=E12
         DO 10 J=1,I
          IB=IB+1
         AA(IB)=AA(IB)+( D(I,1,IP)*D(J,1,IP)+D(I,2,IP)*D(J,2,IP)
     +                 + D(I,3,IP)*D(J,3,IP)+D(I,4,IP)*D(J,4,IP) )*BET
     +         +       ( VX(I,IP)*VX(J,IP) + VY(I,IP)*VY(J,IP)   )*ALP
   10     CONTINUE
C ======================================================================
C                        CONSTRUCTION DE NUM
      DO 50 I=1,16
   50 NUM(2,I)=0
      DO 65 I=1,4
       II=I*3-2
       K=NDL(NO(I))
       IF(K) 61,62,63
   61  KCCF=-K/1000000
       K=K+1000000*KCCF
       IF(KCCF.GT.0) NUM(2,II)=NI-KCCF+1
       NUM(1,II)=K
       NUM(1,II+1)=K-1
       NUM(1,II+2)=K-2
       GOTO 65
   62  NUM(1,II)=0
       NUM(1,II+1)=0
       NUM(1,II+2)=0
       GOTO 65
   63  NUM(1,II)=K
       NUM(1,II+1)=K+1
       NUM(1,II+2)=K+2
   65  CONTINUE
       DO 67 I=5,8
   67   NUM(1,I+8)=NDL(NO(I))
C ----------------------------------------------------------------------
C                       FIN DE LA CONSTRUCTION DE NUM
C ----------------------------------------------------------------------
C                ++++++++++ DEBUT DE L'ASSEMBLAGE DE A ET DE B +++++++++
C ----------------------------------------------------------------------
       IB=0
       DO 90 I=1,16
        DO 85 J=1,I
         IB=IB+1
         DO 81 KI=1,2
          MI=NUM(KI,I)
          IF(MI.EQ.0) GOTO 81
          DO 80 KJ=1,2
           MJ=NUM(KJ,J)
           IF(MJ.EQ.0) GOTO 80
           IF(MI.GT.0) GOTO 72
           IF(MJ.LE.0) GOTO 80
            B(MJ)=B(MJ)-CLB(-MI)*AA(IB)
           GOTO 80
   72      IF(MJ.GT.0) GOTO 73
            B(MI)=B(MI)-CLB(-MJ)*AA(IB)
           GOTO 80
   73      IF(MI.LE.MJ) GOTO 74
            LL=MU(MI)-MI+MJ
           GOTO 75
   74      IF(MI.EQ.MJ.AND.I.NE.J) GOTO 76
            LL=MU(MJ)-MJ+MI
   75       A(LL)=A(LL)+AA(IB)
           GOTO 80
   76       LL=MU(MJ)
            A(LL)=A(LL)+AA(IB)+AA(IB)
   80     CONTINUE
   81    CONTINUE
   85   CONTINUE
   90  CONTINUE
  100 CONTINUE
      END
