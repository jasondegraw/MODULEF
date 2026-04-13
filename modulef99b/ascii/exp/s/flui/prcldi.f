      SUBROUTINE PRCLDI (M,NTAF,NBELF,NDL,NI,NB)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
C ======================================================================
C      OUT: NTAF ,NBELF   ( NB D''ARETES FRONTIERES ),NDL ,
C      NI (DIMENSION DU SYSTEME A RESOUDRE),NB (NB INCONNUE BLOQUER)
C ======================================================================
      DIMENSION  M(*),NTAF(3,*),NONO(9),NOPOI(4),COORP(2,4)
      DIMENSION  NREF(8),NDL(*)
      COMMON /ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,
     +                      NNOP1,IANOP1,LNOP1,
     +                      NNOP2,IANOP2,LNOP2,
     +                      NNOP3,IANOP3,LNOP3,
     +                      NNOP4,IANOP4,LNOP4,
     +                      NNOP5,IANOP5,LNOP5
      NE=M(IANOP2+4)
      NOE=M(IANOP2+14)
      IA=IANOP5
      NBELF=0
      DO 10 INOE=1,NOE
   10  NDL(INOE)=0
      DO 30 IE=1,NE
       IBE=IA
       CALL CLNOPD (M,M,IA,NCGE,NDSDE,NNO,NONO,NPO,NOPOI,COORP,
     +             NREF)
       JA=NPO+1
       JB=NPO+NPO
       DO 20 I=JA,JB
        IF(NREF(I).EQ.0) GOTO 20
        NBELF=NBELF+1
        NTAF(1,NBELF)=IBE
        NTAF(2,NBELF)=I
        NTAF(3,NBELF)=NONO(I-NPO)
        NDL(NONO(MOD(I,NPO)+1))=NBELF
   20  CONTINUE
   30 CONTINUE
      IOP=NBELF
      DO 40 I=1,NBELF
       IA=NDL(NTAF(3,I))
       IF(IA.LE.0) GOTO 40
         IOP=IOP-1
         NTAF(1,IA)=-NTAF(1,IA)
   40 CONTINUE
      PRINT 1040,IOP
 1040 FORMAT('NOMBRE DE COMPOSANTES CONNEXE OUVERTE =',I11)
      ICCFR=-1
   50 CONTINUE
      ICCFR=ICCFR+1
      IF(IOP.LE.0) GOTO 70
      IOP=IOP-1
      DO 60 I=1,NBELF
       IA=I
       IF(NTAF(1,IA).GT.0) GOTO 90
   60 CONTINUE
      PRINT 1060,IOP
 1060 FORMAT(//' PRCLDI : PROBLEME LE NOMBRE COMPOSANTES CONNEXE ',
     +' OUVERTE EST FAUX ',I11,' STOP '//)
      CALL ARRET(85)
      STOP
   70 CONTINUE
      DO 80 I=1,NBELF
       IA=I
       IF(NTAF(2,IA).GT.0) GOTO 100
   80 CONTINUE
      PRINT 1080,ICCFR
 1080 FORMAT(' LE NB DE COMPOSANTES CONNEXE DE LA FRONTIERE REFERENCE ='
     +,I11)
      ICCFR=ICCFR-1
      GOTO 110
   90 CONTINUE
      I5=NTAF(1,IA)
      NTAF(1,IA)=-I5
      CALL CLNOPD (M,M,I5,NCGE,NDSDE,NNO,NONO,NPO,NOPOI,COORP,
     +             NREF)
      I=NTAF(2,IA)
      ISP=NONO(MOD(I,NPO)+1)
      NDL(ISP)=ICCFR*1000000
  100 CONTINUE
      NTAF(2,IA)=-NTAF(2,IA)
      IS=NTAF(3,IA)
      NTAF(3,IA)=NDL(IS)
      IA=NDL(IS)
      NDL(IS)=ICCFR*1000000
      IF(IA.LE.0.OR.NTAF(2,IA).LE.0) GOTO 50
      GOTO 100
  110 CONTINUE
      DO 120 I=1,NBELF
       NTAF(1,I)=-NTAF(1,I)
       NTAF(2,I)=-NTAF(2,I)
  120 CONTINUE
      IA=IANOP5
      DO 170  IE=1,NE
      CALL CLNOPD (M,M,IA,NCGE,NDSDE,NOO,NONO,NPO,NOPOI,COORP,
     +            NREF)
      DO 160 I=1,NPO
       IF(NREF(I).NE.0) GOTO 130
        NDL(NONO(I))=3
       GOTO 140
  130   IS=NONO(I)
        IF(NDL(IS).GE.1000000) NDL(IS)=-3-NDL(IS)
        IF(NDL(IS).GE.-1000000) NDL(IS)=-3
  140   INPO=I+NPO
       IF(NREF(INPO).NE.0) GOTO 150
        NDL(NONO(INPO))=1
       GOTO 160
  150    NDL(NONO(INPO))=-1
  160  CONTINUE
       IF(NNO.EQ.9) NDL(NONO(9))=0
  170 CONTINUE
      NI=1
      NB=-1
      DO 200 I=1,NOE
      NDLI=NDL(I)
       IF(NDLI) 180,200,190
  180 KCCF=MAX(-NDLI-3,0)
      NDLI=NDLI+KCCF
      NDL(I)=NB-KCCF
      NB=NB+NDLI
      GOTO 200
  190 NDL(I)=NI
      NI=NI+NDLI
  200 CONTINUE
      NB=-NB-1
      NI=NI-1+ICCFR
      END
