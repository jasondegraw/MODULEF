      SUBROUTINE CLNOPD (M,XM,IA,NCGE,NDSDE,NNO,NONO,NPO,NOPOI,COORP,
     +                   NREF)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      DOUBLE PRECISION COORP
      COMMON /ALNOPO/NNN(8),IANOP2,NNNN(5),IANOP4,NNNNN(4)
      DIMENSION M(*),XM(*),NONO(*),NOPOI(*),COORP(*),NREF(*)
      DIMENSION NS(7),NF(7),NA(7),NG(7)
      DATA NS /1,2,3,4,4,6,8/
      DATA NA /0,1,3,4,6,9,12/
      DATA NF /0,0,0,0,4,5,6/
      DATA NG /1,3,6,8,14,20,26/
      NDIM=M(IANOP2)
      NCOPNP=M(IANOP2+3)
      IA4=IANOP4-1-NDIM
      NCGE=M(IA)
      IA=IA+1
      NMAE=M(IA)
      IA=IA+1
      NDSDE=M(IA)
      IA=IA+1
      NNO=M(IA)
      DO 1 I=1,NNO
      IA=IA+1
      NONO(I)=M(IA)
    1 CONTINUE
      IF (NCOPNP.EQ.1) GOTO 10
      IA=IA+1
      NPO=M(IA)
      DO 2 I=1,NPO
      IA=IA+1
      NOPOI(I)=M(IA)
    2 CONTINUE
      GOTO 20
   10 NPO=NNO
      DO 3 I=1,NPO
       NOPOI(I)=NONO(I)
    3 CONTINUE
   20 IB=0
      DO 4 I=1,NPO
       NP=NOPOI(I)*NDIM+IA4
       DO 4 J=1,NDIM
        IB=IB+1
      COORP(IB)=DBLE(XM(NP+J))
    4 CONTINUE
      DO 5 I=1,NG(NCGE)
       NREF(I)=0
    5 CONTINUE
      IA=IA+1
      IF (NMAE.EQ.0) RETURN
      IF (NCGE.GT.7) RETURN
      INING=M(IA)
      KS=NS(NCGE)
      KA=KS+NA(NCGE)
      KF=NG(NCGE)
      GOTO (30,40,50) INING
   30 K1=KA+1
      IF(K1.GT.KF) GOTO 9999
      DO 6 I=K1,KF
      IA=IA+1
      NREF(I)=M(IA)
    6 CONTINUE
   40 K1=KS+1
      IF(K1.GT.KA) GOTO 9999
      DO 7 I=K1,KA
      IA=IA+1
      NREF(I)=M(IA)
    7 CONTINUE
   50 K1=1
      IF(K1.GT.KS) GOTO 9999
      DO 8 I=1,KS
      IA=IA+1
      NREF(I)=M(IA)
    8 CONTINUE
      IA=IA+1
      RETURN
 9999 PRINT 9998,INING,NCGE
 9998 FORMAT (' IL Y A UNE INCOMPATIBILITE ENTRE LES NUMEROS DE '
     +,'REFERENCES ET LE TYPE DE L ELEMENT',/,/,' INING =',I9,/,
     +' NCGE =',I9,/,/,'STOP DANS CLNOPD',/,132('&'))
      STOP
      END
