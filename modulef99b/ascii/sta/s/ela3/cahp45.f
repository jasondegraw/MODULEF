      SUBROUTINE CAHP45(NC1,NC2,NDSM,NTYPU1,U1,B1,B2,U,DEPL,NONO,KNOE)
      DOUBLE PRECISION DEPL,U1,B1,B2,U
      DIMENSION DEPL(NDSM,*),U1(*),B1(*),B2(NDSM,*),NONO(*),U(NDSM,*)
       NC=NC2/3
      DO1 N=1,NDSM
      KN=KNOE
                  DO2 I=1,NC1
                  DEPL(N,KN)=0.D0
                  K=I
                             DO3 J=1,NC
                             DO 4 JJ=1,3
                             NODL=3*(NONO(J)-1)+JJ
                             DEPL(N,KN)=DEPL(N,KN)+B1(K)*U(N,NODL)
                             K=K+NC1
    4                        CONTINUE
    3                        CONTINUE
                  DEPL(N,KN)=DEPL(N,KN)+B2(N,I)
                  KN=KN+1
    2             CONTINUE
    1 CONTINUE
      IF(NTYPU1.EQ.0) RETURN
      LA=NC1*(NC1+1)/2
      CALL RCHLOC(U1,DEPL(1,KNOE),NC1,LA,NDSM)
      END
