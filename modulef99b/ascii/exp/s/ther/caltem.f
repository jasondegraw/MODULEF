      SUBROUTINE CALTEM(NC1,NC2,NDSM,NTYPU1,U1,B1,B2,U,TEMP,NONO,KNOE)
      DOUBLE PRECISION TEMP,U1,B1,B2,U
      DIMENSION TEMP(NDSM,*),U1(*),B1(*),B2(NDSM,*),NONO(*),U(NDSM,*)
      DO1 N=1,NDSM
      KN=KNOE
                  DO2 I=1,NC1
                  TEMP(N,KN)=0.D0
                  K=I
                             DO3 J=1,NC2
                             TEMP(N,KN)=TEMP(N,KN)+B1(K)*U(N,NONO(J))
                             K=K+NC1
    3                        CONTINUE
                  TEMP(N,KN)=TEMP(N,KN)+B2(N,I)
                  KN=KN+1
    2             CONTINUE
    1 CONTINUE
      IF(NTYPU1.EQ.0) RETURN
      LA=NC1*(NC1+1)/2
      CALL RCHLOC(U1,TEMP(1,KNOE),NC1,LA,NDSM)
      END
