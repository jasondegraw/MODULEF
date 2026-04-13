      SUBROUTINE CMUA5S(NTDL,MAT4,MAT5,AMAT6,
     +                       MUA4,MUA5)
      DOUBLE PRECISION AMAT6,MUA5
      DIMENSION MAT4(NTDL+1),MAT5(*),AMAT6(*),
     +          MUA4(NTDL+1),MUA5(*)
C
      LMUA5 =  MAT4(NTDL+1)
      CALL AZEROD(1,1,LMUA5,MUA5)
      DO 1 I = 1,NTDL
        K1 = MAT4(I)+1
        K2 = MAT4(I+1)
        DO 2 K=K1,K2
           J = MAT5(K)
           IAMUA = MUA4(I+1)+J-I
           MUA5(IAMUA) = AMAT6(K)
    2    CONTINUE
    1 CONTINUE
      RETURN
      END
