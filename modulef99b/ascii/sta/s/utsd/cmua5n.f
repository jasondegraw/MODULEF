      SUBROUTINE CMUA5N(NTDL,MAT4,MAT5,AMAT6,
     +                       MUA4,MUA5)
      DOUBLE PRECISION AMAT6,MUA5
      DIMENSION MAT4(NTDL+1),MAT5(*),AMAT6(*),
     +          MUA4(NTDL+1),MUA5(*)
C
      LMUA5 =  MUA4(NTDL+1)
      CALL AZEROD(1,1,LMUA5,MUA5)
      DO 1 I = 1,NTDL
        K1 = MAT4(I)+1
        K2 = MAT4(I+1)
C        PRINT 1000,I,K1,K2,MUA4(I+1),MUA4(I)
1000    FORMAT(' LIGNE',I6,' K1 K2',2I8,' MUA4',2I8)
        IMJ = (MUA4(I+1)-MUA4(I)-1)/2
        DO 2 K=K1,K2
           J = MAT5(K)
           IF(I.LE.J) THEN
           IAMUA = MUA4(J+1)+I-J
           ELSE
           IAMUA = MUA4(I+1)-IMJ+J-I
           END IF
           MUA5(IAMUA) = AMAT6(K)
C           PRINT 2000,J,K,IAMUA,MUA5(IAMUA),AMAT6(K)
2000       FORMAT(' COLONNE',I6,' K IAMUA',2I8,
     S            ' MUA5 AMAT6',2D15.6)
    2    CONTINUE
    1 CONTINUE
      RETURN
      END
