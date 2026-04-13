      SUBROUTINE  INVMAN(MAT,MAT1,N)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     ELLE INVERSE LA MATRICE MAT ET DONNE MAT1
C
      REAL MAT(N,N)
      REAL MAT1(N,N)
      REAL   BI,CI,YI,WI,EPS
      DIMENSION        BI(20),CI(20),ZI(20)
      INTEGER  ZI,PI,O
      DATA EPS/0.1E-30/
C
C     RECOPIE MAT DANS MAT1(N,N)
      DO 1  K=1,N,1
         DO 2  L=1,N,1
         MAT1(K,L)=MAT(K,L)
    2    CONTINUE
    1 CONTINUE
C
C     INVERSION DE MAT1 PAR LA METHODE DE GAUSS-JORDAN ET ELLIMINATION
      DO 3 K=1,N,1
         ZI(K)=K
    3 CONTINUE
      DO 4 K=1,N,1
         M=K
         YI=MAT1(K,K)
         L=K-1
         PI=K+1
         O=PI
   30    IF ( O.GT.N ) GOTO 5
         WI=MAT1(K,O)
         IF (ABS(WI).LE.ABS(YI)) GOTO 40
         M=O
         YI=WI
   40    CONTINUE
         O=O+1
         GOTO 30
    5    CONTINUE
         IF (ABS(YI).LT.EPS)GOTO 100
         DO 6 O=1,N,1
            CI(O)=MAT1(O,M)
            MAT1(O,M)=MAT1(O,K)
            MAT1(O,K)=-CI(O)/YI
            MAT1(K,O)=MAT1(K,O)/YI
            BI(O)=MAT1(K,O)
    6    CONTINUE
         MAT1(K,K)=1./YI
         O=ZI(K)
         ZI(K)=ZI(M)
         ZI(M)=O
         DO 7 M=1,N,1
            IF (M.GT.L.AND.M.LT.PI) GOTO 7
            DO 8 O=1,N,1
               IF (O.GT.L.AND.O.LT.PI)GOTO 8
               MAT1(M,O)=MAT1(M,O)-BI(O)*CI(M)
    8       CONTINUE
    7    CONTINUE
    4 CONTINUE
      DO 9 L=1,N,1
         M=ZI(L)
         O=L
   31    IF (M.EQ.O)GOTO 10
         DO  11 K=1,N,1
            WI=MAT1(O,K)
            MAT1(O,K)=MAT1(M,K)
            MAT1(M,K)=WI
   11    CONTINUE
         K=ZI(M)
         ZI(M)=ZI(O)
         ZI(O)=K
         M=K
         GOTO 31
   10    CONTINUE
    9 CONTINUE
C     --- DANS MAT1 ON A L'INVERSE DE MAT
      RETURN
  100 CONTINUE
      PRINT*,'ERREUR:MATRICE NON INVERSIBLE'
      PRINT*,('MAT(1,',J,')=',MAT(1,J),J=1,4)
      PRINT*,('MAT(2,',J,')=',MAT(2,J),J=1,4)
      PRINT*,('MAT(3,',J,')=',MAT(3,J),J=1,4)
      PRINT*,('MAT(4,',J,')=',MAT(4,J),J=1,4)
      END
