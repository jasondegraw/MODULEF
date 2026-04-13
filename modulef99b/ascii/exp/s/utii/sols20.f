      SUBROUTINE SOLS20(A,N,F,U,IER,EPS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RESOUDRE UN SYSTEME N*N ( N = 20 AU MAXIMUM )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION A(N,N),F(N),U(N),IP(20),IQ(20),C(20),B(20)
  100 FORMAT(' %% ERREUR SOLS20 : DIMENSION DE LA MATRICE > 20 ')
  101 FORMAT(' %% ERROR SOLS20 : SIZE OF THE MATRIX > 20 ')
C
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
      IF ( N .GT. 20 ) THEN
         IF ( ILANG .EQ. 1 ) THEN
            WRITE (IMPRIM,101)
         ELSE
            WRITE (IMPRIM,100)
         END IF
         STOP
      END IF
C     ---  INVERSION DE LA MATRICE PAR GAUSS
      DO 16 K=1,N
         PIVOT = 0.
         DO 4 I=K,N
            DO 4 J=K,N
               IF(ABS(A(I,J))-ABS(PIVOT)) 4,4,3
    3          PIVOT = A(I,J)
               IP(K) = I
               IQ(K) = J
    4    CONTINUE
         IF(ABS(PIVOT)-EPS) 27,27,5
    5    IF(IP(K)-K) 6,8,6
    6    DO 7 J=1,N
            Z = A(IP(K),J)
            A(IP(K),J) = A(K,J)
    7    A(K,J) = Z
    8    IF(IQ(K)-K) 9,11,9
    9    DO 10 I=1,N
            Z = A(I,IQ(K))
            A(I,IQ(K)) = A(I,K)
   10    A(I,K) = Z
   11    DO 15 J=1,N
            IF(J-K) 13,12,13
   12       B(J) = 1. / PIVOT
            C(J) = 1.
            GO TO 14
   13       B(J) = -A(K,J)/PIVOT
            C(J) = A(J,K)
   14       A(K,J) = 0.
   15    A(J,K) = 0.
         DO 17 I=1,N
            DO 17 J=1,N
   17    A(I,J) = A(I,J)+C(I)*B(J)
   16 CONTINUE
      DO 25 KIP=1,N
         K = N+1-KIP
         IF(IP(K)-K)18,20,18
   18    DO 19 I=1,N
            Z = A(I,IP(K))
            A(I,IP(K)) = A(I,K)
   19    A(I,K) = Z
   20    IF(IQ(K)-K)21,25,21
   21    DO 22 J=1,N
            Z = A(IQ(K),J)
            A(IQ(K),J) = A(K,J)
   22    A(K,J) = Z
   25 CONTINUE
      IER = 0
C     ---   CALCUL DE U :
      DO 23 I=1,N
         U(I) = 0.
         DO 23 J=1,N
            U(I) = U(I) + A(I,J) * F(J)
   23 CONTINUE
      RETURN
   27 CONTINUE
      IER = 1
      END
