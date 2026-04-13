      SUBROUTINE EA09CD(A,B,VALUE,M,OFF)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C               SP EA09CD
C               ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCULER LES VALEURS PROPRES DE LA MATRICE SYMETRIQUE
C ----- TRIDIAGONALE :VERSION DOUBLE PRECISION
C PARAMETRES D ENTREE
C -------------------
C A     :DIAGONALE DE LA MATRICE
C B      : SOUS DIAGONALE
C VALUE :TABLEAU DES VALEURS PROPRES
C M     :ORDRE DE LA MATRICE A
C OFF   :TABLEAU DE TRAVAIL DE DIMENSION M AU MOINS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C E CE SP EST ISSUE DE LA BIBLIOTHEQUE HARWELL OU IL SE NOMME EA09CD
C    P. PATE                MODIFIE EN 92
C ......................................................................
C ###### 15/06/70 LAST LIBRARY UPDATE
      DOUBLE PRECISION A,B,VALUE,OFF,A34,EPS,BB,CC,SBB,ROOT,A22,A12,
     +A23,A13,A33,A11,A21,S,SI,CO,AA12,AA13,DEPS,DINFO,LAMBDA
      DIMENSION A(M),B(M),VALUE(M),OFF(M)
      EXTERNAL DINFO
      DATA A34/0.0D0/,EPS/1.0D-16/
      DEPS = DINFO('PETIT')
      DEPS=DSQRT(DEPS)
      VALUE(1)=A(1)
      IF(M.EQ.1)RETURN
C
      DO 10 I=2,M
         VALUE(I)=A(I)
         OFF(I)=B(I)
   10 CONTINUE
C     EACH QR ITERATION IS PERFORMED OF ROWS AND COLUMNS N1 TO N2
      N2=M
   20 IF(N2.LE.1)RETURN
C
      DO 30 II=2,N2
         N1=2+N2-II
         IF(DABS(OFF(N1)).LE.(DABS(VALUE(N1-1))+DABS(VALUE(N1)))*EPS)
     1  GOTO 40
   30 CONTINUE
      N1=1
   40 IF(N2.NE.N1) GO TO 50
      N2=N2-1
      GO TO 20
C
C     ROOT  IS THE EIGENVALUE OF THE BOTTOM 2*2 MATRIX THAT IS NEAREST
C     TO THE LAST MATRIX ELEMENT AND IS USED TO ACCELERATE THE
C     CONVERGENCE
   50 BB=(VALUE(N2)-VALUE(N2-1))*0.5D0
      CC=OFF(N2)*OFF(N2)
      SBB=1.0D0
      IF ( BB .LT. 0.0D0 ) SBB = -1.0D0
      ROOT=VALUE(N2)+CC/(BB+SBB*DSQRT(BB*BB+CC))
      N2M1=N2-1
      A22=VALUE(N1)
      A12=A22-ROOT
      A23=OFF(N1+1)
      A13=A23
      DO 80 I=N1,N2M1
         A33=VALUE(I+1)
         IF(I.NE.N2M1)A34=OFF(I+2)
C
         LAMBDA = 1.D0
         IF ( (ABS(A12) .LT. DEPS) .OR. (ABS(A13) .LT. DEPS) ) 
     1       LAMBDA = DEPS * 10 / MIN( ABS(A12),ABS(A13) )
C
         AA13=A13*LAMBDA
         AA12=A12*LAMBDA
         S=AA12*AA12+AA13*AA13
         S=DSQRT(S)
         SI=AA13/S
         CO=AA12/S
         IF ( I .NE. N1 ) OFF(I)= S/LAMBDA
         A11=CO*A22+SI*A23
         A12=CO*A23+SI*A33
         A13=SI*A34
         A21=CO*A23-SI*A22
         A22=CO*A33-SI*A23
         A23=CO*A34
         VALUE(I)=A11*CO+A12*SI
         A12=-A11*SI+A12*CO
         OFF(I+1)=A12
         A22=A22*CO-A21*SI
80    CONTINUE
      VALUE(N2)=A22
      GO TO 20
      END

