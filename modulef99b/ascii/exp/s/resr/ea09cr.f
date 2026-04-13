      SUBROUTINE EA09CR(A,B,VALUE,M,OFF)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C               SP EA09CR
C               ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCULER LES VALEURS PROPRES DE LA MATRICE SYMETRIQUE
C ----- TRIDIAGONALE :VERSION SIMPLE PRECISION
C PARAMETRES D ENTREE
C -------------------
C A     :DIAGONALE DE LA MATRICE
C B      : SOUS DIAGONALE
C VALUE :TABLEAU DES VALEURS PROPRES
C M     :ORDRE DE LA MATRICE A
C OFF   :TABLEAU DE TRAVAIL DE DIMENSION M AU MOINS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C E CE SP EST ISSUE DE LA BIBLIOTHEQUE HARWELL OU IL SE NOMME EA09C
C ......................................................................
C ###### 22/09/75 LAST LIBRARY UPDATE
      DIMENSION A(M),B(M),VALUE(M),OFF(M)
      DATA A34,EPS/0.,5.E-7/
      VALUE(1)=A(1)
      IF(M.EQ.1)RETURN
      DO 10 I=2,M
      VALUE(I)=A(I)
   10 OFF(I)=B(I)
C     EACH QR ITERATION IS PERFORMED OF ROWS AND COLUMNS N1 TO N2
      N2=M
   20 IF(N2.LE.1)RETURN
      DO 30 II=2,N2
      N1=2+N2-II
      IF(ABS(OFF(N1)).LE.(ABS(VALUE(N1-1))+ABS(VALUE(N1)))*EPS)GO TO 40
   30 CONTINUE
      N1=1
   40 IF(N2.NE.N1) GO TO 50
      N2=N2-1
      GO TO 20
C     ROOT  IS THE EIGENVALUE OF THE BOTTOM 2*2 MATRIX THAT IS NEAREST
C     TO THE LAST MATRIX ELEMENT AND IS USED TO ACCELERATE THE
C     CONVERGENCE
   50 BB=(VALUE(N2)-VALUE(N2-1))*0.5
      CC=OFF(N2)*OFF(N2)
      SBB=1.
      IF(BB.LT.0.)SBB=-1.
      ROOT=VALUE(N2)+CC/(BB+SBB*SQRT(BB*BB+CC))
      N2M1=N2-1
   75 A22=VALUE(N1)
      A12=A22-ROOT
      A23=OFF(N1+1)
      A13=A23
      DO 80 I=N1,N2M1
      A33=VALUE(I+1)
      IF(I.NE.N2M1)A34=OFF(I+2)
      S=SQRT(A12*A12+A13*A13)
      SI=A13/S
      CO=A12/S
      IF(I.NE.N1)OFF(I)=S
      A11=CO*A22+SI*A23
      A12=CO*A23+SI*A33
      A13=SI*A34
      A21=CO*A23-SI*A22
      A22=CO*A33-SI*A23
      A23=CO*A34
      VALUE(I)=A11*CO+A12*SI
      A12=-A11*SI+A12*CO
      OFF(I+1)=A12
   80 A22=A22*CO-A21*SI
      VALUE(N2)=A22
      GO TO 20
      END
