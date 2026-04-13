      SUBROUTINE REVOL(C,NBCB,N)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT : TRACE LES ARETES D'UN VOLUME DE REVOLUTION DEFINI PAR LA
C  ---   COURBE DU PLAN XOY TOURNANT AUTOUR DE OY  DE NBCB POINTS C
C        LE CERCLE EST APPROCHE PAR N ARETES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL C(2,NBCB)
      INTEGER NBCB,N
      REAL DPI,X1,Y1,Z1,X2,Z2,SINUS,COSINU
      DOUBLE PRECISION DELTA,A,B
      INTEGER I,J
      DATA DPI/6.283185306/
C
      DELTA=DPI/N
      DO 1 I=1,NBCB
      X1=C(1,I)
      Y1=C(2,I)
      Z1=0.
      CALL MOV3TO(X1,Y1,0.)
      COSINU=COS(DELTA)
      SINUS=SIN(DELTA)
      DO 3 J=1,N
      X2=X1*COSINU-Z1*SINUS
      Z2=X1*SINUS+Z1*COSINU
      CALL LIN3TO(X2,Y1,Z2)
      X1=X2
      Z1=Z2
3     CONTINUE
1     CONTINUE
      B=C(1,1)
      DO 2 I=1,N
      A=DELTA*I
      COSINU=COS(A)
      SINUS=SIN(A)
      CALL MOV3TO(B*COSINU,C(2,1),B*SINUS)
      DO 2 J=2,NBCB
      CALL LIN3TO(C(1,J)*COSINU,C(2,J),C(1,J)*SINUS)
2     CONTINUE
      END
