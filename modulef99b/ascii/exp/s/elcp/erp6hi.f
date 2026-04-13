      SUBROUTINE ERP6HI(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SURFA,
     &                 LSURFA,AE)
C***********************************************************************
C
C         SUBROUTINE ERP6HI
C
C***********************************************************************
C
C         PURPOSE
C
C         TO EVALUATE THE ELEMENTAL STIFFNESS  MATRIX OF THE ELEMENT
C         TRIAP6HI
C
C         USAGE
C
C         CALL ERP6HI(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SURFA,
C                     LSURFA,AE)
C
C         INPUT PARAMETERS
C
C         NOCAL  - CALLING PARAMETER
C                  NOCAL = 1   INITIALISATION OF THE PARAMATERS
C                              NMMAST, NTYTA, NINDI, NSTOC, LSURFA
C                  NOCAL = 2   EVALUATION OF THE STIFFNESS MATRIX
C         NMMAST - NUMBER OF THE WORDS OF THE STIFFNESS MATRIX
C         NTYTA  - TYPE OF THE STIFFNESS MATRIX (5=DOUBLE PRECISION)
C         NINDI  - NUMBER OF THE INDICES OF THE MATRIX
C         NSTOC  - STORAGE OPTION (1=SYMMETRIC)
C         X,Y    - COORDINATES OF THE VERTICES OF THE CURRENT ELEMENT
C         SURFA  - SURFA(1) = YOUNG MODULUS
C                  SURFA(2) = POISSON RATIO
C                  SURFA(3) = THICKNESS OF THE PLATE
C         LSURFA - LENGHT OF THE VECTOR SURFA
C
C         OUTPUT PARAMETERS
C
C         AE     - DOUBLE PRECISION VECTOR CONTAINING THE UPPER
C                  TRIANGULAR PART OF THE STIFFNESS MATRIX ON CURRENT
C                  ELEMENT, STORED COLUMN-WISE
C
C         SUBROUTINES AND FUNCTIONS SUBPROGRAM REQUIRED
C
C         CALCFB, QUAD, RP6HI
C
C**********************************************************************
C
C         PROGRAMMERS - C. CHINOSI - G.SACCHI - T.SCAPOLLA
C                       DIPARTIMENTO DI MATEMATICA DELL' UNIVERSITA'
C                       AND  I.A.N.-C.N.R. PAVIA - ITALIA
C                       JANUARY 1990
C
C**********************************************************************
      DOUBLE PRECISION A11,A12,A13,A21,A22,A23,DETER
     &                ,AE,ENU,E,T,D,SURFA,XA,YA
      DIMENSION X(*),Y(*),AE(*),SURFA(*),A(28,28)
      COMMON/THELA0/ I1,I2,I3,I4,A11,A12,A13,A21,A22,A23
     &              ,DETER,XA(3),YA(3),N1(994)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST=406*NBREMO
      NSTOC=1
      IF(NOCAL-1)1,1,2
   1  NINDI=1
      LSURFA=3*NBREMO
      RETURN
   2  IF(I2)3,3,5
   3  CONTINUE
C
      DO 10  I=1,3
      XA(I)=DBLE(X(I))
 10   YA(I)=DBLE(Y(I))
      A11=XA(2)-XA(1)
      A12=XA(3)-XA(1)
      A13=XA(1)
      A21=YA(2)-YA(1)
      A22=YA(3)-YA(1)
      A23=YA(1)
      DETER=A11*A22-A12*A21
C
      CALL CALCFB
C
      CALL QUAD
C
      I2=1
   5  ENU=SURFA(2)
C
      CALL RP6HI(AE,ENU)
C
      E=SURFA(1)
      T=SURFA(3)
      D=E*T*T*T/(12.D0*(1.D0-ENU*ENU))
      DO 20  I=1,406
 20   AE(I)=D*DETER*AE(I)/2.D0
      RETURN
      END
