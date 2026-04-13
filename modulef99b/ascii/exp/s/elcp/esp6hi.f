      SUBROUTINE ESP6HI(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SURFAF,LSURF,
     &                  NDSM,BE)
C***********************************************************************
C                                                                      *
C         SUBROUTINE ESP6HI                                            *
C                                                                      *
C***********************************************************************
C
C         PURPOSE
C
C         TO EVALUATE THE ELEMENTAL RIGHT-HAND SIDE OF THE ELEMENT
C         TRIAP6HI
C
C         USAGE
C
C         CALL ESP6HI(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SURFAF,
C                     LSURF,NDSM,BE)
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
C         NSTOC  - STORAGE OPTION (-1=NO SYMMETRIC)
C         X,Y    - COORDINATES OF THE VERTICES OF THE CURRENT ELEMENT
C         SURFAF - VECTOR CONTAINING THE VALUES OF THE LOAD
C                  AT THE VERTICES OF THE TRIANGLE
C         LSURF  - LENGHT OF THE VECTOR SURFAF
C         NDSM   - NUMBER OF THE RIGHT-HAND SIDES
C
C         OUTPUT PARAMETERS
C
C         BE     - (NDSM*28) DOUBLE PRECISION MATRIX CONTAINING THE
C                  VALUES OF THE NDSM ELEMENTAL RIGHT-HAND SIDES
C
C         SUBROUTINES AND FUNCTIONS SUBPROGRAM REQUIRED
C
C         CALCFB, QUAD, SP6HI
C
C**********************************************************************
C
C         PROGRAMMERS - C. CHINOSI - G.SACCHI - T.SCAPOLLA
C                       DIPARTIMENTO DI MATEMATICA DELL' UNIVERSITA'
C                       AND  I.A.N.-C.N.R. PAVIA - ITALIA
C                       JANUARY 1990
C
C**********************************************************************
      DOUBLE PRECISION BE,SURFAF,A11,A12,A13,A21,A22,A23,DETER,XA,YA,F
      DIMENSION BE(NDSM,*),X(*),Y(*),SURFAF(*),F(3)
      COMMON/THELA0/ I1,I2,I3,I4,A11,A12,A13,A21,A22,A23,DETER,XA(3),
     &               YA(3),N(994)
C
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST=28*NBREMO*NDSM
      NSTOC=-1
      NDSM2=NDSM+NDSM
      IF(NOCAL-1)1,1,2
    1 NINDI=2
      LSURF=3*NBREMO*NDSM
      RETURN
    2 IF(I2)3,3,5
   3  CONTINUE
C
      DO 4 I=1,3
      XA(I)=DBLE(X(I))
      YA(I)=DBLE(Y(I))
   4  CONTINUE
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
    5 CONTINUE
      DO 6 K=1,NDSM
      F(1)=SURFAF(K)
      F(2)=SURFAF(NDSM+K)
      F(3)=SURFAF(NDSM2+K)
    6 CONTINUE
      CALL SP6HI(BE,NDSM,F)
      DO 10 I=1,NDSM
      DO 10 J=1,28
  10  BE(I,J)=BE(I,J)*DETER/2.D0
      RETURN
      END
