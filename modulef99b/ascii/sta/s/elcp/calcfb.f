      SUBROUTINE CALCFB
C
C         PURPOSE
C
C         TO PERFORM THE HIERARCHIC CONSTRUCTION OF THE BASIS FUNCTIONS
C         ELEMENT TRIAP6HI ON THE CURRENT ELEMENT
C
C         USAGE
C
C         CALL CALCFB
C
C         INPUT PARAMETERS
C
C         XA,YA  - COORDINATES OF THE VERTICES OF THE CURRENT ELEMENT
C         DETER  - AREA OF THE CURRENT ELEMENT
C         THEY ARE IN A LABELLED COMMON STATEMENT
C         COMMON/THELA0/ N2(16),DETER,XA(3),YA(3),N3(98),B(21,21),N(14)
C
C         OUTPUT PARAMETERS
C
C         B      - (21*21) DOUBLE PRECISION MATRIX CONTAINING,
C                  COLUMN-WISE THE COEFFICIENTS OF THE BASIS FUNCTIONS
C                  OF THE POLYNOMIALS OF DEGREE 5
C         B6     - (28*7) DOUBLE PRECISION MATRIX CONTAINING THE
C                  COEFFICIENTS OF THE SEVEN BASIS FUNCTIONS THAT
C                  REPRESENT THE HIERARCHIC EXTENSION OF THE
C                  POLYNOMIALS OF DEGREE 5 IN ORDER TO OBTAIN THE
C                  POLYNOMIALS OF DEGREE 6
C         THEY ARE IN TWO LABELLED COMMON STATEMENT
C         COMMON/THELA0/ N2(16),DETER,XA(3),YA(3),N3(98),B(21,21),N(14)
C         COMMON/THELA2/ B6(28,7),N1(96)
C
C         SUBROUTINES AND FUNCTIONS SUBPROGRAM REQUIRED
C
C         NONE
C
C**********************************************************************
C
C         PROGRAMMERS - C. CHINOSI - G.SACCHI - T.SCAPOLLA
C                       DIPARTIMENTO DI MATEMATICA DELL' UNIVERSITA'
C                       AND  I.A.N.-C.N.R. PAVIA - ITALIA
C                       JANUARY 1990
C
C**********************************************************************
      DOUBLE PRECISION XA,YA,A4,B4,C4,B,DNOR,DNORM,C,S,AC
     &,FB13,FB14,FB15,FB16,FB17,FB18,AN1,AN2,AN3
     &,B6,B5,DETER,BP,FB4,FB5,FB6,FB7,FB8,FB9,FB10,FB11,FB12
     &,A1,A2,A3,B1,B2,B3,C1,C2,C3,AN12,AN23,AN31,RAN1,RAN2,RAN3,
     &ETA1,ETA2,ETA3,E1,E2,E3,E4,E5,E6,E7,E8,E9,E10,E11,E12,P2,P3,P,Q
     &,D3123,S3123,D1231,S1231,D2312,S2312,DA,DB,DC
      DIMENSION C(3),S(3),P(10),Q(6)
     &,B5(21,3),IS6(3),DA(3),DB(3),DC(3),BP(21,21),P2(3,6),P3(6,10)
      COMMON/THELA0/N2(16),DETER,XA(3),YA(3),N3(98),B(21,21),N(14)
      COMMON/THELA2/ B6(28,7),N1(96)
C
      TOL=1.E-5
C
      C(1)=XA(1)-XA(2)
      S(1)=YA(1)-YA(2)
      C(2)=XA(2)-XA(3)
      S(2)=YA(2)-YA(3)
      C(3)=XA(3)-XA(1)
      S(3)=YA(3)-YA(1)
      DO 100 I=1,3
      IS=1
      AC=DABS(C(I))
      IF(AC.LT.TOL)GO TO 20
      IF(C(I).LT.0)IS=-1
      GO TO 25
 20   C(I)=0.D0
      IF(S(I).GT.0)IS=-1
 25   C(I)=IS*C(I)
      S(I)=IS*S(I)
C
      IS6(I)=-IS
C
 100  CONTINUE

C      DO 110 I=1,3               OPTIMISATION
C      DNOR=C(I)*C(I)+S(I)*S(I)
C      DNORM=DSQRT(DNOR)
C      C(I)=C(I)/DNORM
C      S(I)=S(I)/DNORM
C 110  CONTINUE
C    --------------------------------
C
C    --------------------------------
      A1=XA(2)*YA(3)-YA(2)*XA(3)
      A2=XA(3)*YA(1)-YA(3)*XA(1)
      A3=XA(1)*YA(2)-YA(1)*XA(2)
      B1=YA(2)-YA(3)
      B2=YA(3)-YA(1)
      B3=YA(1)-YA(2)
      C1=XA(3)-XA(2)
      C2=XA(1)-XA(3)
      C3=XA(2)-XA(1)
C    ---------------------------------------
C
C     ---------------------------------------
      AN12=B1*B2+C1*C2
      AN23=B2*B3+C2*C3
      AN31=B3*B1+C3*C1
C
      AN1=B1*B1+C1*C1
      AN2=B2*B2+C2*C2
      AN3=B3*B3+C3*C3
C
      RAN1=DSQRT(AN1)
      RAN2=DSQRT(AN2)
      RAN3=DSQRT(AN3)
      ETA1=(AN3-AN2)/AN1
      ETA2=(AN1-AN3)/AN2
      ETA3=(AN2-AN1)/AN3
C
C   COMPUTATION OF MATRIX B
C
      DO 200I=1,3
      GO TO (210,220,230),I
C  EVALUATION OF L1**5
  210 E1=A1
      E2=B1
      E3=C1
      GO TO 240
C  EVALUATION OF L2**5
  220 E1=A2
      E2=B2
      E3=C2
      GO TO 240
C  EVALUATION OF L3**5
  230 E1=A3
      E2=B3
      E3=C3
  240 CONTINUE
      BP( 1,I)=E1**5
      BP( 2,I)=5*E1**4*E2
      BP( 3,I)=5*E1**4*E3
      BP( 4,I)=10*E1**3*E2**2
      BP( 5,I)=20*E1**3*E2*E3
      BP( 6,I)=10*E1**3*E3**2
      BP( 7,I)=10*E1**2*E2**3
      BP( 8,I)=30*E1**2*E2**2*E3
      BP( 9,I)=30*E1**2*E3**2*E2
      BP(10,I)=10*E1**2*E3**3
      BP(11,I)= 5*E1*E2**4
      BP(12,I)=20*E1*E2**3*E3
      BP(13,I)=30*E1*E2**2*E3**2
      BP(14,I)=20*E1*E3**3*E2
      BP(15,I)= 5*E1*E3**4
      BP(16,I)=E2**5
      BP(17,I)=5*E2**4*E3
      BP(18,I)=10*E2**3*E3**2
      BP(19,I)=10*E2**2*E3**3
      BP(20,I)=5*E2*E3**4
      BP(21,I)=E3**5
 200  CONTINUE
      DO 201 I=1,6
      GO TO(211,221,231,241,251,261),I
C
C   EVALUATION OF L1**4 L3
C
 211  E1=A1
      E2=B1
      E3=C1
      E4=A3
      E5=B3
      E6=C3
      GO TO 271
C
C  EVALUATION OF L1**4 L2
C
  221 E4=A2
      E5=B2
      E6=C2
      GO TO 271
C
C   EVALUATION OF L2**4 L1
C
 231  E1=A2
      E2=B2
      E3=C2
      E4=A1
      E5=B1
      E6=C1
      GO TO 271
C
C   EVALUATION OF L2**4 L3
C
  241 E4=A3
      E5=B3
      E6=C3
      GO TO 271
C
C   EVALUATION OF L3**4 L2
C
 251  E1=A3
      E2=B3
      E3=C3
      E4=A2
      E5=B2
      E6=C2
      GO TO 271
C
C   EVALUATION OF L3**4 L1
C
  261 E4=A1
      E5=B1
      E6=C1
  271 CONTINUE
      BP( 1,I+3)=E1**4*E4
      BP( 2,I+3)=4*E1**3*E2*E4+E1**4*E5
      BP( 3,I+3)=4*E1**3*E3*E4+E1**4*E6
      BP( 4,I+3)=6*E1**2*E2**2*E4+4*E1**3*E2*E5
      BP( 5,I+3)=12*E1**2*E2*E3*E4+4*E1**3*E2*E6+4*E1**3*E3*E5
      BP( 6,I+3)=6*E1**2*E3**2*E4+4*E1**3*E3*E6
      BP( 7,I+3)=6*E1**2*E2**2*E5+4*E2**3*E1*E4
      BP( 8,I+3)=12*E1*E2**2*E3*E4+12*E1**2*E2*E3*E5+6*E1**2*E2**2*E6
      BP( 9,I+3)=12*E1*E3**2*E2*E4+12*E1**2*E2*E3*E6+6*E1**2*E3**2*E5
      BP(10,I+3)=6*E1**2*E3**2*E6+4*E3**3*E1*E4
      BP(11,I+3)=4*E1*E2**3*E5+E2**4*E4
      BP(12,I+3)=12*E1*E2**2*E3*E5+4*E2**3*E1*E6+4*E2**3*E3*E4
      BP(13,I+3)=12*E1*E3**2*E2*E5+12*E2**2*E1*E3*E6+6*E2**2*E3**2*E4
      BP(14,I+3)=12*E1*E3**2*E2*E6+4*E3**3*E1*E5+4*E3**3*E2*E4
      BP(15,I+3)=4*E1*E3**3*E6+E3**4*E4
      BP(16,I+3)=E2**4*E5
      BP(17,I+3)=4*E2**3*E3*E5+E2**4*E6
      BP(18,I+3)=6*E2**2*E3**2*E5+4*E2**3*E3*E6
      BP(19,I+3)=6*E2**2*E3**2*E6+4*E3**3*E2*E5
      BP(20,I+3)=4*E3**3*E2*E6+E3**4*E5
      BP(21,I+3)=E3**4*E6
  201 CONTINUE
C
C   EVALUATION OF L1 L3
C
      E7=A1
      E8=B1
      E9=C1
      E10=A3
      E11=B3
      E12=C3
      P2(1,1)=E7*E10
      P2(1,2)=E7*E11+E8*E10
      P2(1,3)=E7*E12+E9*E10
      P2(1,4)=E8*E11
      P2(1,5)=E8*E12+E9*E11
      P2(1,6)=E9*E12
C
C   EVALUATION OF L1 L2
C
      E10=A2
      E11=B2
      E12=C2
      P2(2,1)=E7*E10
      P2(2,2)=E7*E11+E8*E10
      P2(2,3)=E7*E12+E9*E10
      P2(2,4)=E8*E11
      P2(2,5)=E8*E12+E9*E11
      P2(2,6)=E9*E12
C
C   EVALUATION OF L2 L3
C
      E7=A3
      E8=B3
      E9=C3
      P2(3,1)=E7*E10
      P2(3,2)=E7*E11+E8*E10
      P2(3,3)=E7*E12+E9*E10
      P2(3,4)=E8*E11
      P2(3,5)=E8*E12+E9*E11
      P2(3,6)=E9*E12
C
C   EVALUATION OF L1**2 L3
C
      E1=A1
      E2=B1
      E3=C1
      E4=A3
      E5=B3
      E6=C3
      P3(1, 1)= E1**2*E4
      P3(1, 2)=2*E1*E4*E2+E1**2*E5
      P3(1, 3)= 2*E1*E3*E4+E1**2*E6
      P3(1, 4)=2*E1*E5*E2+E4*E2**2
      P3(1, 5)=2*E1*E3*E5+2*E1*E6*E2+2*E3*E4*E2
      P3(1, 6)=2*E1*E6*E3+E4*E3**2
      P3(1, 7)=E5*E2**2
      P3(1, 8)=2*E2*E5*E3+E6*E2**2
      P3(1, 9)=2*E2*E6*E3+E5*E3**2
      P3(1,10)=E6*E3**2
C
C   EVALUATION OF L1**2 L2
C
      E4=A2
      E5=B2
      E6=C2
      P3(2, 1)= E1**2*E4
      P3(2, 2)=2*E1*E4*E2+E1**2*E5
      P3(2, 3)= 2*E1*E3*E4+E1**2*E6
      P3(2, 4)=2*E1*E5*E2+E4*E2**2
      P3(2, 5)=2*E1*E3*E5+2*E1*E6*E2+2*E3*E4*E2
      P3(2, 6)=2*E1*E6*E3+E4*E3**2
      P3(2, 7)=E5*E2**2
      P3(2, 8)=2*E2*E5*E3+E6*E2**2
      P3(2, 9)=2*E2*E6*E3+E5*E3**2
      P3(2,10)=E6*E3**2
C
C   EVALUATION OF L2**2 L1
C
      E1=A2
      E2=B2
      E3=C2
      E4=A1
      E5=B1
      E6=C1
      P3(3, 1)= E1**2*E4
      P3(3, 2)=2*E1*E4*E2+E1**2*E5
      P3(3, 3)= 2*E1*E3*E4+E1**2*E6
      P3(3, 4)=2*E1*E5*E2+E4*E2**2
      P3(3, 5)=2*E1*E3*E5+2*E1*E6*E2+2*E3*E4*E2
      P3(3, 6)=2*E1*E6*E3+E4*E3**2
      P3(3, 7)=E5*E2**2
      P3(3, 8)=2*E2*E5*E3+E6*E2**2
      P3(3, 9)=2*E2*E6*E3+E5*E3**2
      P3(3,10)=E6*E3**2
C
C   EVALUATION OF L2**2 L3
C
      E4=A3
      E5=B3
      E6=C3
      P3(4, 1)= E1**2*E4
      P3(4, 2)=2*E1*E4*E2+E1**2*E5
      P3(4, 3)= 2*E1*E3*E4+E1**2*E6
      P3(4, 4)=2*E1*E5*E2+E4*E2**2
      P3(4, 5)=2*E1*E3*E5+2*E1*E6*E2+2*E3*E4*E2
      P3(4, 6)=2*E1*E6*E3+E4*E3**2
      P3(4, 7)=E5*E2**2
      P3(4, 8)=2*E2*E5*E3+E6*E2**2
      P3(4, 9)=2*E2*E6*E3+E5*E3**2
      P3(4,10)=E6*E3**2
C
C   EVALUATION OF L3**2 L2
C
      E1=A3
      E2=B3
      E3=C3
      E4=A2
      E5=B2
      E6=C2
      P3(5, 1)= E1**2*E4
      P3(5, 2)=2*E1*E4*E2+E1**2*E5
      P3(5, 3)= 2*E1*E3*E4+E1**2*E6
      P3(5, 4)=2*E1*E5*E2+E4*E2**2
      P3(5, 5)=2*E1*E3*E5+2*E1*E6*E2+2*E3*E4*E2
      P3(5, 6)=2*E1*E6*E3+E4*E3**2
      P3(5, 7)=E5*E2**2
      P3(5, 8)=2*E2*E5*E3+E6*E2**2
      P3(5, 9)=2*E2*E6*E3+E5*E3**2
      P3(5,10)=E6*E3**2
C
C   EVALUATION OF L3**2 L1
C
      E4=A1
      E5=B1
      E6=C1
      P3(6, 1)= E1**2*E4
      P3(6, 2)=2*E1*E4*E2+E1**2*E5
      P3(6, 3)= 2*E1*E3*E4+E1**2*E6
      P3(6, 4)=2*E1*E5*E2+E4*E2**2
      P3(6, 5)=2*E1*E3*E5+2*E1*E6*E2+2*E3*E4*E2
      P3(6, 6)=2*E1*E6*E3+E4*E3**2
      P3(6, 7)=E5*E2**2
      P3(6, 8)=2*E2*E5*E3+E6*E2**2
      P3(6, 9)=2*E2*E6*E3+E5*E3**2
      P3(6,10)=E6*E3**2
      DO 202 J=1,12
      GO TO (212,222,232,242,252,262,272,282,292,302,312,322),J
C
C  EVALUATION OF L1**3 L3**2=(L1**2 L3)(L1 L3)
C
  212 CONTINUE
      DO 213 I=1,10
 213  P(I)=P3(1,I)
      DO 214 I=1,6
 214  Q(I)=P2(1,I)
      GO TO 333
C
C  EVALUATION OF L1**3 L2**2=(L1**2 L2)(L1 L2)
C
  222 CONTINUE
      DO 223 I=1,10
 223  P(I)=P3(2,I)
      DO 224 I=1,6
 224  Q(I)=P2(2,I)
      GO TO 333
C
C  EVALUATION OF L2**3 L1**2=(L2**2 L1)(L1 L2)
C
  232 CONTINUE
      DO 233 I=1,10
 233  P(I)=P3(3,I)
      DO 335 I=1,6
 335  Q(I)=P2(2,I)
      GO TO 333
C
C  EVALUATION OF L2**3 L3**2=(L2**2 L3)(L3 L2)
C
  242 CONTINUE
      DO 243 I=1,10
 243  P(I)=P3(4,I)
      DO 254 I=1,6
 254  Q(I)=P2(3,I)
      GO TO 333
C
C  EVALUATION OF L3**3 L2**2=(L3**2 L2)(L3 L2)
C
  252 CONTINUE
      DO 253 I=1,10
 253  P(I)=P3(5,I)
      DO 264 I=1,6
 264  Q(I)=P2(3,I)
      GO TO 333
C
C  EVALUATION OF L3**3 L1**2=(L3**2 L1)(L3 L1)
C
  262 CONTINUE
      DO 263 I=1,10
 263  P(I)=P3(6,I)
      DO 274 I=1,6
 274  Q(I)=P2(1,I)
      GO TO 333
C
C  EVALUATION OF L1**3 L2 L3=(L1**2 L3)(L1 L2)
C
  272 CONTINUE
      DO 273 I=1,10
 273  P(I)=P3(1,I)
      DO 284 I=1,6
 284  Q(I)=P2(2,I)
      GO TO 333
C
C  EVALUATION OF L2**3 L3 L1=(L2**2 L1)(L3 L2)
C
  282 CONTINUE
      DO 283 I=1,10
 283  P(I)=P3(3,I)
      DO 294 I=1,6
 294  Q(I)=P2(3,I)
      GO TO 333
C
C  EVALUATION OF L3**3 L1 L2=(L3**2 L2)(L3 L1)
C
  292 CONTINUE
      DO 293 I=1,10
 293  P(I)=P3(5,I)
      DO 304 I=1,6
 304  Q(I)=P2(1,I)
      GO TO 333
C
C  EVALUATION OF L3**2 L1 L2**2 =(L3**2 L2)(L2 L1)
C
  302 CONTINUE
      DO 303 I=1,10
 303  P(I)=P3(5,I)
      DO 314 I=1,6
 314  Q(I)=P2(2,I)
      GO TO 333
C
C  EVALUATION OF L3**2 L2 L1**2 =(L1**2 L3)(L2 L3)
C
  312 CONTINUE
      DO 313 I=1,10
 313  P(I)=P3(1,I)
      DO 324 I=1,6
 324  Q(I)=P2(3,I)
      GO TO 333
C
C  EVALUATION OF L2**2 L3 L1**2 =(L2**2 L1)(L1 L3)
C
  322 CONTINUE
      DO 323 I=1,10
 323  P(I)=P3(3,I)
      DO 334 I=1,6
 334  Q(I)=P2(1,I)
 333  CONTINUE
      BP( 1,J+9)=P(1)*Q(1)
      BP( 2,J+9)=P(1)*Q(2)+P(2)*Q(1)
      BP( 3,J+9)=P(1)*Q(3)+P(3)*Q(1)
      BP( 4,J+9)=P(1)*Q(4)+P(2)*Q(2)+P(4)*Q(1)
      BP( 5,J+9)=P(1)*Q(5)+P(2)*Q(3)+P(3)*Q(2)+P(5)*Q(1)
      BP( 6,J+9)=P(1)*Q(6)+P(3)*Q(3)+P(6)*Q(1)
      BP( 7,J+9)=P(2)*Q(4)+P(4)*Q(2)+P(7)*Q(1)
      BP( 8,J+9)=P(2)*Q(5)+P(3)*Q(4)+P(4)*Q(3)+P(5)*Q(2)+P(8)*Q(1)
      BP( 9,J+9)=P(2)*Q(6)+P(3)*Q(5)+P(5)*Q(3)+P(6)*Q(2)+P(9)*Q(1)
      BP(10,J+9)=P(3)*Q(6)+P(6)*Q(3)+P(10)*Q(1)
      BP(11,J+9)=P(4)*Q(4)+P(7)*Q(2)
      BP(12,J+9)=P(4)*Q(5)+P(5)*Q(4)+P(7)*Q(3)+P(8)*Q(2)
      BP(13,J+9)=P(4)*Q(6)+P(5)*Q(5)+P(6)*Q(4)+P(8)*Q(3)+P(9)*Q(2)
      BP(14,J+9)=P(5)*Q(6)+P(6)*Q(5)+P(9)*Q(3)+P(10)*Q(2)
      BP(15,J+9)=P(6)*Q(6)+P(10)*Q(3)
      BP(16,J+9)=P(7)*Q(4)
      BP(17,J+9)=P(7)*Q(5)+P(8)*Q(4)
      BP(18,J+9)=P(7)*Q(6)+P(8)*Q(5)+P(9)*Q(4)
      BP(19,J+9)=P(8)*Q(6)+P(9)*Q(5)+P(10)*Q(4)
      BP(20,J+9)=P(9)*Q(6)+P(10)*Q(5)
      BP(21,J+9)=P(10)*Q(6)
 202  CONTINUE
C
      DO 710 I=1,21
      DO 710 J=1,21
  710 BP(I,J)=BP(I,J)/(DETER**5)
C
C
      DO 410 I=1,21
      FB4=BP(I,4)+4*BP(I,10)+4*BP(I,16)+17./2.*BP(I,20)-5*BP(I,21)+
     &7./2.*ETA2*BP(I,20)
      FB5=BP(I,5)+4*BP(I,11)+4*BP(I,16)+17./2.*BP(I,21)-5*BP(I,20)-
     &7./2.*ETA3*BP(I,21)
      FB6=BP(I,6)+4*BP(I,12)+4*BP(I,17)+17./2.*BP(I,21)-5*BP(I,19)+
     &7./2.*ETA3*BP(I,21)
      FB7=BP(I,7)+4*BP(I,13)+4*BP(I,17)+17./2.*BP(I,19)-5*BP(I,21)-
     &7./2.*ETA1*BP(I,19)
      FB8=BP(I,8)+4*BP(I,14)+4*BP(I,18)+17./2.*BP(I,19)-5*BP(I,20)+
     &7./2.*ETA1*BP(I,19)
      FB9=BP(I,9)+4*BP(I,15)+4*BP(I,18)+17./2.*BP(I,20)-5*BP(I,19)-
     &7./2.*ETA2*BP(I,20)
      FB10=1./2.*BP(I,10)+1./2.*BP(I,16)+3./4.*BP(I,20)-1./2.*BP(I,21)+
     &1./4.*ETA2*BP(I,20)
      FB11=1./2.*BP(I,11)+1./2.*BP(I,16)+3./4.*BP(I,21)-1./2.*BP(I,20)-
     &1./4.*ETA3*BP(I,21)
      FB12=1./2.*BP(I,12)+1./2.*BP(I,17)+3./4.*BP(I,21)-1./2.*BP(I,19)+
     &1./4.*ETA3*BP(I,21)
      FB13=1./2.*BP(I,13)+1./2.*BP(I,17)+3./4.*BP(I,19)-1./2.*BP(I,21)-
     &1./4.*ETA1*BP(I,19)
      FB14=1./2.*BP(I,14)+1./2.*BP(I,18)+3./4.*BP(I,19)-1./2.*BP(I,20)+
     &1./4.*ETA1*BP(I,19)
      FB15=1./2.*BP(I,15)+1./2.*BP(I,18)+3./4.*BP(I,20)-1./2.*BP(I,19)-
     &1./4.*ETA2*BP(I,20)
      FB16=1./2.*BP(I,20)+1./2.*BP(I,21)-1./2.*BP(I,16)
      FB17=1./2.*BP(I,19)+1./2.*BP(I,21)-1./2.*BP(I,17)
      FB18=1./2.*BP(I,19)+1./2.*BP(I,20)-1./2.*BP(I,18)
C
      B(I,1)=BP(I,1)+5*BP(I,4)+5*BP(I,5)+10*BP(I,10)+10*BP(I,11)+
     &20*BP(I,16)+15*(1+ETA2)*BP(I,20)+15*(1-ETA3)*BP(I,21)
      B(I,2)=-C2*FB4+C3*FB5
      B(I,3)=B2*FB4-B3*FB5
      B(I,4)=  C1*C1*FB16+C2*C2*FB10+C3*C3*FB11
      B(I,5)=-2*(C1*B1*FB16+C2*B2*FB10+C3*B3*FB11)
      B(I,6)=  B1*B1*FB16+B2*B2*FB10+B3*B3*FB11
      B(I,7)=BP(I,2)+5*BP(I,6)+5*BP(I,7)+10*BP(I,12)+10*BP(I,13)+
     &20*BP(I,17)+15*(1-ETA1)*BP(I,19)+15*(1+ETA3)*BP(I,21)
      B(I,8)=-C3*FB6+C1*FB7
      B(I,9)= B3*FB6-B1*FB7
      B(I,10)=  C1*C1*FB13+C2*C2*FB17+C3*C3*FB12
      B(I,11)=-2*(C1*B1*FB13+C2*B2*FB17+C3*B3*FB12)
      B(I,12)=  B1*B1*FB13+B2*B2*FB17+B3*B3*FB12
      B(I,13)=BP(I,3)+5*BP(I,8)+5*BP(I,9)+10*BP(I,14)+10*BP(I,15)+
     &20*BP(I,18)+15*(1-ETA2)*BP(I,20)+15*(1+ETA1)*BP(I,19)
      B(I,14)=-C1*FB8+C2*FB9
      B(I,15)= B1*FB8-B2*FB9
      B(I,16)=  C1*C1*FB14+C2*C2*FB15+C3*C3*FB18
      B(I,17)=-2*(C1*B1*FB14+C2*B2*FB15+C3*B3*FB18)
      B(I,18)=  B1*B1*FB14+B2*B2*FB15+B3*B3*FB18
      B(I,19)=IS6(1)*16.D0*DETER*BP(I,21)/RAN3
      B(I,20)=IS6(2)*16.D0*DETER*BP(I,19)/RAN1
      B(I,21)=IS6(3)*16.D0*DETER*BP(I,20)/RAN2
 410  CONTINUE
C    -----------------------------
C
C    -----------------------------
      DA(1)=A2-A1
      DA(2)=A3-A2
      DA(3)=A1-A3
      DB(1)=B2-B1
      DB(2)=B3-B2
      DB(3)=B1-B3
      DC(1)=C2-C1
      DC(2)=C3-C2
      DC(3)=C1-C3
C    ---------------------------------------
C    B5(I,1) =COEFFICIENTS OF L3 L1**2 L2**2
C    B5(I,2) =COEFFICIENTS OF L1 L2**2 L3**2
C    B5(I,3) =COEFFICIENTS OF L2 L3**2 L1**2
C    ---------------------------------------
      DO 601 I=1,21
      B5(I,1)=BP(I,21)
      B5(I,2)=BP(I,19)
      B5(I,3)=BP(I,20)
 601  CONTINUE
C    -----------------------------------------------
C    B6(I,1)= COEFFICIENTS OF L3 L1**2 L2**2 (L2-L1)
C    B6(I,2)= COEFFICIENTS OF L1 L2**2 L3**2 (L3-L2)
C    B6(I,3)= COEFFICIENTS OF L2 L3**2 L1**2 (L1-L3)
C    -----------------------------------------------
      DO 602 I=1,3
      B6( 1,I)=DA(I)*B5(1,I)
      B6( 2,I)=DA(I)*B5(2,I)+DB(I)*B5(1,I)
      B6( 3,I)=DA(I)*B5(3,I)+DC(I)*B5(1,I)
      B6( 4,I)=DA(I)*B5(4,I)+DB(I)*B5(2,I)
      B6( 5,I)=DA(I)*B5(5,I)+DB(I)*B5(3,I)+DC(I)*B5(2,I)
      B6( 6,I)=DA(I)*B5(6,I)+              DC(I)*B5(3,I)
      B6( 7,I)=DA(I)*B5(7,I)+DB(I)*B5(4,I)
      B6( 8,I)=DA(I)*B5(8,I)+DB(I)*B5(5,I)+DC(I)*B5(4,I)
      B6( 9,I)=DA(I)*B5(9,I)+DB(I)*B5(6,I)+DC(I)*B5(5,I)
      B6(10,I)=DA(I)*B5(10,I)+DC(I)*B5(6,I)
      B6(11,I)=DA(I)*B5(11,I)+DB(I)*B5(7,I)
      B6(12,I)=DA(I)*B5(12,I)+DB(I)*B5(8,I)+   DC(I)*B5(7,I)
      B6(13,I)=DA(I)*B5(13,I)+DB(I)*B5(9,I)+   DC(I)*B5(8,I)
      B6(14,I)=DA(I)*B5(14,I)+DB(I)*B5(10,I)+  DC(I)*B5(9,I)
      B6(15,I)=DA(I)*B5(15,I)+                 DC(I)*B5(10,I)
      B6(16,I)=DA(I)*B5(16,I)+DB(I)*B5(11,I)
      B6(17,I)=DA(I)*B5(17,I)+DB(I)*B5(12,I)+  DC(I)*B5(11,I)
      B6(18,I)=DA(I)*B5(18,I)+DB(I)*B5(13,I)+  DC(I)*B5(12,I)
      B6(19,I)=DA(I)*B5(19,I)+DB(I)*B5(14,I)+  DC(I)*B5(13,I)
      B6(20,I)=DA(I)*B5(20,I)+DB(I)*B5(15,I)+  DC(I)*B5(14,I)
      B6(21,I)=DA(I)*B5(21,I)+                 DC(I)*B5(15,I)
      B6(22,I)=               DB(I)*B5(16,I)
      B6(23,I)=               DB(I)*B5(17,I)+  DC(I)*B5(16,I)
      B6(24,I)=               DB(I)*B5(18,I)+  DC(I)*B5(17,I)
      B6(25,I)=               DB(I)*B5(19,I)+  DC(I)*B5(18,I)
      B6(26,I)=               DB(I)*B5(20,I)+  DC(I)*B5(19,I)
      B6(27,I)=               DB(I)*B5(21,I)+  DC(I)*B5(20,I)
      B6(28,I)=                                DC(I)*B5(21,I)
C
C
C
      DO 603 K=1,28
 603  B6(K,I)=B6(K,I)/DETER
 602  CONTINUE
C
C    ---------------------------------------------------
C    B6(1,4) BUBBLE FUNCTION  L1**2 L2**2 L3**3=(L1**2 L2**2 L3) L3
C    ---------------------------------------------------
      B6( 1,4)=A3*B5(1,1)
      B6( 2,4)=A3*B5(2,1)+B3*B5(1,1)
      B6( 3,4)=A3*B5(3,1)+C3*B5(1,1)
      B6( 4,4)=A3*B5(4,1)+B3*B5(2,1)
      B6( 5,4)=A3*B5(5,1)+B3*B5(3,1)+C3*B5(2,1)
      B6( 6,4)=A3*B5(6,1)+              C3*B5(3,1)
      B6( 7,4)=A3*B5(7,1)+B3*B5(4,1)
      B6( 8,4)=A3*B5(8,1)+B3*B5(5,1)+C3*B5(4,1)
      B6( 9,4)=A3*B5(9,1)+B3*B5(6,1)+C3*B5(5,1)
      B6(10,4)=A3*B5(10,1)+C3*B5(6,1)
      B6(11,4)=A3*B5(11,1)+B3*B5(7,1)
      B6(12,4)=A3*B5(12,1)+B3*B5(8,1)+   C3*B5(7,1)
      B6(13,4)=A3*B5(13,1)+B3*B5(9,1)+   C3*B5(8,1)
      B6(14,4)=A3*B5(14,1)+B3*B5(10,1)+  C3*B5(9,1)
      B6(15,4)=A3*B5(15,1)+                 C3*B5(10,1)
      B6(16,4)=A3*B5(16,1)+B3*B5(11,1)
      B6(17,4)=A3*B5(17,1)+B3*B5(12,1)+  C3*B5(11,1)
      B6(18,4)=A3*B5(18,1)+B3*B5(13,1)+  C3*B5(12,1)
      B6(19,4)=A3*B5(19,1)+B3*B5(14,1)+  C3*B5(13,1)
      B6(20,4)=A3*B5(20,1)+B3*B5(15,1)+  C3*B5(14,1)
      B6(21,4)=A3*B5(21,1)+                 C3*B5(15,1)
      B6(22,4)=               B3*B5(16,1)
      B6(23,4)=               B3*B5(17,1)+  C3*B5(16,1)
      B6(24,4)=               B3*B5(18,1)+  C3*B5(17,1)
      B6(25,4)=               B3*B5(19,1)+  C3*B5(18,1)
      B6(26,4)=               B3*B5(20,1)+  C3*B5(19,1)
      B6(27,4)=               B3*B5(21,1)+  C3*B5(20,1)
      B6(28,4)=                                C3*B5(21,1)
C    ---------------------------
C
C    ---------------------------
      DO 604 I=1,28
 604  B6(I,4)=B6(I,4)*729./DETER
C
C     ------------------------------------
C     B6(I,5) COEFFICIENTS OF L1**3 L2**3
C     ------------------------------------
C
      DO 708 I=1,3
      GO TO (701,702,703),I
 701  CONTINUE
      A4=A2
      B4=B2
      C4=C2
      J=11
      GO TO 707
 702  CONTINUE
      A4=A3
      B4=B3
      C4=C3
      J=13
      GO TO 707
 703  CONTINUE
      A4=A1
      B4=B1
      C4=C1
      J=15
      GO TO 707
 707  CONTINUE
C---------------------------------------------------------------
C B6(I,5)=COEFFICIENTS OF L1**3 L2**3=L1**3 L2**2 L2=BP(I,11) L2
C B6(I,6)=COEFFICIENTS OF L2**3 L3**3=L2**3 L3**2 L3=BP(I,13) L3
C B6(I,7)=COEFFICIENTS OF L3**3 L1**3=L3**3 L1**2 L1=BP(I,15) L1
C---------------------------------------------------------------
      K=I+4
      B6( 1,K)=A4*BP(1,J)
      B6( 2,K)=A4*BP(2,J)+B4*BP(1,J)
      B6( 3,K)=A4*BP(3,J)+C4*BP(1,J)
      B6( 4,K)=A4*BP(4,J)+B4*BP(2,J)
      B6( 5,K)=A4*BP(5,J)+B4*BP(3,J)+C4*BP(2,J)
      B6( 6,K)=A4*BP(6,J)+              C4*BP(3,J)
      B6( 7,K)=A4*BP(7,J)+B4*BP(4,J)
      B6( 8,K)=A4*BP(8,J)+B4*BP(5,J)+C4*BP(4,J)
      B6( 9,K)=A4*BP(9,J)+B4*BP(6,J)+C4*BP(5,J)
      B6(10,K)=A4*BP(10,J)+C4*BP(6,J)
      B6(11,K)=A4*BP(11,J)+B4*BP(7,J)
      B6(12,K)=A4*BP(12,J)+B4*BP(8,J)+   C4*BP(7,J)
      B6(13,K)=A4*BP(13,J)+B4*BP(9,J)+   C4*BP(8,J)
      B6(14,K)=A4*BP(14,J)+B4*BP(10,J)+  C4*BP(9,J)
      B6(15,K)=A4*BP(15,J)+                 C4*BP(10,J)
      B6(16,K)=A4*BP(16,J)+B4*BP(11,J)
      B6(17,K)=A4*BP(17,J)+B4*BP(12,J)+  C4*BP(11,J)
      B6(18,K)=A4*BP(18,J)+B4*BP(13,J)+  C4*BP(12,J)
      B6(19,K)=A4*BP(19,J)+B4*BP(14,J)+  C4*BP(13,J)
      B6(20,K)=A4*BP(20,J)+B4*BP(15,J)+  C4*BP(14,J)
      B6(21,K)=A4*BP(21,J)+                 C4*BP(15,J)
      B6(22,K)=               B4*BP(16,J)
      B6(23,K)=               B4*BP(17,J)+  C4*BP(16,J)
      B6(24,K)=               B4*BP(18,J)+  C4*BP(17,J)
      B6(25,K)=               B4*BP(19,J)+  C4*BP(18,J)
      B6(26,K)=               B4*BP(20,J)+  C4*BP(19,J)
      B6(27,K)=               B4*BP(21,J)+  C4*BP(20,J)
      B6(28,K)=                                C4*BP(21,J)
 708  CONTINUE
C    ----------------------
C
C    ----------------------
      DO 605 I=5,7
      DO 605 J=1,28
 605  B6(J,I)=B6(J,I)/ DETER
C    ------------------------
C
C    ------------------------
      D3123= (AN31-AN23)/AN3
      S3123= (AN31+AN23)/AN3
      D1231= (AN12-AN31)/AN1
      S1231= (AN12+AN31)/AN1
      D2312= (AN23-AN12)/AN2
      S2312= (AN23+AN12)/AN2
      DO 607 I=1,21
      B6(I,5)=64.*( B6(I,5)-1.5*B6(I,1)*D3123
     &       -1.5*B5(I,1)*S3123 )
      B6(I,6)=64.*( B6(I,6)-1.5*B6(I,2)*D1231
     &       -1.5*B5(I,2)*S1231 )
      B6(I,7)=64.*( B6(I,7)-1.5*B6(I,3)*D2312
     &       -1.5*B5(I,3)*S2312 )
 607  CONTINUE
C
      DO 608 I=22,28
      B6(I,5)=64.*( B6(I,5)-1.5*B6(I,1)*D3123 )
      B6(I,6)=64.*( B6(I,6)-1.5*B6(I,2)*D1231 )
      B6(I,7)=64.*( B6(I,7)-1.5*B6(I,3)*D2312 )
 608  CONTINUE
C     ---------------------------
C
C     ---------------------------
      DO 609 I=1,3
      DO 609 J=1,28
      B6(J,I)=B6(J,I)*8.*DETER
 609  CONTINUE
      RETURN
      END
