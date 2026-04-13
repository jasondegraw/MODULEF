      SUBROUTINE CRMT10(X,Y,ARET,AE,NOREF,NOTELM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: CALCUL EFFECTIF DE LA MATRICE DE RIGIDITE DE L ELEMENT MIXTE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR DUPUY J M LAN189 JANVIER 1980
C ......................................................................
      PARAMETER (LVALMX=986)
      INTEGER NOREF(*),NOTELM(*)
      REAL X(*),Y(*)
      DOUBLE PRECISION ARET(*),AE(*),XK,A,TMP
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP(7),XK(3),A(3),
     +XX(3),YY(3),DIST(3),SENS(3),D,ZZ,K,I,VAL(LVALMX)
C
      CALL SGNTRI(X,Y,XX,YY,SENS)
C
      XX(3)=-XX(3)
      YY(3)=-YY(3)
C
      D=XX(1)*YY(3)-YY(1)*XX(3)
      D=ABS(D)
C
      CALL COETRI(XX,YY,XK,D,A)
C
C CALCUL DE LA MATRICE DE RIGIDITE
C
      AE(1)=A(1)*0.0833333333333333D0-A(2)*0.25D0+A(3)*0.25D0
      AE(2)=(A(1)-A(2)-A(3))*0.0833333333333333D0
      AE(3)=(A(1)+A(2)+A(3))*0.0833333333333333D0
      AE(4)=-A(1)*0.0833333333333333D0+A(2)*0.25D0
     +-A(3)*0.0833333333333333D0
      AE(5)=(-A(1)-A(2)+A(3))*0.0833333333333333D0
      AE(6)=(A(1)-A(2)+A(3)*0.3333333333333333D0)*0.25D0
C
C CONTRIBUTION DES INTEGRALES DE BORD
C ARETES 1, 2, 3
      DO 250 IARETE = 1,3
         IF (NOREF(IARETE).GT.0) THEN
            IF (ABS(NOTELM(IARETE+1)).GE.20) THEN
               CALL SPUTTH('ECHA', NOREF(IARETE),
     +                     (X(IARETE)+X(MOD(IARETE,3)+1))/2.,
     +                     (Y(IARETE)+Y(MOD(IARETE,3)+1))/2.,
     +                     0., 1, VAL)
               ARET(IARETE) = VAL(1)
            END IF
            IF (ARET(IARETE).NE.0.D0) THEN
               TMP = SQRT(XX(IARETE)**2 + YY(IARETE)**2)
               DIST(IARETE) = TMP
               I = IARETE * (IARETE+1) / 2
               AE(I) = AE(I) + 1.D0 / (ARET(IARETE)*TMP)
            END IF
         END IF
  250 CONTINUE
C
      DO8 I=1,3
               DO9 J=I,3
               N1=(J-1)*J/2+I
               AE(N1)=AE(N1)+(2.D+06)/D
               AE(N1)=AE(N1)*SENS(I)*SENS(J)
    9          CONTINUE
    8 CONTINUE
      END
