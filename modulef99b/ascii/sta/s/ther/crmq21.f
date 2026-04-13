      SUBROUTINE CRMQ21(X,Y,ARET,LCPT,AE,NOREF,NOTELM)
C **********************************************************************
C BUT:
C ******
C CALCUL EFFECTIF DE LA MATRICE DE RIGIDITE DE L ELEMENT MIXTE
C THERMIQUE QUAD MQ21
C **********************************************************************
C PROGRAMMEUR:DUPUY J M,LABORATOIRE:LAN189,PARIS,JANVIER 1980
C ......................................................................
      PARAMETER (LVALMX=272)
      PARAMETER (SQRT3=1.732050807568877)
      PARAMETER ( GL1=1./2.-1./(2.*SQRT3) ,
     +            GL2=1./2.+1./(2.*SQRT3) )
      INTEGER NOREF(*),NOTELM(*)
      DOUBLE PRECISION XK,AA,BB,CC,DD,AB1,AB2,AB3,PFB,AJ,BJ,AK,
     +AI,AAE,BT,TB,CT,AT,CI,D,AE,ARET,TMP
      DIMENSION X(*),Y(*),ARET(*),AE( *)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP(7),XK(3),AA(3),BB(4),
     +CC(3),DD,AB1(9),AB2(9),AB3(9),PFB(9,10),AJ(10),BJ(10),AK(36),
     +AI(4,4),AAE(8,4),BT(8,4),TB(4,8),CT(10),AT(10),CI(8,4),D(4),
     +I,J,K,II,JJ,I1,J1,I2,J2,N1,SENS(4),C(3),XX(4),YY(4),NTM,NLAT
     +,NAT,DIST(4),VAL(LVALMX)
C
      CALL CALQ21(LCPT,X,Y)
C
      I1=1
      J1=1
      DO10 I=1,8
           DO11 J=I,8
               N1=J*(J-1)/2+I
               AE(N1)=AK(N1)*SENS(I1)*SENS(J1)
               J2=2*J1
               IF(J.EQ.J2) J1=J1+1
   11      CONTINUE
      I2=2*I1
      IF(I.EQ.I2) I1=I1+1
      J1=I1
   10 CONTINUE
C **********************************************************************
C  CONTRIBUTION DES INTEGRALES DE BORD
C **********************************************************************
      DO 250 IARETE=1,4
         IF (NOREF(IARETE).GT.0) THEN
            IF (ABS(NOTELM(IARETE+1)).GE.20) THEN
C
C              LE 1-ER POINT DE GAUSS LEGENDRE
               XGL = (1.-GL1) * X(IARETE) + GL1 * X(MOD(IARETE,4)+1)
               YGL = (1.-GL1) * Y(IARETE) + GL1 * Y(MOD(IARETE,4)+1)
               CALL SPUTTH('ECHA', NOREF(IARETE),
     +                      XGL  ,  YGL , 0. ,
     +                      1    ,  VAL )
               J = IARETE + IARETE - 1
               ARET( J ) = VAL(1)
C
C              LE 2-EME POINT DE GAUSS LEGENDRE
               XGL = (1.-GL2) * X(IARETE) + GL2 * X(MOD(IARETE,4)+1)
               YGL = (1.-GL2) * Y(IARETE) + GL2 * Y(MOD(IARETE,4)+1)
               CALL SPUTTH('ECHA', NOREF(IARETE),
     +                      XGL  ,  YGL , 0. ,
     +                      1    ,  VAL )
               J = J + 1
               ARET( J ) = VAL(1)
            END IF
C
            J = IARETE + IARETE - 1
            IF (ARET(J).NE.0.D0) THEN
               TMP = SQRT(XX(IARETE)**2 + YY(IARETE)**2)
               DIST(IARETE) = TMP
               I = J * (J+1) / 2
               AE(I) = AE(I) + 0.5D0 / ( ARET(J) * TMP )
            END IF
C
            J = J + 1
            IF (ARET(J).NE.0.D0) THEN
               TMP = SQRT(XX(IARETE)**2 + YY(IARETE)**2)
               DIST(IARETE) = TMP
               I = J * (J+1) / 2
               AE(I) = AE(I) + 0.5D0 / ( ARET(J) * TMP )
            END IF
         END IF
  250 CONTINUE
      END
