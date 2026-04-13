      SUBROUTINE CSMQ21(SURFAF,ARET,NDSM,X,Y,
     +                  NDSDE,NOTELF,NOREF,LCPT,BE)
C **********************************************************************
C BUT :
C *****
C CALCUL EFFECTIF DES SECONDS MEMBRES DE L ELEMENT MIXTE THERMIQUE
C QUAD MQ21
C **********************************************************************
C PROGRAMMEUR:DUPUY J M,LAB:LAN189,JANVIER1980,PARIS
C ......................................................................
      PARAMETER (SQRT3=1.732050807568877)
      PARAMETER ( GL1=1./2.-1./(2.*SQRT3) ,
     +            GL2=1./2.+1./(2.*SQRT3) )
      INTEGER     NOTELF(*),NOREF(*)
      DOUBLE PRECISION XK,AA,BB,CC,DD,AB1,AB2,AB3,PFB,AJ,BJ,AK,
     +AI,AAE,BT,TB,CT,AT,CI,D,BE,SURFAF,ARET
      DIMENSION SURFAF(NDSM,*),ARET(NDSM,*),BE(NDSM,*),X(*),Y(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP(7),XK(3),AA(3),BB(4),
     +CC(3),DD,AB1(9),AB2(9),AB3(9),PFB(9,10),AJ(10),BJ(10),AK(36),
     +AI(4,4),AAE(8,4),BT(8,4),TB(4,8),CT(10),AT(10),CI(8,4),D(4),
     +I,J,K,II,JJ,I1,J1,I2,J2,N1,SENS(4),C(3),XX(4),YY(4),NTM,NLAT
     +,NAT,GI,GI1,GJ,GJ1,L,XPI,YPI,VAL(269)
      REAL  GLS(2)
      DATA  GLS / GL1 , GL2 /
C
      IF(INDICA.NE.1) THEN
         CALL CALQ21(LCPT,X,Y)
      ENDIF
C
      IF (ABS(NOTELF(1)) .GE. 20) THEN
C        LES POINTS D'INTEGRATION SONT LES POINTS DE GAUSS LEGENDRE
C        DU QUADRANGLE
         DO 400 J=1,2
            DO 300 I=1,2
C              LES COORDONNEES DU POINT D'INTEGRATION NUMERIQUE
               GI  = GLS(I)
               GI1 = 1. - GI
               GJ  = GLS(J)
               GJ1 = 1. - GJ
               XPI = X(1) * GI1 * GJ1
     +             + X(2) * GI  * GJ1
     +             + X(3) * GI  * GJ
     +             + X(4) * GI1 * GJ
               YPI = Y(1) * GI1 * GJ1
     +             + Y(2) * GI  * GJ1
     +             + Y(3) * GI  * GJ
     +             + Y(4) * GI1 * GJ
C              LE NUMERO DU POINT D'INTEGRATION NUMERIQUE
               K   = I + 2 * J - 2
               IF( K .EQ. 3 ) THEN
                  K = 4
               ELSE IF( K .EQ. 4 ) THEN
                  K = 3
               ENDIF
               CALL SPUTTH('SOUR', NDSDE,
     +                      XPI , YPI , 0. ,
     +                      NDSM, VAL)
               DO 100 L = 1,NDSM
                  SURFAF(L,K) = VAL(L)
  100          CONTINUE
  300       CONTINUE
  400    CONTINUE
      END IF
C
      CALL BASYMD(8,4,10,BT,CT,CI)
C
C     LES DONNEES SUR LES COTES DU TRIANGLE
      DO 250 IARETE=1,4
         IF (NOREF(IARETE).GT.0) THEN
            IF (ABS(NOTELF(IARETE+1)).GE.20) THEN
C
C              LE 1-ER POINT DE GAUSS LEGENDRE SUR L'ARETE
               GL  = 1. - GL1
               XGL = GL * X(IARETE) + GL1 * X(MOD(IARETE,4)+1)
               YGL = GL * Y(IARETE) + GL1 * Y(MOD(IARETE,4)+1)
               CALL SPUTTH('TEMP', NOREF(IARETE),
     +                      XGL  ,  YGL , 0. ,
     +                      NDSM ,  VAL )
               J = IARETE + IARETE - 1
               DO 210 I=1,NDSM
                  ARET(I,J) = VAL(I)
 210           CONTINUE
C
C              LE 2-EME POINT DE GAUSS LEGENDRE SUR L'ARETE
               GL  = 1. - GL2
               XGL = GL * X(IARETE) + GL2 * X(MOD(IARETE,4)+1)
               YGL = GL * Y(IARETE) + GL2 * Y(MOD(IARETE,4)+1)
               CALL SPUTTH('TEMP', NOREF(IARETE),
     +                      XGL  ,  YGL , 0. ,
     +                      NDSM ,  VAL )
               J = J + 1
               DO 220 I=1,NDSM
                  ARET(I,J) = VAL(I)
 220           CONTINUE
            ENDIF
         ENDIF
  250 CONTINUE
C
      DO 6 I=1,NDSM
      J1=1
          DO7 J=1,8
               BE(I,J)=0.D0
                     DO8 K=1,4
                        BE(I,J)=BE(I,J)-CI(J,K)*SURFAF(I,K)*D(K)*0.25D0
    8                CONTINUE
               BE(I,J)=(ARET(I,J)*0.5D0+BE(I,J))*SENS(J1)
               J2=2*J1
               IF(J.EQ.J2) J1=J1+1
    7     CONTINUE
    6 CONTINUE
      END
