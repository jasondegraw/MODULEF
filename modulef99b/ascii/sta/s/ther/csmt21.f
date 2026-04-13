      SUBROUTINE CSMT21(SURFAF,ARET,NDSM,X,Y,NDSDE,NOTELF,NOREF,BE)
C **********************************************************************
C BUT :
C *****
C CALCUL EFFECTIF DES SECONDS MEMBRES DE L ELEMENT MIXTE THERMIQUE
C TRIA MT21
C **********************************************************************
C PROGRAMMEUR:DUPUY J M,LAB:LAN189,JANVIER1980,PARIS
C ......................................................................
      INTEGER   NOTELF(*),NOREF(*)
      PARAMETER (SQRT3=1.732050807568877)
      PARAMETER ( GL1=1./2.-1./(2.*SQRT3) ,
     +            GL2=1./2.+1./(2.*SQRT3) )
      DOUBLE PRECISION AI,AAE,AT,CT,BT,TB,CI,A,XK,DETAI
     +,SURFAF,ARET,BE,TMP
      DIMENSION SURFAF(NDSM,*),ARET(NDSM,*),BE(NDSM,*),X(*),Y(*),B(2,3)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP(7),XK(3),A(3),DETAI,
     +AI(2,2),AAE(6,2),AT(6),CT(6),BT(6,3),TB(3,6),CI(6,3),D,NTM,NA,NL,
     +SENS(3),I,J,K,II,JJ,I1,J1,I2,J2,XX(3),YY(3),DIST(3),N1,VAL(810)
C
      IF(INDICA.NE.1) THEN
         CALL CALT21(X,Y)
      ENDIF
C
      IF (ABS(NOTELF(1)) .GE. 20) THEN
C        LES POINTS D'INTEGRATION SONT LES MILIEUX DES ARETES
         DO 400 IARETE = 1 , 3
            XPI = ( X(IARETE) + X(MOD(IARETE,3)+1) ) * 0.5
            YPI = ( Y(IARETE) + Y(MOD(IARETE,3)+1) ) * 0.5
            CALL SPUTTH('SOUR', NDSDE,
     +                   XPI , YPI , 0. ,
     +                   NDSM, VAL)
            DO 100 I = 1,NDSM
               SURFAF(I,IARETE) = VAL(I)
  100       CONTINUE
  400    CONTINUE
      END IF
C
      CALL BASYMD(6,3,6,BT,CT,CI)
C
C     LES DONNEES SUR LES COTES DU TRIANGLE
      DO 250 IARETE=1,3
         IF (NOREF(IARETE).GT.0) THEN
            IF (ABS(NOTELF(IARETE+1)).GE.20) THEN
C
C              LE 1-ER POINT DE GAUSS LEGENDRE
               GL  = 1. - GL1
               XGL = GL * X(IARETE) + GL1 * X(MOD(IARETE,3)+1)
               YGL = GL * Y(IARETE) + GL1 * Y(MOD(IARETE,3)+1)
               CALL SPUTTH('TEMP', NOREF(IARETE),
     +                      XGL  ,  YGL , 0. ,
     +                      NDSM ,  VAL )
               J = IARETE + IARETE - 1
               DO 210 I=1,NDSM
                  ARET(I,J) = VAL(I)
 210           CONTINUE
C
C              LE 2-EME POINT DE GAUSS LEGENDRE
               GL  = 1. - GL2
               XGL = GL * X(IARETE) + GL2 * X(MOD(IARETE,3)+1)
               YGL = GL * Y(IARETE) + GL2 * Y(MOD(IARETE,3)+1)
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
      DO2 I=1,NDSM
         DO 4 J=1,6
            BE(I,J)=0.D0
            DO 5 K=1,3
               BE(I,J) = BE(I,J)-CI(J,K)*SURFAF(I,K)*D
     +                 * 0.1666666666666666D0
    5       CONTINUE
    4    CONTINUE
C
         BE(I,1)=(ARET(I,1)*0.5D0+BE(I,1))*SENS(1)
         BE(I,2)=(ARET(I,2)*0.5D0+BE(I,2))*SENS(1)
         BE(I,3)=(ARET(I,3)*0.5D0+BE(I,3))*SENS(2)
         BE(I,4)=(ARET(I,4)*0.5D0+BE(I,4))*SENS(2)
         BE(I,5)=(ARET(I,5)*0.5D0+BE(I,5))*SENS(3)
         BE(I,6)=(ARET(I,6)*0.5D0+BE(I,6))*SENS(3)
    2 CONTINUE
      END
