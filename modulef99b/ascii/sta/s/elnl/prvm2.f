      SUBROUTINE PRVM2(NOTEL,TENSEL,XI,TAU,SIGY)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT: PROJECTION SUR LE CONVEXE DE VON-MISES
C  ---  DANS LE CAS APPROCHE BIDIM PAR CONTRAINTES OU
C       DEFORMATIONS PLANES EN UTILISANT LA METHODE DE NEWTON-RAPHSON
C       ( MODULE ELAPLA )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D APPEL :
C  ------------------
C  NOTEL       : OPTION DE L APPROCHE BIDIM >0  : ISOTROPE
C                1  : CONTRAINTES PLANES , 2  : DEFORMATIONS PLANES
C               <0  : ANISOTROPE
C  TENSEL      : TABLEAU DES COEFFICIENTES D ELASTICITE
C  XI          : TENSEUR A PROJECTER
C  TAU         : RESULTAT DE LA PROJECTION EN SORTIE
C  SIGY        : CONSTANTE DEFINISANT LE CONVEXE DE VON-MISES(PLAS-
C                TICITY YIELD CRITERIUM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : J.M. VIANO REY
C  ...................................................................
      DOUBLE PRECISION TENSEL(*),XI(*),TAU(*),SIGY,A0(8),B0(4),A(8),
     +       B(4),B1(4),DNORM,DDD
      DIMENSION MUDL(5)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DATA MUDL/0,1,3,4,8/
  100 FORMAT(' %% ERREUR PRVM2 : CAS ANISOTROPE NON PROGRAMME ')
  101 FORMAT(' %% ERREUR PRVM2 : CAS DEFORMATIONS PLANES NON PROGRAMME')
      IF ( NOTEL .LE. 0 ) THEN
         WRITE (IMPRIM,100)
         STOP
      END IF
      IF ( NOTEL .GE. 2 ) THEN
         WRITE (IMPRIM,101)
         STOP
      END IF
C
      DDD = XI(1)**2 + XI(2)**2 - XI(1)*XI(2) + 3.D+00*XI(3)**2-SIGY**2
      IF ( DDD .LE. 1.D-03 ) THEN
         DO 11 JJ=1,3
            TAU(JJ)=XI(JJ)
   11    CONTINUE
         RETURN
      END IF
C
C SI LE VECTEUR N APPARTIENT PAS AU CONVEXE:METHODE DE NEWTON-RAPHSON
C -------------------------------------------------------------------
      DO 4 K=1,3
         B(K) = XI(K)
    4 CONTINUE
         B(4) = 1.D+00
    9 CONTINUE
C
      B0(1)=(B(1)-XI(1))-TENSEL(2)*(B(2)-XI(2))+B(4)*(2.D+00*B(1)-B(2))
      B0(2)=(B(2)-XI(2))-TENSEL(2)*(B(1)-XI(1))+B(4)*(2.D+00*B(2)-B(1))
      B0(3)=2.D+00*(1.D+00+TENSEL(2))*(B(3)-XI(3))+6.D+00*B(4)*B(3)
      B0(4)=B(1)**2+B(2)**2-B(1)*B(2)+3.D+00*B(3)**2-SIGY**2
C
      A0(1)=1.D+00+2.D+00*B(4)
      A0(2)=-TENSEL(2)-B(4)
      A0(3)=1.D+00+2.D+00*B(4)
      A0(4)=2.D+00*(1.D+00+TENSEL(2))+6.D+00*B(4)
      A0(5)=2.D+00*B(1)-B(2)
      A0(6)=2.D+00*B(2)-B(1)
      A0(7)=6.D+00*B(3)
      A0(8)=0.D+00
C
      EPS=1.E-15
      NENTRE=1
C
      CALL CRMC1D(MUDL,A0,4,EPS,NENTRE,1,A,NRETOU)
      CALL DRCR1D(MUDL,A,B0,4,1,3,B1)
C
      DNORM = B1(1)**2
      DDD   = B(1)**2
      DO 5 K=2,4
         DNORM = DNORM+B1(K)**2
         DDD   = DDD+B(K)**2
    5 CONTINUE
      DNORM=DNORM/DDD
      IF(DNORM.LE.1.D-20) GOTO 6
      DO 8 I=1,4
         B(I)=B(I)-B1(I)
    8 CONTINUE
      GOTO 9
    6 CONTINUE
      DO 7 J=1,3
         TAU(J)=B(J)-B1(J)
    7 CONTINUE
      END
