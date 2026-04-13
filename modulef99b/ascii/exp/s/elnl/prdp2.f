      SUBROUTINE PRDP2(NOTEL,TENSEL,XI,TAU,C,FI)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT: PROJECTION SUR LE CONVEXE DE DRUCKER-PRAGER
C  ---  DANS LE CAS APPROCHE BIDIM PAR CONTRAINTES OU
C       DEFORMATIONS PLANES EN UTILISANT LA METHODE DE NEWTON-RAPHSON
C       ( MODULE ELAPLA )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D APPEL :
C  ------------------
C  NOTEL       : OPTION DE L APPROCHE BIDIM : >0  : ISOTROPE
C                1  : CONTRAINTES PLANES , 2  : DEFORMATIONS PLANES
C               <0  : ANISOTROPE
C  TENSEL      : TABLEAU DES COEFFICIENTES D ELASTICITE
C  XI          : TENSEUR A PROJECTER
C  TAU         : RESULTAT DE LA PROJECTION EN SORTIE
C  C           : CONSTANTE DE COHESION DU MATERIAU
C  FI          : ANGLE DE FRICTION DU MATERIAU
C                (LES DEUX CONSTANTES SERVENT A DEFINIR LE
C                 CRITERE DE PLASTICITE DE DRUCKER-PRAGER)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : J.M. VIANO REY
C  ...................................................................
      DOUBLE PRECISION TENSEL(*),XI(*),TAU(*),C,FI,A0(16),B0(4),A(16),
     +       B(4),B1(4),DNORM,DDD,DD0,DD1,DD2,DD3,DD4,DD5,ALFA,CA
      DIMENSION MUDL(5)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DATA MUDL/0,1,4,9,16/
  100 FORMAT(' %% ERREUR PRDP2 : CAS ANISOTROPE NON PROGRAMME ')
  101 FORMAT(' %% ERREUR PRDP2 : CAS DEFORMATIONS PLANES NON PROGRAMME')
      IF ( NOTEL .LE. 0 ) THEN
         WRITE (IMPRIM,100)
         STOP
      END IF
      IF ( NOTEL .GE. 2 ) THEN
         WRITE (IMPRIM,101)
         STOP
      END IF
C
      ALFA = 2.D+00 * SIN(FI) / (3.D+00 - SIN(FI))
      CA   = 6.D+00 * C * COS(FI) / (3.D+00 - SIN(FI))
      DDD  = SQRT( XI(1)**2 + XI(2)**2 - XI(1)*XI(2) + 3.D+00*XI(3)**2)
     +     + ALFA * ( XI(1)+XI(2) ) - CA
      IF ( DDD .LE. 1D-03 ) THEN
         DO 11 JJ=1,3
            TAU(JJ) = XI(JJ)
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
      DD0 = SQRT(B(1)**2+B(2)**2-B(1)*B(2)+3.D+00*B(3)**2)
      DD1 = (B(1)-XI(1))-TENSEL(2)*(B(2)-XI(2))+2.D+00*B(4)*ALFA
      DD2 = (B(2)-XI(2))-TENSEL(2)*(B(1)-XI(1))+2.D+00*B(4)*ALFA
      DD3 = 2.D+00*(1.D+00+TENSEL(2))*(B(3)-XI(3))
      DD4 = 2.D+00*B(1)-B(2)
      DD5 = 2.D+00*B(2)-B(1)
      B0(1) = DD0*DD1+B(4)*DD4
      B0(2) = DD0*DD2+B(4)*DD5
      B0(3) = DD0*DD3+6.D+00*B(4)*B(3)
      B0(4) = DD0+ALFA*(B(1)+B(2))-CA
C
      A0(1) = DD4*DD1/(2.D+00*DD0)+DD0+2.D+00*B(4)
      A0(3) = DD5*DD1/(2.D+00*DD0)-TENSEL(2)*DD0-B(4)
      A0(7) = 6.D+00*B(3)*DD1/(2.D+00*DD0)
      A0(13)= 2.D+00*ALFA*DD0+DD4
C
      A0(2) = DD4*DD2/(2.D+00*DD0)-TENSEL(2)*DD0-B(4)
      A0(4) = DD5*DD2/(2.D+00*DD0)+DD0+2.D+00*B(4)
      A0(8) = 6.D+00*B(3)*DD2/(2.D+00*DD0)
      A0(14)= 2.D+00*ALFA*DD0+DD5
C
      A0(5) = DD4*DD3/(2.D+00*DD0)
      A0(6) = DD5*DD3/(2.D+00*DD0)
      A0(9) = 6.D+00*B(3)*DD3/(2.D+00*DD0)+2.D+00*(1.D+00+TENSEL(2))
     +      *DD0+6.D+00*B(4)
      A0(15)= 6.D+00*B(3)
C
      A0(10)= DD4/(2.D+00*DD0)+ALFA
      A0(11)= DD5/(2.D+00*DD0)+ALFA
      A0(12)= 6.D+00*B(3)/(2.D+00*DD0)
      A0(16)= 0.D+00
C
      EPS    = 1.E-15
      NENTRE = 1
C
      CALL CRMC3D(MUDL,A0,4,EPS,NENTRE,1,A,NRETOU)
      CALL DRCR3D(MUDL,A,B0,4,1,2,B1)
C
      DNORM = B1(1)**2
      DDD   = B(1)**2
      DO 5 K=2,4
         DNORM = DNORM+B1(K)**2
         DDD   = DDD+B(K)**2
    5 CONTINUE
      DNORM = DNORM/DDD
      IF ( DNORM .LE. 1.D-20 ) GOTO 6
      DO 8 I=1,4
         B(I)=B(I)-B1(I)
    8 CONTINUE
      GOTO 9
    6 CONTINUE
      DO 7 J=1,3
         TAU(J)=B(J)-B1(J)
    7 CONTINUE
      END
