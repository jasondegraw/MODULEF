      SUBROUTINE MHDSOL(NU,COEFF,NS,NT,Y)
C ----------------------------------------------------------------------
C
C     SOUS-PROGRAMME MHDSOL
C
C ----------------------------------------------------------------------
C
C     BUT:
C     ---
C     CALCUL DE LA PRESSION MOYENNE (MESURE X1DX1DX2) ET MAXIMALE
C     ET CALCUL DE LA MESURE DU PLASMA
C
C     ARGUMENTS D'ENTREE:
C     ------------------
C     DONNEE DE LA TRIANGULATION PAR (NU,COEFF,NS,NT)
C     DONNEE DE Y(NS),FLUX EN CHAQUE POINT
C
C     FONCTIONS:
C     ---------
C     F0(J,U) J=1  (MU0*PRESSION)
C
C ----------------------------------------------------------------------
C     PROGRAMMEUR:     SERMANGE,INRIA,JANVIER 82
C ----------------------------------------------------------------------
C
      DOUBLE PRECISION AB,ABP
      DIMENSION NU(*),COEFF(*),Y(*)
      DIMENSION U(3),IP(3,3)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DATA IP/0,3,2,3,0,1,2,1,0/
   20 FORMAT(' MESURE DU PLASMA=',D11.3,' M**2')
   21 FORMAT(' INTEGRALE DE LA PRESSION=',E11.3,' MEGANEWTON=',
     +E11.3,' ATMOSPHERES*METRES**2')
   22 FORMAT(' PRESSION MOYENNE=',E11.3,' ATM'/
     +' PRESSION MAXIMALE=',E11.3,' ATM')
C
C     CALCUL DU MAX DE Y
      YMAX=0.
      DO 2 I=1,NS
      YMAX=AMAX1(YMAX,Y(I))
    2 CONTINUE
C     AB=MESURE DU PLASMA,ABP=INTEGRALE DE LA PRESSION
      AB=0.D0
      ABP=0.D0
C     BOUCLE SUR LES TRIANGLES
      JT2=-2
      JT3=-3
      DO 15 JT=1,NT
           JT2=JT2+2
           JT3=JT3+3
           AIRE=COEFF(JT2+1)
C     U(K),K=1,3 :VALEURS DE Y(I)+XX AUX NOEUDS DU TRIANGLE JT
C     CALCUL DE U1=MIN U(K), U3=MAX U(K),U2 = DERNIERE VALEUR
           U1=1.E30
           U3=-1.E30
           DO 6 K=1,3
                I=NU(K+JT3)
                U(K)=Y(I)
                IF(U(K).GE.U1) GO TO 5
                     K1=K
                     U1=U(K)
    5           IF(U(K).LT.U3) GO TO 6
                     K3=K
                     U3=U(K)
    6      CONTINUE
           K2=IP(K1,K3)
           U2=U(K2)
           IF(U3.LT.0.) GO TO 15
           IF(U1.LT.0.) GO TO 11
C CAS D'UN TRIANGLE AVEC U1 >=  0.
                     BA=F0(1,U1)+F0(1,U2)+F0(1,U3)
                     ABP=ABP+AIRE*BA/3.D0
                     AB=AB+AIRE
      GO TO 15
   11           CONTINUE
C CAS D'UN TRIANGLE AVEC U1 < 0. ET U3 >= 0.
                IF(U2.GE.0.) GO TO 13
                     C1=U3/(U3-U1)
                     C2=U3/(U3-U2)
                     AIREV=AIRE*C1*C2
                     AB=AB+AIREV
                     BA=F0(1,U3)+2.*F0(1,0.)
                     ABP=ABP+AIREV*BA/3.D0
      GO TO 15
   13                C2=-U1/(U2-U1)
                     C3=-U1/(U3-U1)
                     C=C2*C3
                     A3=U3/(U3-U1)
                     A2=1.-C
                     A0=2.-2.*C-A3
                     AB=AB+AIRE*(1.D0-C)
                     BA=A3*F0(1,U3)+A2*F0(1,U2)+A0*F0(1,0.)
                     ABP=ABP+AIRE*BA/3.D0
   15 CONTINUE
C     IMPRESSIONS
      RMU=10./(8.*ASIN(1.))
      RATM=0.101325
      WRITE (IMPRIM,20) AB
C     RABP EN MEGANEWTON,RABP1 EN ATMOSPHERES * METRES CARRES
      RABP=ABP*RMU
      RABP1=RABP/RATM
      WRITE (IMPRIM,21) RABP,RABP1
      RABP1=RABP1/AB
      RPMAX=F0(1,YMAX)*RMU/RATM
      WRITE (IMPRIM,22) RABP1,RPMAX
      END
