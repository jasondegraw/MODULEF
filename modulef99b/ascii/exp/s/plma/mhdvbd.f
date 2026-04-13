      SUBROUTINE MHDVBD(IRA,NU,COEFF,NT,NAC,Z,S,Y,IMP,NMAX,EPS,XX)
C ----------------------------------------------------------------------
C
C     SOUS-PROGRAMME MHDVBD
C
C ----------------------------------------------------------------------
C
C     BUT:
C     ---
C     CALCUL DE LA VALEUR DU FLUX AU BORD POUR QUE L'ITERE SUIVANT
C     DEFINISSE UN COURANT DANS LE PLASMA EGAL A Z
C     METHODE NUMERIQUE:DICHOTOMIE
C
C     ARGUMENTS D'ENTREE:
C     ------------------
C     DONNEE DE LA TRIANGULATION PAR (IRA,NU,COEFF,NT,NAC)
C     DONNEE DE Z,LA QUANTITE DE COURANT IMPOSEE
C     DONNEE DE S,VALEUR D'UN FLUX CONSTANT SATISFAISANT LA CONTRAINTE
C     (Y(I),I=1,NAC): DIFFERENCE DE FLUX ENTRE L'INTERIEUR ET LE BORD
C     IMP: T IMPRESSION A CHAQUE ITERATION
C          F PAS D'IMPRESSION
C     NMAX:INUTILISE DANS MHDVBD(UTILISE DANS MHDVBN)
C     EPS=ECART SOUHAITE POUR ARRETER LES ITERATIONS
C
C     ARGUMENTS DE SORTIE:
C     -------------------
C     XX=VALEUR AU BORD
C
C
C ----------------------------------------------------------------------
C     PROGRAMMEUR:     SERMANGE,INRIA,JANVIER 82
C ----------------------------------------------------------------------
C
      DOUBLE PRECISION AB
      LOGICAL IMP
      DIMENSION IRA(*),NU(*),COEFF(*),Y(*)
      DIMENSION U(3),IP(3,3),AIRE(2)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DATA IP/0,3,2,3,0,1,2,1,0/
   21 FORMAT(' LA VALEUR AU BORD EST ENCADREE PAR:'/
     +' XXMIN=',E15.7,5X,'XXMAX=',E15.7)
   22 FORMAT(1X,'NUMERO D''ITERATION=',I6,5X,'XX=',E15.7,5X,'F=',
     +D15.7)
   24 FORMAT(' CALCUL DE LA VALEUR AU BORD PAR DICHOTOMIE')
C
      IF(IMP) WRITE (IMPRIM,24)
C     CALCUL DU MIN ET DU MAX DE Y ,QUI VAUT 0 SUR LE BORD
      YMIN=0.
      YMAX=0.
      DO 2 I=1,NAC
      YMIN=MIN(YMIN,Y(I))
      YMAX=MAX(YMAX,Y(I))
    2 CONTINUE
C     CALCUL D'UN ENCADREMENT (EXACT)  DE XX
C     REMARQUER QUE CET ENCADREMENT DIFFERE DE CELUI (PERTURBE) DE MHDVB
      XX1=S-YMAX-EPS/2.
      XX2=S-YMIN+EPS/2.
      IF(IMP) WRITE (IMPRIM,21) XX1,XX2
      XX=0.5*(XX1+XX2)
C     DEBUT DES ITERATIONS
C     AB=VALEUR DE LA FONCTION A ANNULER
C     XX VALEUR OU EST CALCULEE LA FONCTION
      N=0
    1 N=N+1
      AB=-Z
C     BOUCLE SUR LES TRIANGLES
      JT2=-2
      JT3=-3
      DO 15 JT=1,NT
           JT2=JT2+2
           JT3=JT3+3
           AIRE(1)=COEFF(JT2+1)
           AIRE(2)=COEFF(JT2+2)
C     U(K),K=1,3 :VALEURS DE Y(I)+XX AUX NOEUDS DU TRIANGLE JT
C     CALCUL DE U1=MIN U(K), U3=MAX U(K),U2 = DERNIERE VALEUR
           U1=1.E30
           U3=-1.E30
           DO 6 K=1,3
                I=NU(K+JT3)
                II=IRA(I)
                U(K)=XX
                IF(II.NE.0) U(K)=Y(II)+XX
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
                DO 10 J=1,2
                AIR3=AIRE(J)/3.
                BA=F1(J,U1)+F1(J,U2)+F1(J,U3)
                AB=AB+AIR3*BA
   10           CONTINUE
      GO TO 15
   11           CONTINUE
C CAS D'UN TRIANGLE AVEC U1 < 0. ET U3 >= 0.
                IF(U2.GE.0.) GO TO 13
                     C1=U3/(U3-U1)
                     C2=U3/(U3-U2)
                     C=C1*C2
                     DO 12 J=1,2
                     F1J0=F1(J,0.)
                     CA=AIRE(J)*C/3.
                     AB=AB+CA*(F1(J,U3)+2.*F1J0)
   12                CONTINUE
      GO TO 15
   13                C2=-U1/(U2-U1)
                     C3=-U1/(U3-U1)
                     C=C2*C3
                     A3=U3/(U3-U1)
                     A2=1.-C
                     A0=2.-2.*C-A3
                     DO 14 J=1,2
                     AIR3=AIRE(J)/3.
                     F1J0=F1(J,0.)
                     AB=AB+AIR3*(A3*F1(J,U3)+A2*F1(J,U2)+A0*F1J0)
   14                CONTINUE
   15 CONTINUE
      IF(IMP) WRITE (IMPRIM,22) N,XX,AB
C     PREMIER TEST D'ARRET
      IF(ABS(AB).LE.EPS) RETURN
C     CHOIX DES NOUVEAUX XX1,XX2
      IF(AB.GE.0.D0) GO TO 16
      XX1=XX
      GO TO 17
   16 XX2=XX
C     CALCUL DU NOUVEAU MILIEU DE XX1 ET XX2
   17 XX=0.5*(XX1+XX2)
C     DEUXIEME TEST D'ARRET
      AX=AMAX1(1.,XX)
      DX=(XX2-XX1)/AX
      IF(DX.GT.EPS) GO TO 1
      END
