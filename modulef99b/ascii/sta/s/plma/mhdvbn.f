      SUBROUTINE MHDVBN(IRA,NU,COEFF,NT,NAC,Z,S,Y,IMP,NMAX,EPS,XX)
C ----------------------------------------------------------------------
C
C     SOUS-PROGRAMME MHDVBN
C
C ----------------------------------------------------------------------
C
C     BUT:
C     ---
C     CALCUL DE LA VALEUR DU FLUX AU BORD POUR QUE L'ITERE SUIVANT
C     DEFINISSE UN COURANT DANS LE PLASMA EGAL A Z
C     METHODE NUMERIQUE:NEWTON
C
C     ARGUMENTS D'ENTREE:
C     ------------------
C     DONNEE DE LA TRIANGULATION PAR (IRA,NU,COEFF,NT,NAC)
C     DONNEE DE Z,LA QUANTITE DE COURANT IMPOSEE
C     DONNEE DE S,VALEUR D'UN FLUX CONSTANT SATISFAISANT LA CONTRAINTE
C     (Y(I),I=1,NAC): DIFFERENCE DE FLUX ENTRE L'INTERIEUR ET LE BORD
C     IMP: T IMPRESSION A CHAQUE ITERATION
C          F PAS D'IMPRESSION
C     NMAX=NOMBRE MAXIMUM D'ITERATIONS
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
      DOUBLE PRECISION AB,ABD
      LOGICAL IMP
      DIMENSION IRA(*),NU(*),COEFF(*),Y(*)
      DIMENSION U(3),IP(3,3),AIRE(2)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DATA IP/0,3,2,3,0,1,2,1,0/
   20 FORMAT(' LE FLUX EST PLAT:'/
     +' YMIN=',E15.7,5X,'YMAX=',E15.7,5X,'XX=',E15.7)
   21 FORMAT(' LA VALEUR AU BORD EST ENCADREE PAR:'/
     +' XXMIN=',E15.7,5X,'XXMAX=',E15.7)
   22 FORMAT(1X,'NUMERO D''ITERATION=',I6,5X,'XX=',E15.7,5X,'F=',
     +D15.7,5X,'FD=',D15.7)
   23 FORMAT(' LA METHODE DE NEWTON NE CONVERGE PAS'/
     +' NOMBRE D''ITERATIONS=',I6,5X,'ECART RELATIF=',E11.3)
   24 FORMAT(' CALCUL DE LA VALEUR AU BORD PAR LA METHODE DE NEWTON')
C
      IF(IMP) WRITE (IMPRIM,24)
C     CALCUL DU MIN ET DU MAX DE Y ,QUI VAUT 0 SUR LE BORD
      YMIN=0.
      YMAX=0.
      DO 2 I=1,NAC
      YMIN=MIN(YMIN,Y(I))
      YMAX=MAX(YMAX,Y(I))
    2 CONTINUE
C     CAS D'UN FLUX PLAT
      IF(YMAX-YMIN.GT.EPS) GO TO 3
      XX=S
      IF(IMP) WRITE (IMPRIM,20) YMIN,YMAX,XX
      RETURN
    3 CONTINUE
C     CALCUL D'UN ENCADREMENT DE XX,PERTURBE DE FACON A CE QUE ABD.NE.0
      XXMIN=S-YMAX+EPS/2.
      XXMAX=S-YMIN-EPS/2.
      IF(IMP) WRITE (IMPRIM,21) XXMIN,XXMAX
C     DEBUT DES ITERATIONS
C     AB=VALEUR DE LA FONCTION A ANNULER
C     ABD=VALEUR DE SA DERIVEE
      N=0
    1 N=N+1
      AB=-Z
      ABD=0.D0
C     SI ON N'A PAS XXMIN<=XX<=XXMAX, ON FAIT XX=XXMAX
      IF(XX.LT.XXMIN.OR.XX.GT.XXMAX) XX=XXMAX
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
                BA=F2(J,U1)+F2(J,U2)+F2(J,U3)
                ABD=ABD+AIR3*BA
   10           CONTINUE
      GO TO 15
   11           CONTINUE
C CAS D'UN TRIANGLE AVEC U1 < 0. ET U3 >= 0.
C LA VALEUR DU SAUT DE F1(1,S) ET F1(2,S) EN S=O. CONTRIBUE DANS LA DERI
                IF(U2.GE.0.) GO TO 13
                     C1=U3/(U3-U1)
                     C2=U3/(U3-U2)
                     C=C1*C2
                     CD=C1/(U3-U2)
                     DO 12 J=1,2
                     F1J0=F1(J,0.)
                     ABD=ABD+2.*AIRE(J)*CD*F1J0
                     CA=AIRE(J)*C/3.
                     AB=AB+CA*(F1(J,U3)+2.*F1J0)
                     ABD=ABD+CA*(F2(J,U3)+2.*F2(J,0.))
   12                CONTINUE
      GO TO 15
   13                C2=-U1/(U2-U1)
                     C3=-U1/(U3-U1)
                     C=C2*C3
                     CD=C2/(U3-U1)
                     A3=U3/(U3-U1)
                     A2=1.-C
                     A0=2.-2.*C-A3
                     DO 14 J=1,2
                     AIR3=AIRE(J)/3.
                     F1J0=F1(J,0.)
                     ABD=ABD+2.*AIRE(J)*CD*F1J0
                     AB=AB+AIR3*(A3*F1(J,U3)+A2*F1(J,U2)+A0*F1J0)
                     ABD=ABD+AIR3*(A3*F2(J,U3)+A2*F2(J,U2)+A0*F2(J,0.))
   14                CONTINUE
   15 CONTINUE
      IF(IMP) WRITE (IMPRIM,22) N,XX,AB,ABD
      IF(ABS(ABD).LT.1.D-30) WRITE (IMPRIM,22) N,XX,AB,ABD
      XD=-AB/ABD
      XX=XX+XD
      YM=ABS(XX)
      YM=AMAX1(YM,1.)
C     TEST SUR LA VARIATION RELATIVE DE XX
      XD=ABS(XD)/YM
      IF(XD.LE.EPS) RETURN
      IF(N.GE.NMAX) GO TO 16
      GO TO 1
   16 WRITE (IMPRIM,23) N,XD
      STOP
      END
