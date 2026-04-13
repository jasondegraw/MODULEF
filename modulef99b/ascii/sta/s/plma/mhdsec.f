      SUBROUTINE MHDSEC(IRA,NU,COEFF,NS,NT,NAC,RO,EPS,Y,B,LBO)
C ----------------------------------------------------------------------
C
C     SOUS-PROGRAMME MHDSEC
C
C ----------------------------------------------------------------------
C
C     BUT:
C     ---
C     CALCUL DU SECOND MEMBRE
C
C     ARGUMENTS D'ENTREE:
C     ------------------
C     DONNEE DE LA TRIANGULATION (IRA,NU,COEFF,NS,NT,NAC)
C     Y(I),I=1,NS:VALEUR DE Y EN CHAQUE SOMMET
C     RO: DONNEE RELATIVE A S
C     EPS: CRITERE DE FLUX NUL
C
C     ARGUMENTS DE SORTIE:
C     -------------------
C     B(I),I=1,NAC: PRODUITS SCALAIRES DU SECOND MEMBRE AVEC LES FONCTIO
C     DE BASE
C     LBO(T/F) LE FLUX EST (RESP. N'EST PAS) POSITIF SUR UNE PARTIE
C     D'UN TRIANGLE FRONTALIER AVEC C.L. DE DIRICHLET
C
C ----------------------------------------------------------------------
C     PROGRAMMEUR: MICHEL SERMANGE,INRIA,JANVIER 82
C ----------------------------------------------------------------------
C
      DOUBLE PRECISION S,CO6,CO12,C,C1,C2,C3,C4,C5,C6,C7,C8,C9,BB(3)
      LOGICAL LBO,LII
      DIMENSION IRA(*),NU(*),COEFF(*),Y(*),B(*)
      DIMENSION COEF(2),U(3),FF(3),IP(3,3)
      DATA IP/0,3,2,3,0,1,2,1,0/
C
      LBO=.FALSE.
      DO 1 I=1,NAC
    1 B(I)=0.
C     CAS D'UN FLUX NUL
      YMAX=0.
      DO 31 I=1,NS
      YI=ABS(Y(I))
   31 YMAX=AMAX1(YI,YMAX)
      IF(YMAX.GT.EPS) GO TO 35
      LBO=.TRUE.
C     LE FLUX NUL CORRESPOND A LA DISCONTINUITE DE X1*F1(1,.)+1/X1 *F1(2
C     ON MULTIPLIE ALORS CETTE FONCTION PAR RO=Z/(ST1*F1(1,0.)+ST2*F1(2,
      JT3=-3
      JT2=-2
      DO 32 JT=1,NT
      JT3=JT3+3
      JT2=JT2+2
      COEF(1)=COEFF(JT2+1)
      COEF(2)=COEFF(JT2+2)
      CF=RO*(COEF(1)*F1(1,0.)+COEF(2)*F1(2,0.))/3.
      DO 32 K=1,3
      I=NU(JT3+K)
      I=IRA(I)
      IF(I.EQ.0) GO TO 32
      B(I)=B(I)+CF
   32 CONTINUE
      RETURN
C     CAS D'UN FLUX NON NUL,SUPPOSE NE PAS AVOIR DE PLATEAU POUR LA VALE
C     0 (GENERIQUEMENT AU COURS DES ITERATIONS)
   35 CONTINUE
C     BOUCLE SUR LES TRIANGLES
      JT3=-3
      JT2=-2
      DO 30 JT=1,NT
      JT3=JT3+3
      JT2=JT2+2
C     U(K),K=1,3:VALEUR DE Y AUX NOEUDS DU TRIANGLE JT
C     U1=MIN U(K),U3=MAX U(K),U2=VALEUR INTERMEDIAIRE
      U1=1.E30
      U3=-1.E30
      DO 3 K=1,3
      I=NU(K+JT3)
      U(K)=Y(I)
      IF(U(K).GE.U1) GO TO 2
      K1=K
      U1=U(K)
    2 IF(U(K).LT.U3) GO TO 3
      K3=K
      U3=U(K)
    3 CONTINUE
      K2=IP(K1,K3)
      U2=U(K2)
C     CAS D'UN TRIANGLE AVEC U3<0.
      IF(U3.LT.0.) GO TO 30
C     CAS D'UN TRIANGLE AVEC U3>=0.
      COEF(1)=COEFF(JT2+1)
      COEF(2)=COEFF(JT2+2)
C     LES PRODUITS SCALAIRES SONT CALCULES DANS BB(K),K=1,3
      DO 4 K=1,3
    4 BB(K)=0.D0
      IF(U1.LT.0.) GO TO 15
C     CAS D'UN TRIANGLE AVEC U1>=0.
      DO 10 J=1,2
      CO12=COEF(J)/12.D0
      DO 11 K=1,3
   11 FF(K)=F1(J,U(K))
      S=FF(1)+FF(2)+FF(3)
      DO 12 K=1,3
      BB(K)=BB(K)+CO12*(FF(K)+S)
   12 CONTINUE
   10 CONTINUE
      GO TO 25
   15 CONTINUE
C     CAS D'UN TRIANGLE AVEC U1<0. ET U3>=0.
      IF(U2.GE.0.) GO TO 20
      C1=U3/(U3-U1)
      C2=U3/(U3-U2)
      C=C1*C2/12.D0
      C3=4.-C1-C2
      C4=0.D0
      DO 16 J=1,2
      CO12=COEF(J)*C
      FF0=F1(J,0.)
      FF1=3.*FF0+F1(J,U3)
      C4=C4+CO12*FF1
      BB(K3)=BB(K3)+CO12*(-4.*FF0+FF1*C3)
   16 CONTINUE
      BB(K1)=C4*C1
      BB(K2)=C4*C2
      GO TO 25
   20 CONTINUE
C     CAS D'UN TRIANGLE AVEC U1<0.,U2>=0.,U3>=0.
      C2=U2/(U2-U1)
      C3=U3/(U3-U1)
      C4=(1.D0-C3)*C2
      C5=C3*C3
      C6=(C2+C3)*C4
      C7=(1.D0-C2)*C4
      C8=(1.D0-C3)*C3
      C9=(1.D0-C3)*C4
      DO 21 J=1,2
      CO6=COEF(J)/6.D0
      D0=F1(J,0.)
      FF2=F1(J,U2)
      FF3=F1(J,U3)
      D1=(FF2+FF3)/2.
      D2=(D0+FF3)/2.
      D3=(D0+FF2)/2.
      BB(K1)=BB(K1)+CO6*((D2+D3)*C5+(D0+D3)*C6)
      BB(K2)=BB(K2)+CO6*((D1+D3)*C3+(D0+D3)*C7+2.*D3*C4)
      BB(K3)=BB(K3)+CO6*((D1+D2)*C3+(D2+D3)*C8+(D0+D3)*C9)
   21 CONTINUE
C     CALCUL DE B(I)
   25 CONTINUE
      DO 26 K=1,3
      I=NU(K+JT3)
      II=IRA(I)
      LII=II.EQ.0
      LBO=LBO.OR.LII
      IF(LII) GO TO 26
      B(II)=B(II)+BB(K)
   26 CONTINUE
   30 CONTINUE
      END
