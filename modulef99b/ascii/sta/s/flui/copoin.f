      SUBROUTINE COPOIN(IIP,IFP,JBP,IBU1,IBU2,JBU,IDEN,J21)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               DSTEER  INRIA
C ----------------------------------------------------------------------
C
C     LECTURE DES DONNES ET PARAMETRES
C
      DIMENSION IIP(*),IFP(*),JBP(*),IBU1(*),JBU(*),IDEN(*),J21(*),
     +IBU2(*)
      COMMON/NSC002/NSTP,NSTU,NSTU2,NTRI,NSIU,NSFU,NSIP,NSFP
C
C     CALCUL DES POINTERS ASSOCIES A T2 : BASE
C
      NSIU=0
      NSFU=0
      DO 60 I=1,NSTU
      NJ=IDEN(I)
      NI2=2*I
      NI1=NI2-1
      IF(NJ.NE.1) GO TO 20
C
C     SOMMET A L'INTERIEUR: NJ=1
C
      NSIU=NSIU+1
      IBU1(NSIU)=NI1
      IBU2(NSIU)=NI2
      JBU(I)=NSIU
      GO TO 60
C
C     SOMMET SUR GAMMA0   : NJ=2
C
   20 CONTINUE
      NSFU=NSFU+1
      JBU(I)=-NSFU
   60 CONTINUE
C
C     CALCUL DES POINTERS ASSOCIES A T1 : BASE - FRONTIERE
C
      NSIP=0
      NSFP=0
      DO 100 I=1,NSTP
      DO 70 J=1,NSTU
      IF(J21(J).NE.I) GO TO 70
      NJ=IDEN(J)
      GO TO 80
   70 CONTINUE
   80 CONTINUE
      IF(NJ.NE.1) GO TO 90
C
C     SOMMET A L'INTERIEUR
C
      NSIP=NSIP+1
      IIP(NSIP)=I
      JBP(I)=NSIP
      GO TO 100
C
C     SOMMET SUR LE BORD
C
   90 CONTINUE
      NSFP=NSFP+1
      IFP(NSFP)=I
      JBP(I)=-NSFP
  100 CONTINUE
C
      CALL COINTE
      END
