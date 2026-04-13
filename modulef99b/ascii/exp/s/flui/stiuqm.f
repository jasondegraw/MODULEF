      SUBROUTINE STIUQM(QI,IIP,IFP,ADFP,LBFP,MINP,ED)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               D. STEER  INRIA
C               C. BOURGOIN  -  STAGE SNCF  -
C ----------------------------------------------------------------------
C
C      EN ENTREE   QI  CONTIENT :
C           ---    CONTRIBUTION DE  DIV( U ) . QJ   POUR LES POINTS
C                  FRONTALIERS
C           ---    SOLUTION DE  3.OPE  POUR LES POINTS INTERNES
C
C      EN SORTIE   QI CONTIENT :
C           ---    CONTRIBUTION DE
C                  INT( GRAD(PSI).GRAD(QJ) )   -   INT( DIV(U).QJ )
C                  POUR LES POINTS FRONTALIERS
C
C      VECTEUR AUXILIAIRE DE CALCUL    ED
C
C     CALCUL DE L'INTEGRAL DU DEUXIEME MEMBRE DE (E)
C
      DOUBLE PRECISION QI(*),ADFP(*),SUM,ED(*)
      DIMENSION IIP(*),IFP(*),LBFP(*),MINP(*)
      COMMON/NSC002/NSTP,NSTU,NSTU2,NTRI,NSIU,NSFU,NSIP,NSFP
C
C
C     INITIALISATION AVEC LA CONTRIBUTION DE :  -(DIV(U),BASE)
C
      DO 10 I=1,NSFP
      NI=IFP(I)
      ED(I)=-QI(NI)
      QI(NI)=0.
   10 CONTINUE
C
C     CONTRIBUTION DE GRAD(QI)*GRAD(BASE)
C
      DO 30 I=1,NSFP
      LIMI=LBFP(I)+1
      LIMS=LBFP(I+1)
      NI=MINP(I)
      SUM=0.
      DO 20 J=LIMI,LIMS
      SUM=SUM+ADFP(J)*QI(NI)
      NI=NI+1
   20 CONTINUE
      ED(I)=ED(I)+SUM
   30 CONTINUE
C
C     REDISTRIBUTION DANS QI
C
      DO 40 I=1,NSFP
      NI=IFP(I)
      QI(NI)=ED(I)
   40 CONTINUE
      END
