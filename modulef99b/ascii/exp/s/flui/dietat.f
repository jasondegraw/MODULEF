      SUBROUTINE DIETAT(U,F,SI,SM,COUT,IBU1,IBU2,JBU,ADIU,LBAU,
     + AJAI,VAR,NSU,J21,ITRI,IQUA,X,Y)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               DSTEER  INRIA
C               BOUGOIN  -  STAGE SNCF -
C ----------------------------------------------------------------------
C
C     CALCUL DE  SI  SOLUTION DE L'EQUATION 2.GRADCO
C
C     EN ENTREE :
C                  U        CONTIENT  U(N)
C                  F        CONTIENT LE SECOND MEMBRE CONSTANT AU COURS
C                           DES ITERATIONS  GRADIENT-CONJUGUE
C                  LES PARAMETRES HABITUELS...
C
C     EN SORTIE :
C                  SI
C                  SM       CONTIENT LE SECOND MEMBRE DE L'EQUATION
C                           2.GRADCO
C                  COUT     CONTIENT J( U )
C                                  =   ((( SI( U ) , SI( U ) )))
C
C     ATTENTION :  LE SOUS PROGRAMME  ASSESM  APPELE AVEC ICOD=2
C                  N'UTILISE PAS SON DEUXIEME ARGUMENT (VECTEUR
C                  PRESSION) ON NE PASSE DONC QU'UN REEL EN
C                  ARGUMENT
C
C
C ----------------------------------------------------------------------
C
      DOUBLE PRECISION U(*),F(*),SI(*),GRAD(6,2),ADIU(*),AK2,AK3,EPS,
     +AJAI(2,2,*),VAR(2,*),CI1,CI2,COIP,CJ,CK,COUT,AUX,ANU,
     +DETA,SUR2,COE1,COE2,COE3,
     +CI,ALPHA,SM(*)
       DIMENSION IBU1(*),IBU2(*),JBU(*),NSU(6,*),LBAU(*)
     +,X(*),Y(*),J21(*),ITRI(6,*),IQUA(8,*)
      COMMON/NSC106/ CI1(3,6),CI2(3,6),COIP,CI(6),CJ(6),CK(3)
      COMMON/NSC001/ANU,AK2,AK3,ALPHA,EPS,NTMA,NCOI,NIGR
      COMMON/NSC002/NSTP,NSTU,NSTU2,NTRI,NSIU,NSFU,NSIP,NSFP
C
C     INITIALISATIONS
C
      DO 5 I=1,NSTU2
      SI(I)=0.
    5 CONTINUE
C
C     CALCUL DU MEMBRE DE DROITE
C
C         TERME  2 * ALPHA * INTEGRALE( U , V )
C
      CALL ASSMUV(U,SI,VAR,NSU,X,Y,J21,ITRI,IQUA)
C
C
C         TERME  2/3 * NU * INTEGRALE( GRAD U , GRAD V )
C         ET     2 * INTEGRALE( ( U GRAD ) U , V )
C
      ICOD=2
      COE1=2.*ANU/3.
      COE2=2.
      CALL ASSESM(U,U,SI,ICOD,COE1,COE2,COE3,AJAI,VAR,NSU,
     +            J21,ITRI,IQUA,X,Y)
C
C
      DO 110 J=1,NSTU2
      SI(J)=SI(J)-F(J)
  110 CONTINUE
C
C      COPIE DE SI DANS SM
C
      DO 111 I=1,NSTU2
  111 SM(I)=SI(I)
C
C     RESOLUTION DU SYSTEME
C
      CALL DESREB(SI,IBU1,ADIU,LBAU,NSIU)
      CALL DESREB(SI,IBU2,ADIU,LBAU,NSIU)
C
C     ZERO AU DEHORS DE LA BASE ET CALCUL DU COUT
C
      DO 120 J=1,NSTU2
      NJ1=(J+1)/2
      IF(JBU(NJ1).LE.0) SI(J)=0.
  120 CONTINUE
      CALL DIPROD(SI,SM,COUT)
      END
