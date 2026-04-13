      SUBROUTINE NCSTOK(U12,P,U,FU,FP,JBP,AJAI,VAR,NSU,JBU,
     +J21,ITRI,IQUA,X,Y,Z)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               D. STEER  INRIA
C               C. BOURGOIN  -  STAGE  SNCF  -
C ----------------------------------------------------------------------
C
C     CALCUL D'UNE ITERATION DE LA METHODE DE LEVEQUE - OLIGER
C     PROBLEME : STOKES
C
C     PROCEDURE CHARGEE DU CALCUL DES SECONDS MEMBRES DU PROBLEME DE
C     DE STOKES
C
C     EN ENTREE :
C              U
C              FU   :  CONTRIBUTION A  U12  DU A LA FORCE EXTERIEURE
C              FP   :  CONTRIBUTION A  P    DU A LA FORCE EXTERIEURE
C
C     EN SORTIE :
C              U12   CONTIENT LE SECOND MEMBRE DE   2.STO
C              P     CONTIENT LE SECOND MEMBRE DE   1.STO
C
C ----------------------------------------------------------------------
      DOUBLE PRECISION U(*),P(*),FU(*),FP(*),U12(*),Z(*),
     +AJAI(2,2,*),VAR(2,*),CI1,CI2,COIP,CI,CJ,CK,ANU,AK2,
     +AK3,ALPHA,EPS,COE1,COE2,COE3
      DIMENSION JBP(*),NSU(6,*),J21(*),ITRI(6,*),IQUA(8,*),JBU(*)
      DIMENSION X(*),Y(*)
      COMMON/NSC106/ CI1(3,6),CI2(3,6),COIP,CI(6),CJ(6),CK(3)
      COMMON/NSC002/NSTP,NSTU,NSTU2,NTRI,NSIU,NSFU,NSIP,NSFP
      COMMON/NSC001/ANU,AK2,AK3,ALPHA,EPS,NTMA,NCOI,NIGR
C
C     INITIALISATIONS
C
      DO 10 I=1,NSTU2
      U12(I)=0.
   10 CONTINUE
      DO 20 I=1,NSTP
      P(I)=0.
   20 CONTINUE
C
      CALL ASSMUV(U,U12,VAR,NSU,X,Y,J21,ITRI,IQUA)
C
C
      ICOD=3
      COE1=-ANU/3.
      COE2=-1.
      COE3=-1.
      CALL ASSESM(U,P,U12,ICOD,COE1,COE2,COE3,AJAI,VAR,NSU,J21,
     +            ITRI,IQUA,X,Y)
C
C
      DO 140 J=1,NSTU2
      NJ1=(J+1)/2.
      IF(JBU(NJ1).LE.0) U12(J)=0.
      U12(J)=U12(J)+FU(J)+Z(J)
  140 CONTINUE
      DO 150 J=1,NSTP
      P(J)=P(J)+FP(J)
      IF(JBP(J).LE.0) P(J)=0.
  150 CONTINUE
      END
