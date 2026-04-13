        SUBROUTINE DOPR3T(M,XM,I,NCGE,NDSDE,INING,NMAE,NSEL,NPO,NSDC,
     +NTFC,LTFC,CX,CY,CZ,ICRET,IACC,IAP,IAA,IA)
C **********************************************************************
C                      DOPR3T
C **********************************************************************
C PROJECTION D UN POINT D UN TRIANGLE SUR SOUS DOMAINE OU COURBE
C NDIM=3
C ----------------------------------------------------------------------
C PROGRAMMEUR : DANIELE LEROY IRIA 954 90 20
C ----------------------------------------------------------------------
C
C
          DIMENSION M(*),XM(*),CB(3),CX(*),CY(*),CZ(*),NTFC(*)
     +,CXX(3),CYY(3),CZZ(3),XXX(3)
           COMMON/TRAVA1/INN(29),IMPRE,IFILL(3)
           COMMON/BHAR/XX,YY,ZZ,NFR
       COMMON/DOELE/NNSTO,IANSTO,LNSTO,NCST0,IACST0,LCST0,NCST1,
     +IACST1,LCST1,NNST2,IANST2,LNST2,NCST2,IACST2,LCST2
C
          NL=NSEL+1
C
          DO 6500 J=NL,NPO
         INO=M(IA+J-NPO-1)
         IAC=IACC+3*(M(IAP+J)-1)
         XX=XM(IAC)
         YY=XM(IAC+1)
         ZZ=XM(IAC+2)
          NPIN=0
          NARE=0
          CB(2)=XM(ICRET+3*(J-1))
          CB(3)=XM(ICRET+3*(J-1)+1)
          CB(1)=1.D0-CB(2)-CB(3)
          DO 6010 JJ=1,3
          IF(CB(JJ).GT.1.E-4) GO TO 6010
C LE POINT EST SUR L ARETE NARE
          NARE=JJ+1
          GO TO 6020
 6010     CONTINUE
C LE POINT EST INTERNE
          NPIN=1
 6020    IF(NARE.EQ.4) NARE=1
        IF(NPIN.EQ.1) GO TO 6040
        IF(NMAE.EQ.0) GO TO 6040
C POINT SUR ARETE
          IF(LTFC.EQ.0) GO TO 6040
          NFR=M(IAA+NARE)
          DO 6030 INF=1,LTFC
          IF(NFR.EQ.NTFC(INF)) GO TO 6032
 6030     CONTINUE
          GO TO 6040
C PROJECTION SUR COURBE D UN POINT D UNE ARETE
 6032    XXX(1)=XX*1.125
         XXX(2)=YY*1.125
         XXX(3)=ZZ*1.125
          CALL VF01B(N3,2,XXX)
         AKMIN=1.E-3
         MAXFN=20
         IMPR1=IABS(IMPRE)
         N1=3
         N2=2
         N3=2
         CALL VMCON(N1,N2,N3,XXX,MAXFN,AKMIN,IMPR1,IMPR2)
           X=XXX(1)
           Y=XXX(2)
           Z=XXX(3)
           XM(IAC)=X
           XM(IAC+1)=Y
           XM(IAC+2)=Z
          GO TO 6500
C #######################################
C
 6040     IF(NSDC.EQ.0) GO TO 6500
         DO 6050 JJJ=1,3
         CXX(JJJ)=CX(JJJ)
         CYY(JJJ)=CY(JJJ)
         CZZ(JJJ)=CZ(JJJ)
 6050    CONTINUE
C
         CALL DOCOET(CXX,CYY,CZZ,A,B,C,DIST)
C
          MNSD=NSDC
         CALL PROJSC(X,Y,Z,A,B,C,DIST,XX,YY,ZZ,MNSD,NARE,I)
        IF(NPIN.EQ.0) GO TO 15
         XM(IAC)=X
         XM(IAC+1)=Y
         XM(IAC+2)=Z
         IF(NPIN.GE.1) GO TO 6500
C
   15   CALL DOSTOC(M,M(IANSTO),M(IACST0),M(IACST1),INO,IAC,XX,YY,ZZ,X,Y
     +,Z,NFR,NARE,I)
 6500   CONTINUE
          END
