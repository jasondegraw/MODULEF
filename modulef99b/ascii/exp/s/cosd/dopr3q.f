        SUBROUTINE DOPR3Q(M,XM,I,NCGE,NDSDE,INING,NMAE,NSEL,NPO,NSDC,
     +NTFC,LTFC,CX,CY,CZ,ICREQ,IACC,IAP,IAA,IA)
C **********************************************************************
C                      DOPR3Q
C **********************************************************************
C PROJECTION D UN POINT D UN QUADRANGLE SUR SOUS DOMAINE OU COURBE
C NDIM=3
C ----------------------------------------------------------------------
C PROGRAMMEUR : DANIELE LEROY IRIA 954 90 20
C ----------------------------------------------------------------------
C
C
          DIMENSION M(*),XM(*),CB(4),CX(*),CY(*),CZ(*),NTFC(*)
     +,CXX(4),CYY(4),CZZ(4),XXX(3),EPS(3)
       COMMON/TRAVA1/INN(29),IMPRE,IFILL(3)
       COMMON/DOELE/NNSTO,IANSTO,LNSTO,NCST0,IACST0,LCST0,NCST1,
     +IACST1,LCST1,NNST2,IANST2,LNST2,NCST2,IACST2,LCST2
          COMMON/BHAR/XX,YY,ZZ,NFR
C
        NL=NSEL+1
C
 7000   DO 7500 J=NL,NPO
        INO=M(IA+J-NPO-1)
        IAC=IACC+3*(M(IAP+J)-1)
        XX=XM(IAC)
        YY=XM(IAC+1)
        ZZ=XM(IAC+2)
        NPIN=0
        NARE=0
        CB(4)=XM(ICREQ+3*(J-1))
        CB(1)=XM(ICREQ+3*(J-1)+1)
        CB(2)=(1.D0-CB(4))
        CB(3)=(1.D0-CB(1))
        DO 7010 JJ=1,4
        IF(CB(JJ).GT.1E-4) GO TO 7010
C
        NARE=JJ
        GO TO 7020
 7010   CONTINUE
C LE POINT EST INTERNE
        NPIN=1
C
 7020      IF(NPIN.EQ.1) GO TO 7040
        IF(NMAE.EQ.0) GO TO 7040
C POINT SUR ARETE
           IF(LTFC.EQ.0) GO TO 7040
          NFR=M(IAA+NARE)
          DO 6030 INF=1,LTFC
          IF(NFR.EQ.NTFC(INF)) GO TO 6032
 6030     CONTINUE
          GO TO 7040
C PROJECTION SUR COURBE D UN POINT D UNE ARETE
 6032    XXX(1)=XX*1.125
         XXX(2)=YY*1.125
         XXX(3)=ZZ*1.125
          CALL VF01B(3,2,XXX)
C         DO 10 IO=1,3    OPTIM
C           EPS(IO)=1.E-3
C   10    CONTINUE
         AKMIN=1.E-3
         MAXFN=20
         IMPR1=IABS(IMPRE)
         IF(IMPRE.GT.0) IMPR1=0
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
          GO TO 7500
C #######################################
C
C
 7040     IF(NSDC.EQ.0) GO TO 7500
           DO 7050 JJJ=1,4
           CXX(JJJ)=CX(JJJ)
           CYY(JJJ)=CY(JJJ)
           CZZ(JJJ)=CZ(JJJ)
 7050      CONTINUE
C
          CALL DOCOEQ(CXX,CYY,CZZ,A,B,C,DIST,XX,YY)
C
        MNSD=NSDC
          CALL PROJSC(X,Y,Z,A,B,C,DIST,XX,YY,ZZ,MNSD,NARE,I)
          IF(NPIN.EQ.0) GO TO 16
          XM(IAC)=X
          XM(IAC+1)=Y
          XM(IAC+2)=Z
          IF(NPIN.GE.1) GO TO 7500
C   POINT SUR ARETE STOCK
   16    CALL DOSTOC(M,M(IANSTO),M(IACST0),M(IACST1),INO,IAC,XX,YY,ZZ,X,
     +Y,Z,NFR,NARE,I)
 7500    CONTINUE
          END
