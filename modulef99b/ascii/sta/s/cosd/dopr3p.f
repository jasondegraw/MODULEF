      SUBROUTINE DOPR3P(M,XM,I,NCGE,NDSDE,INING,NMAE,NSEL,NPO,NTSC,LTSC,
     +NTFC,LTFC,CX,CY,CZ,ICREP,IACC,IAP,IAA,IA)
C **********************************************************************
C                      DOPR3P
C **********************************************************************
C PROJECTION D UN POINT D UN PENTAEDRE SUR SURFACE OU COURBE
C NDIM=3
C ----------------------------------------------------------------------
C PROGRAMMEUR : DANIELE LEROY IRIA 954 90 20
C ----------------------------------------------------------------------
C
C
          DIMENSION M(*),XM(*),CB(7),CX(*),CY(*),CZ(*),NTSC(*),NTFC(*)
     +,CXX(4),CYY(4),CZZ(4),IFAP1(20),IFAP2(20),IFAP3(20)
     +,XXX(3),EPS(3)
       COMMON/TRAVA1/INN(29),IMPRE,IFIL(3)
       COMMON/BHAR/XX,YY,ZZ,NFR
       COMMON/DOELE/NNSTO,IANSTO,LNSTO,NCST0,IACST0,LCST0,NCST1,
     +IACST1,LCST1,NNST2,IANST2,LNST2,NCST2,IACST2,LCST2
       DATA IFAP1/2,4,1,0,2,3,6,5,5,7,3,1,2,4,1,0,5,1,3,2/
       DATA IFAP2/1,2,3,0,4,9,6,3,1,5,7,4,7,8,9,0,2,6,8,5/
       DATA IFAP3/1,3,2,0,1,4,6,3,1,2,5,4,4,5,6,0,2,3,6,5/
C
           NL=NSEL+1
           DO 9500 J=NL,NPO
           INO=M(IA+J-NPO-1)
           IAC=IACC+3*(M(IAP+J)-1)
           XX=XM(IAC)
           YY=XM(IAC+1)
           ZZ=XM(IAC+2)
           NPIN=0
           NFACE=0
           NARE=0
           NFR=0
           IFR=0
           CB(1)=XM(ICREP+3*(J-1))
           CB(2)=XM(ICREP+3*(J-1)+1)
           CB(5)=XM(ICREP+3*(J-1)+2)
           CB(3)=1.D0-CB(5)
           CB(4)=1.D0-CB(1)-CB(2)
           CB(6)=1.D0-CB(2)
            CB(7)=1.D0-CB(1)
          NFAC=1
          DO 932 K1=1,2
          DO  9010 JJ=NFAC,5
          IF(CB(JJ).GT.1.E-4) GO TO 9010
C LE POINT EST SUR L A FACE NFACE
          NFACE=JJ+1
          GO TO 9020
 9010     CONTINUE
 9020     IF(NFACE.EQ.6) NFACE=1
          NFAC=JJ+1
C
C RECHERCHE SI PONT INTERNE OU SUR ARETE
           DO 9030 JJJ=1,4
           J1=(JJJ+4*(NFACE-1))
           JX=IFAP1(J1)
           IF(JX.EQ.0) GO TO 9030
           IF(CB(JX).GT.1.E-4) GO TO 9030
           NARE=IFAP2(J1)
           GO TO 9050
 9030      CONTINUE
           NPIN=1
           IF(NFACE.EQ.0) NPIN=2
C RECHERCHE DU N DE REF
 9050      IF(NPIN.EQ.0) GO TO 9060
C POINT INTERNE
           IF(NPIN.EQ.2.OR.INING.EQ.2)  GO TO 9500
C #######################
          IFR=M(IAA+NFACE)
          GO TO 9070
C POINT SUR ARETE N DE REF D L ARETE
 9060     IF(INING.EQ.2) NFR=M(IAA+NARE)
          IF(INING.EQ.1) NFR=M(IAA+NARE+5)
          IF(INING.EQ.1) IFR=M(IAA+NFACE)
          IF(LTFC.EQ.0.OR.NFR.EQ.0) GO TO 9070
          DO 9075 INTFC=1,LTFC
          IF(NFR.EQ.NTFC(INTFC)) GO TO 9082
 9075     CONTINUE
C
 9070     IF(IFR.EQ.0.OR.LTSC.EQ.0) GO TO 931
          DO 8590 INTSC=1,LTSC
          IF(IFR.EQ.NTSC(INTSC)) GO TO 9099
 8590     CONTINUE
          IF(NPIN.EQ.1) GO TO 9500
              GO TO 931
 9082         XXX(1)=XX
              XXX(2)=YY
              XXX(3)=ZZ
              CALL VF01B(3,2,XXX)
C              DO 10 IO=1,3     OPTIM
C   10         EPS(IO)=1.E-3
              AKMIN=1.E-3
              IMPR1=IABS(IMPRE)
              IF(IMPRE.GT.0) IMPR1=0
              MAXFN=40
              N1=3
              N2=2
              N3=2
              CALL VMCON(N1,N2,N3,XXX,MAXFN,AKMIN,IMPR1,IMPR2)
           XM(IAC)=XXX(1)
           XM(IAC+1)=XXX(2)
           XM(IAC+2)=XXX(3)
            GO TO 9500
 9099       GO TO (9100,9120,9120,9100,9120),NFACE
C FACE TRIANGLE
 9100         DO 9110    JJJ=1,3
              CXX(JJJ)=CX(IFAP3(JJJ+4*(NFACE-1)))
              CYY(JJJ)=CY(IFAP3(JJJ+4*(NFACE-1)))
              CZZ(JJJ)=CZ(IFAP3(JJJ+4*(NFACE-1)))
 9110         CONTINUE
C
         CALL DOCOET(CXX,CYY,CZZ,A,B,C,DIST)
C
         CALL PROJSC(X,Y,Z,A,B,C,DIST,XX,YY,ZZ,IFR,NARE,I)
         IF(NPIN.EQ.0) GO TO 15
         XM(IAC)=X
         XM(IAC+1)=Y
         XM(IAC+2)=Z
         IF(NPIN.GE.1) GO TO 9500
C POINT SUR ARETE STOCK
C
   15    CALL DOSTOC(M,M(IANSTO),M(IACST0),M(IACST1),INO,IAC,XX,YY,ZZ,X,
     +Y,Z,NFR,NARE,I)
           GO TO 932
C FACE  QUADRANGLE
 9120    DO 9130 JJJ=1,4
          CXX(JJJ)=CX(IFAP3(JJJ+4*(NFACE-1)))
          CYY(JJJ)=CY(IFAP3(JJJ+4*(NFACE-1)))
          CZZ(JJJ)=CZ(IFAP3(JJJ+4*(NFACE-1)))
 9130    CONTINUE
         CALL DOCOEQ(CXX,CYY,CZZ,A,B,C,DIST,XX,YY)
         CALL PROJSC(X,Y,Z,A,B,C,DIST,XX,YY,ZZ,IFR,NARE,I)
         IF(NPIN.EQ.0) GO TO 16
         XM(IAC)=X
         XM(IAC+1)=Y
         XM(IAC+2)=Z
          GO TO 9500
C POINT SUR ARETE STOCK
C
   16    CALL DOSTOC(M,M(IANSTO),M(IACST0),M(IACST1),INO,IAC,XX,YY,ZZ,X,
     +Y,Z,IFR,NARE,I)
          GO TO 932
  931     IF(NPIN.EQ.1) GO TO 9500
          IF(NFR.EQ.0) GO TO 932
          CALL DOSTS(M(IANST2),M(IACST2),XX,YY,ZZ,IAC,INO)
C
  932     CONTINUE
 9500     CONTINUE
          END
