      SUBROUTINE DOPR3H(M,XM,I,NCGE,NDSDE,INING,NMAE,NSEL,NPO,NTSC,LTSC,
     +NTFC,LTFC,CX,CY,CZ,ICREH,IACC,IAP,IAA,IA)
C **********************************************************************
C                      DOPR3H
C **********************************************************************
C PROJECTION D UN POINT D UN HEXAEDRE SUR SURFACE OU COURBE
C NDIM=3
C ----------------------------------------------------------------------
C PARAMETRE D ENTREE
C ------------------
C M,XM   : TABLEAU DE TRAVAIL
C I      : NUMERO DE L ELEMENT
C NCGE   : NUMERO DE CODE GEOMETRIQUE DE L ELEMENT
C NDSDE  : NUMERO DU SOUS DOMAINE DE  L ELEMENT
C INING,NMAE : NUMERO DES ARETES ET DES FACES SI DONNES
C NSEL   : NOMBRE DE SOMMET
C NPO    : NOMBRE DE POINT
C NTSC,LTSC,NTFC,LTFC NUMEROS ET NOMBRE DE LIGNE ET SURFACES COURBES
C ----------------------------------------------------------------------
C PROGRAMMEUR : DANIELE LEROY IRIA 954 90 20
C ----------------------------------------------------------------------
C
       DIMENSION M(*),XM(*),CB(6),CX(*),CY(*),CZ(*),NTSC(*),NTFC(*)
     +,CXX(4),CYY(4),CZZ(4),IFAH1(24),IFAH2(24),IFAH3(24),XXX(3),EPS(3)
       COMMON/BHAR/XX,YY,ZZ,NFR
       COMMON/TRAVA1/INN(29),IMPRE,IFILL(3)
       COMMON/DOELE/NNSTO,IANSTO,LNSTO,NCST0,IACST0,LCST0,NCST1,
     +IACST1,LCST1,NNST2,IANST2,LNST2,NCST2,IACST2,LCST2
       DATA IFAH1/2,4,5,1,2,3,5,6,6,4,3,1,2,4,5,1,6,5,3,2,6,1,3,4/
       DATA IFAH2/1,2,3,4,5,12,8,4,1,6,9,5,9,10,11,12,2,7,10,6,3,8,11,7/
       DATA IFAH3/1,4,3,2,1,5,8,4,1,2,6,5,5,6,7,8,2,3,7,6,3,4,8,7/
C
C
C
       NL=NSEL+1
       DO 9500 J=NL,NPO
        INO=M(IA+J-NPO-1)
        IAC=IACC+3*(M(IAP+J)-1)
        XX=XM(IAC)
        YY=XM(IAC+1)
        ZZ=XM(IAC+2)
        NARE=0
        NPIN=0
        NFACE=0
        NFR=0
        IFR=0
        CB(1)=XM(ICREH+3*(J-1))
        CB(2)=XM(ICREH+3*(J-1)+1)
        CB(6)=XM(ICREH+3*(J-1)+2)
        CB(3)=(1.D0-CB(6))
        CB(4)=(1.D0-CB(1))
        CB(5)=1.D0-CB(2)
         JJ1=1
         DO 932 KK1=1,2
           DO 910 JJ=JJ1,6
           IF(CB(JJ).GT.1E-4) GO TO 910
C
           NFACE=JJ+1
           GO TO 920
  910      CONTINUE
C
  920       JJ1=JJ+1
           IF(NFACE.EQ.7) NFACE=1
           DO 930 JJJ=1,4
           JX=IFAH1(JJJ+4*(NFACE-1))
           IF(CB(JX).GT.1.E-4) GO TO 930
           NARE=IFAH2(JJJ+4*(NFACE-1))
           GO TO 9050
  930      CONTINUE
           NPIN=1
           IF(NFACE.EQ.0) NPIN=2
C RECHERCHE DU N DE REF
 9050      IF(NPIN.EQ.0) GO TO 960
C POINT INTERNE
           IF(INING.EQ.2.OR.NPIN.EQ.2)  GO TO 9500
C -----------------------
           IFR=M(IAA+NFACE)
           GO TO 970
C POINT SUR ARETE N DE REF D L ARETE
  960      IF(INING.EQ.2) NFR=M(IAA+NARE)
           IF(INING.EQ.1) NFR=M(IAA+NARE+6)
           IF(INING.EQ.1) IFR=M(IAA+NFACE)
             IF(NFR.EQ.0.OR.LTFC.EQ.0) GO TO 970
             DO 975 INTFC=1,LTFC
             IF(NFR.EQ.NTFC(INTFC)) GO TO 9032
  975        CONTINUE
C
  970      IF(IFR.EQ.0.OR.LTSC.EQ.0) GO TO 931
C
             DO 99 INTSC=1,LTSC
             IF(IFR.EQ.NTSC(INTSC)) GO TO 89
   99        CONTINUE
             GO TO 931
C --------------------------------
 9032          XXX(1)=XX
               XXX(2)=YY
               XXX(3)=ZZ
               CALL VF01B(3,2,XXX)
C               DO 10 IO=1,3    OPTIM
C                 EPS(IO)=1.E-3
C   10          CONTINUE
               AKMIN=1.E-3
               IMPR1=IABS(IMPRE)
               IF(IMPRE.GT.0) IMPR1=0
               MAXFN=20
               N1=3
               N2=2
               N3=2
                CALL  VMCON(N1,N2,N3,XXX,MAXFN,AKMIN,IMPR1,IMPR2)
               XM(IAC)=XXX(1)
               XM(IAC+1)=XXX(2)
               XM(IAC+2)=XXX(3)
               GO TO 9500
C
   89           DO 8110    JJJ=1,4
                CXX(JJJ)=CX(IFAH3(JJJ+4*(NFACE-1)))
                CYY(JJJ)=CY(IFAH3(JJJ+4*(NFACE-1)))
                CZZ(JJJ)=CZ(IFAH3(JJJ+4*(NFACE-1)))
 8110           CONTINUE
C
C
              CALL DOCOEQ(CXX,CYY,CZZ,A,B,C,DIST,XX,YY)
C
              CALL PROJSC(X,Y,Z,A,B,C,DIST,XX,YY,ZZ,IFR,NARE,I)
              IF(NPIN.EQ.0) GO TO 9115
              XM(IAC)=X
              XM(IAC+1)=Y
              XM(IAC+2)=Z
               GO TO 9500
C   POINT SUR ARETE STOCK
 9115    CALL DOSTOC(M,M(IANSTO),M(IACST0),M(IACST1),INO,IAC,XX,YY,ZZ,X,
     +Y,Z,IFR,NARE,I)
  931          IF(NPIN.EQ.1) GO TO 9500
               IF(NFR.EQ.0) GO TO 932
               CALL DOSTS(M(IANST2),M(IACST2),XX,YY,ZZ,IAC,INO)
  932    CONTINUE
 9500  CONTINUE
       END
