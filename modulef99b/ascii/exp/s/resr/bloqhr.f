      SUBROUTINE BLOQHR(NOEUD1,NOEUD2,NPAS,NDL1,NDL2,NPASL,V,A,B,VTG,
     +X,NDSM,NIVO,NSMA,ADDA,NULS,NCODST,NHYP,A1,NTDL)
C **********************************************************************
C                            BLOQHR
C **********************************************************************
C  BUT  DU  MODULE
C -----------------------
C BLOCAGE  DES DEGRES  DE  LIBERTE  DE  NUMERO  LOCAL NDL1 A NDL2
C PAR PAS  DE NPASL  EN  TOUS LES  NOEUDS  NOEUD1  A  NOEUD2  PAR
C PAS DE  NPASL LORSQUE LA  MATRICE  EST  STOCKEE HYPERMATRICIELLEMENT
C  PARAMETRE  D  ENTREE
C -----------------------
C V = VALEUR  DE  BLOCAGE
C A,A1 : PAGES DE A DE DIMENSION NSMA*NSMA*LONREE
C B = SECONDS  MEMBRES B(NDCC,NOMBRE  DE D.L.)
C VTG    : VALEUR TRES GRANDE DE BLOCAGE
C NDSM   : NBRE DE SECONDS MEMBRES
C NIVO   :SI A(IA)=COEFFICIENT DIAGONAL DU D.L. A BLOQUER
C            B(I)= COEFFICIENT DU SECOND MEMBRE A BLOQUER
C         =0 A(IA)=VTG, B NON MODIFIE
C         =1 B(I)=VTG*V , A NON MODIFIE
C         =2 A(IA)=A(IA)*VTG , B(I)=A(IA)*VTG*V
C         =3 B(J)=B(J)-A(I,J)*V POUR I D.L. A BLOQUER A V
C            A(I,I)=VTG A(I,J)=0, B(I)=V*VTG
C         =4 A(I,I)=VTG A(I,J)=0, B NON MODIFIE
C ADDA  MATRICE  DES  ADRESSES DE A DE DIMENSION NHYP
C NULS   : NO DE FICHIER DE A (>0 ICI)
C NCODST : NO DE CODE DE STOCKAGE DE A
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
C **********************************************************************
      DOUBLE  PRECISION X,V
      INTEGER ADDA(*)
      DIMENSION B(*),A(NSMA,*),A1(NSMA,*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IMPLEC,INILEC,FILLER
      COMMON/DIAG/NN,N1
  100 FORMAT(' AU NOEUD',I7,' LE DEGRE DE LIBERTE',I5,' EST BLOQUE A
     +LA VALEUR',D25.17,' NIVEAU  DE BLOCAGE =',I2)
  101 FORMAT(' ERREUR NCODST=',I3,' ET NIVO =',I3,/' NIVO DOIT EGALER 3
     + OU 4 LORSQUE LA MATRICE N EST PAS SYMETRIQUE')
      IF(NCODST .EQ.-1 .AND. NIVO .LT.3) GOTO 71
C
C
      NN=NSMA
      N1=0
      NBREMO=1
       LPAGE=NSMA*NSMA*NBREMO
      IPAGEM=0
      IF(NIVO .GE. 3) GOTO 20
      DO 1  I=NOEUD1,NOEUD2,NPAS
        IB= NDL(I)
        IBB= IB*NDSM
          DO  2  K=NDL1,NDL2,NPASL
         IF(NIVO .EQ. 1)   GOTO  3
            IA= IB + K
            I1A=(IA-1)/NSMA + 1
C MO =ADRESSE  DE LA SS-MATRICE CONTENANT  LE D.L.  A BLOQUER
             MO=ADDA((I1A-1)*I1A/2 + I1A)
          IF(NCODST.EQ.-1) MO=ADDA((I1A-1)*NHYP + I1A)
             IPAGE = MO/LPAGE + 1
              IF(IPAGE-IPAGEM)  4,5,4
    4           IF(IPAGEM.NE.0) CALL ECRDIR(NULS,IPAGEM,A)
               CALL LECDIR(NULS,IPAGE,A)
               IPAGEM=IPAGE
    5           ISMA= IA - NSMA*(I1A-1)
                  IF(NIVO) 6,6,7
    6                A(ISMA,ISMA)=VTG
                     GOTO  8
    7                A(ISMA,ISMA)=A(ISMA,ISMA)*VTG
    8                 IF(NIVO)  9,9,3
    3         IB=IBB+(K-1)*NDSM
               IF(NIVO-1) 9,12,13
   12              X=V*VTG
                     GOTO  14
   13                X= A(ISMA,ISMA)*V
   14                DO  11  L=1,NDSM
                     IB=IB +1
   11                B(IB)=X
    9   IF(IMPRE .LE. 4)  GOTO 2
      WRITE (IMPRIM,100) I,K,V,NIVO
    2   CONTINUE
    1 CONTINUE
      IF(IPAGEM .NE. 0) CALL  ECRDIR(NULS,IPAGEM,A)
      GOTO 50
   20 CONTINUE
C
C CAS NIVO=3,4
       NUL=NULS
      IF(NCODST .GE.0) GOTO 70
C CAS NON SYMETRIQUE(NCODST=-1)
      DO  21  L=NOEUD1,NOEUD2,NPAS
        IB=NDL(L)
        DO 22  K=NDL1,NDL2,NPASL
          IA=IB+K
        J1A=(IA-1)/NSMA+1
      J1AN=(J1A-1)*NHYP
                          JSMA=IA- NSMA*(J1A-1)
          IPAGEM=0
         IPAGEB=0
           DO 23 I1A=1,NHYP
           I=(I1A-1)*NSMA
      I1AN=(I1A-1)*NHYP
             MO=ADDA(J1AN + I1A)
                       IF(MO.EQ. 0)  GO TO   23
                         IPAGE =MO/LPAGE  + 1
            IF(IPAGEM .NE. 0)  CALL ECRDIR(NUL,IPAGEM,A)
                        CALL LECDIR(NUL,IPAGE,A)
       IF(IPAGEB .GT. 0     ) CALL ECRDIR(NUL,IPAGEB,A1)
                         IPAGEM=IPAGE
           IPAGEB=ADDA(I1AN + J1A)/LPAGE + 1
            IF(IPAGE-IPAGEB) 36,42,36
   42               IPAGEB=0
                   GOTO 26
   36     CALL LECDIR(NUL,IPAGEB,A1)
   26        IBB=I*NDSM+1
             CALL MZAB1R(A,B(IBB),NSMA,JSMA,NDSM,NIVO,V)
              IF(I1A .EQ. J1A) GOTO 27
              CALL MZAB2R(A1,NSMA,JSMA,B(IBB),NDSM,NIVO,V)
                GOTO 23
C
C  COEFFICIENT  DIAGONAL
   27         CALL MZAB2R(A,NSMA,JSMA,B(IBB),NDSM,NIVO,V)
              A(JSMA,JSMA)=VTG
             IF(NIVO .EQ. 4) GOTO 23
         IBB=(IA-1)*NDSM
              DO 33  KK=1,NDSM
   33            B(IBB+KK)=VTG*V
   23   CONTINUE
      IF(IMPRE .GT. 4) WRITE (IMPRIM,100) L,K,V,NIVO
   41 IF(IPAGEM .GT.0) CALL ECRDIR(NUL,IPAGEM,A)
      IF(IPAGEB .GT.0) CALL ECRDIR(NUL,IPAGEB,A1)
   22    CONTINUE
   21  CONTINUE
      GOTO 50
C CAS SYMETRIQUE
   70 DO 51 L=NOEUD1,NOEUD2,NPAS
        IB=NDL(L)
        DO 52  K=NDL1,NDL2,NPASL
          IA=IB+K
        J1A=(IA-1)/NSMA+1
         J1AN=(J1A-1)*J1A/2
                          JSMA=IA- NSMA*(J1A-1)
          IPAGEM=0
      NN=NSMA
         I1=J1A
         I=-NSMA
           DO 53 I1A=1,I1
           I=I+NSMA
             MO=ADDA(J1AN + I1A)
                       IF(MO.EQ. 0)  GO TO   53
                         IPAGE =MO/LPAGE  + 1
            IF(IPAGEM .NE. 0)  CALL ECRDIR(NUL,IPAGEM,A)
                        CALL LECDIR(NUL,IPAGE,A)
                         IPAGEM=IPAGE
             IBB=I*NDSM+1
         IF(I1A.EQ.I1) NN=JSMA-1
             CALL MZAB1R(A,B(IBB),NSMA,JSMA,NDSM,NIVO,V)
   53      CONTINUE
C COEFFICIENT DIAGONAL
      NN=JSMA+1
      N1=1
        IF(JSMA .EQ. NSMA) GOTO 63
      IBB=(IA+1)*NDSM
       CALL MZAB2R(A,NSMA,JSMA,B(IBB),NDSM,NIVO,V)
   63   A(JSMA,JSMA)=VTG
      IF(NIVO .EQ. 4) GOTO 62
      IBB=(IA-1)*NDSM
       DO 54 KK=1,NDSM
   54  B(IBB+KK)=VTG*V
   62 J1=I1+1
         IF(I1 .EQ. NHYP) GOTO 61
           NN=1
         DO 55 J1A=J1,NHYP
           I=I+NSMA
         I1AN=(J1A-1)*J1A/2
         MO=ADDA(I1AN+I1)
         IF(MO .EQ. 0) GOTO 55
         IPAGE=MO/LPAGE + 1
            IF(IPAGEM .NE. 0)  CALL ECRDIR(NUL,IPAGEM,A)
         IPAGEM=IPAGE
         CALL LECDIR(NUL,IPAGE,A)
         IBB=I*NDSM+1
          CALL MZAB2R(A,NSMA,JSMA,B(IBB),NDSM,NIVO,V)
   55    CONTINUE
   61       IF(IPAGEM .NE. 0)  CALL ECRDIR(NUL,IPAGEM,A)
      IF(IMPRE .GT. 4) WRITE (IMPRIM,100) L,K,V,NIVO
   52    CONTINUE
   51  CONTINUE
   50 CONTINUE
      RETURN
   71 WRITE (IMPRIM,101) NCODST,NIVO
      STOP
      END
