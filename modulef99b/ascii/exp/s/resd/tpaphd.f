      SUBROUTINE TPAPHD(N,V,NOEUD,NDLLE,VAL,A1,A2,B,VTG,NDSM,NP,NIVO,
     +ADDA,NSMA,LPAGE,NULS,KMAX,NFBS,NHYP,NCODST)
C **********************************************************************
C                            TPAPHD
C **********************************************************************
C  BUT DU  SOUS-PROGRAMME
C -----------------------
C CE S.P. EST APPELE PAR CLHM1D ET EFFECTUE LE CALCUL T(P)*A*P
C  VERSION DOUBLE PRECISION
C  PARAMETRE  D  ENTREE
C -----------------------
C N NBRE DE TERMES  DE LA RELATION LINEAIRE
C V VALEUR DE BLOCAGE DE LA RELATION LINEAIRE
C NOEUD NO DES NOEUDS DES D.L. DE LA R.L.
C NDLLE EN ENTREE NO LOCAL DU D.L. DE LA R.L.
C         EN SORTIE NO GLOBAL DU D.L. DE LA R.L.
C VAL COEFFICIENTS DES TERMES DE LA R.L.
C A1 A2 SOUS-MATRICES DE A
C VTG VALEUR TRES GRANDE SERVANT AU BLOCAGE
C NDSM NBRE DE SECONDS MEMBRES
C NP NBRE TOTAL DE NOEUDS
C ADDA MATRICE DES ADRESSES DE A
C NSMA TAILLE D'UNE SS-MATRICE
C LPAGE LONGUEUR D'UNE PAGE
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
C **********************************************************************
      INTEGER ADDA
      DOUBLE PRECISION V,X,XMAX,A1,A2,B,VTG,AMAXA,VAL
      DIMENSION NOEUD(*),NDLLE(*),VAL(*),A1(NSMA,*),A2(NSMA,*),ADDA(*),
     +B(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IMPLEC,INILEC,FILLER
  100       FORMAT('  J=',I4,' NDLLE(J)= ',I6,' NOEUD(J)= ',I7)
  101 FORMAT('OKMAX=',I4,' NOMAX=',I4,' NDLLE(KMAX)=',I4,'KMIN=',
     +I4,'NOMIN= ',I4,' NDLLE(KMIN)= ',I4)
  200 FORMAT('  J=',I7,' J1=',I7,' IA=',I7)
C CALCUL DE NOMAX=NOEUD DE COEFF MAX EN VALEUR ABSOLUE DE LA R.L.
C           KMAX=NO DU TERME DU '    '        '    '
C           NOMIN =PLUS PETIT NEOUD DE LA R.L.
C           KMIN=NO DANS LA R.L. DE NOMIN
      NUL=NULS
      NP1=NP + 1
      NDLMIN=NDL(NP1)
      X=0.D0
          DO 1   J=1,N
          NDLLE(J)=NDL(NOEUD(J))+ NDLLE(J)
           IF(IMPRE.GE.5) WRITE (IMPRIM,100) J,NDLLE(J),NOEUD(J)
           IF(X-DABS(VAL(J))) 2,3,3
    2       KMAX=J
            NOMAX=NOEUD(J)
           X=DABS(VAL(J))
    3      IF(NDLMIN-NDLLE(J)) 1,1,4
    4      NDLMIN=NDLLE(J)
           KMIN=J
    1     CONTINUE
        NOMIN=NOEUD(KMIN)
      IF(IMPRE.GE.5) WRITE (IMPRIM,101) KMAX,NOMAX,NDLLE(KMAX),KMIN,
     +   NOMIN,
     +NDLLE(KMIN)
C
C NDLMAX NO GLOBAL DU D.L. ASSOCIE A KMAX
       NDLMAX=NDLLE(KMAX)
C I11A INDICE SS-MATRICE CONTENANT NDLMAX
C IPAMAX      ADRESSE SS-MATRICE  CONTENANT NDL MAX
       I11A=(NDLMAX-1)/NSMA+1
          IIN=(I11A-1)*I11A/2
      IF(NCODST.EQ.-1) IIN=(I11A-1)*NHYP
        IPAMAX=ADDA(IIN+I11A)/LPAGE + 1
      NDTL=NDL(NP1)
C XMAX COEFFICIENT DU D.L. ASSOCIE A KMAX
       XMAX=VAL(KMAX)
         IF(NIVO.EQ. 1) GOTO 99
C
C TRAITEMENT DES COLONNES DES DEGRES DE LIBERTE LIES EXCEPTEE
C CELLE DONT LE COEFFICIENT EST LE PLUS GRAND EN VALEUR ABSOLUE
C AMAXA=A(NDLMAX,NDLMAX)
       CALL LECDIR(NUL,IPAMAX,A1)
       ISMAX=NDLMAX-NSMA*(I11A-1)
       AMAXA=A1(ISMAX,ISMAX)
C TYPE  8
       AMAXA=AMAXA/(XMAX*XMAX)
      A1(ISMAX,ISMAX)=AMAXA
       CALL  ECRDIR(NULS,IPAMAX,A1)
         DO  10   J=1,N
            IF(J-KMAX) 12,10,12
   12     JNDL=NDLLE(J)
C J1A  INDICE COLONNE DS ADDA DE LA SS-MATRICE CONTENANT JNDL
C JSMA INDICE COLONNE DS SS-MATRICE DE JNDL
          J1A=(JNDL-1)/NSMA + 1
          JSMA=JNDL - NSMA*(J1A - 1)
          IPAGEM=0
                DO  11   I=1,N
C PROTECTION TYPE  5
                     IF(I-KMAX) 13,11,13
   13           INDL=NDLLE(I)
             IF(NCODST) 110,111,111
  111              IF(INDL.GT.JNDL) GOTO 11
  110                   I1A=(INDL-1)/NSMA+1
                        MO=ADDA((J1A-1)*J1A/2+I1A)
      IF(NCODST.EQ.-1) MO=ADDA((J1A-1)*NHYP + I1A)
                        IPAGE=MO/LPAGE+1
                     IF(IPAGE-IPAGEM) 70,71,70
   70                IF(IPAGEM.NE.0) CALL ECRDIR(NULS,IPAGEM,A2)
                     CALL LECDIR(NUL,IPAGE,A2)
                       IPAGEM=IPAGE
   71                ISMA=INDL-NSMA*(I1A-1)
C  TRAITEMENT PARTIEL TYPE 4
                   A2(ISMA,JSMA)=A2(ISMA,JSMA)+AMAXA*VAL(I)*VAL(J)
   11  CONTINUE
         IF(IPAGEM.NE.0) CALL ECRDIR(NULS,IPAGEM,A2)
C
C TRAITEMENT     TYPE 3
          X=-VAL(J)/XMAX
      IPAGEM=0
      IPAGM1=0
              IF(NCODST .EQ. -1) JNDL=NDTL
                     DO 14    I=1,JNDL
C PROTECTION  TYPE 5
                   IF(I-NDLMAX) 15,14,15
   15             I1A=(I-1)/NSMA+1
                     ISMA=I-NSMA*(I1A-1)
C RECHERCHE DE L'ELEMENT A TRAITER(IPAGE SON NO DE PAGE)
                MO=ADDA((J1A-1)*J1A/2 + I1A)
         IF(NCODST .EQ. -1) MO=ADDA((J1A-1)*NHYP + I1A)
                IF(MO.EQ.0)  GOTO  14
                IPAGE=MO/LPAGE + 1
                   IF(IPAGE-IPAGEM) 16,17,16
   16         IF(IPAGEM.NE.0)CALL ECRDIR(NULS,IPAGEM,A2)
                        CALL LECDIR(NUL,IPAGE,A2)
                        IPAGEM=IPAGE
   17    IF(NCODST) 20,132,132
  132              IF(I1A-I11A) 18,19,20
   18                MO1=ADDA(IIN +I1A)
                   IF(MO1.EQ.0) GOTO 14
                     IPAGE1=MO1/LPAGE +1
                     JSMAX1=ISMAX
                     ISMAX1=ISMA
                     GO TO 21
   19                IPAGE1=IPAMAX
                   IF(ISMA.GT.ISMAX) GOTO 80
                     JSMAX1=ISMAX
                     ISMAX1=ISMA
                      GOTO 21
   20              MO1=ADDA(I1A*(I1A-1)/2 +I11A)
         IF(NCODST.EQ.-1) MO1=ADDA((I1A-1)*NHYP+I11A)
                   IF(MO1.EQ.0) GOTO 14
                     IPAGE1=MO1/LPAGE + 1
   80                ISMAX1=ISMAX
                     JSMAX1=ISMA
   21            IF(IPAGE1-IPAGM1 ) 22,23,22
   22              CALL LECDIR(NUL,IPAGE1,A1)
                      IPAGM1=IPAGE1
   23      A2(ISMA,JSMA)=A2(ISMA,JSMA)+X*A1(ISMAX1,JSMAX1)
   14    CONTINUE
       IF(IPAGEM .NE.0) CALL ECRDIR(NULS,IPAGEM,A2)
   10 CONTINUE
C
C TRAITEMENT DES LIGNES  DE  D.L.  LIES(SAUF   NDLMAX)
        IPAGEM=0
        IPAGM1=0
         DO  72  I=1,N
           IF(I-KMAX)  73,72,73
   73      INDL=NDLLE(I)
C I1A= INDICE  LIGNE  DE LA SS-MATRICE CONTENANT  INDL DANS ADDA
C ISMA= INDICE LIGNE  DE INDL  DANS  LA  SS-MATRICE
           I1A=(INDL-1)/NSMA + 1
           ISMA=INDL - NSMA*(I1A-1)
              IF(NCODST .EQ. -1) INDL=1
           X= - VAL(I)/XMAX
               DO  74  J=INDL,NDTL
C PROTECTION  DU  TYPE  7
                 IF(J-NDLMAX) 75,74,75
   75              J1A=(J-1)/NSMA  + 1
             J1AN=(J1A-1)*J1A/2
                   JSMA = J-NSMA*(J1A-1)
            IF(NCODST) 129,130,130
  129    J1AN=(J1A-1)*NHYP
        GOTO 24
  130              IF(I11A-J1A)  24,25,26
   24       MO1=ADDA(J1AN + I11A)
                IF(MO1 .EQ. 0)  GOTO 74
                   IPAGE1=MO1/LPAGE  + 1
                   ISMAX1=ISMAX
                   JSMAX1 =JSMA
                   GOTO 27
   25              IPAGE1=IPAMAX
                   IF(ISMAX .GT. JSMA) GOTO 81
                          ISMAX1=ISMAX
                          JSMAX1=JSMA
                          GOTO  27
   26 MO1=ADDA(IIN  + J1A)
      IF(MO1.EQ.0) GOTO 74
                          IPAGE1=MO1/LPAGE  + 1
   81                     ISMAX1=JSMA
                          JSMAX1=ISMAX
   27           IF( IPAGM1-IPAGE1)  28,29,28
   28              CALL LECDIR(NUL,IPAGE1,A1)
                     IPAGM1=IPAGE1
   29       MO = ADDA(J1AN + I1A)
                IF(MO .EQ. 0)  GOTO 74
                    IPAGE=MO/LPAGE  +  1
                    IF(IPAGE - IPAGEM)   30,31,30
   30               IF(IPAGEM.NE. 0)  CALL  ECRDIR(NULS,IPAGEM,A2)
                   CALL LECDIR(NUL,IPAGE,A2)
                   IPAGEM= IPAGE
   31    A2(ISMA,JSMA)=A2(ISMA,JSMA)+ X*A1(ISMAX1,JSMAX1)
   74 CONTINUE
       IF(IPAGEM .NE. 0)  CALL ECRDIR(NULS,IPAGEM,A2)
   72 CONTINUE
C
C TRAITEMENT  DE LA LIGNE  DE  PLUS  GRAND   D.L.  LIE
       NDLMA1=NDLMAX  + 1
           IF(NCODST) 133,134,134
  133     NDLMA1=1
         IPAGE=0
          GOTO 135
  134          IPAGE=IPAMAX
                CALL LECDIR(NUL,IPAGE,A1)
  135  CONTINUE
C TRAITEMENT    TYPE   2
        DO  32   J=NDLMA1,NDTL
       IF(J-NDLMAX) 38,32,38
   38       J1A=(J-1)/NSMA+1
           J1AN=(J1A-1)*J1A/2
          IF(NCODST.EQ.-1) J1AN=(J1A-1)*NHYP
          MO1=ADDA(J1AN + I11A)
              IF(MO1.EQ.0) GOTO 32
            IPAGE1= MO1/LPAGE +1
              IF(IPAGE1-IPAGE) 33,34,33
   33      IF(IPAGE .GT. 0) CALL ECRDIR(NULS,IPAGE,A1)
              CALL LECDIR(NUL,IPAGE1,A1)
              IPAGE=IPAGE1
   34              JSMA= J-NSMA*(J1A-1)
         A1(ISMAX,JSMA)= A1(ISMAX,JSMA)/XMAX
   32 CONTINUE
      IF(IPAGE .NE. 0)  CALL  ECRDIR(NULS,IPAGE,A1)
C
C FIN DU TRAITEMENT   TYPE 5
       IPAGEM=0
        DO  35  J=1,N
       IF(NCODST .EQ. -1 .AND. NDLLE(J) .NE. NDLMAX) GOTO 39
          IF(NDLLE(J) .LE. NDLMAX) GOTO  35
   39      J1A=(NDLLE(J)-1)/NSMA + 1
           J1AN=(J1A-1)*J1A/2
          IF(NCODST.EQ.-1) J1AN=(J1A-1)*NHYP
          MO=ADDA(J1AN + I11A)
              IF(MO.EQ.0) GOTO 35
               JSMA= NDLLE(J)-NSMA*(J1A-1)
                 IPAGE= MO/LPAGE + 1
                     IF(IPAGE-IPAGEM) 36,37,36
   36                    IF(IPAGEM.NE.0) CALL  ECRDIR(NULS,IPAGEM,A1)
                         CALL LECDIR(NUL,IPAGE,A1)
                          IPAGEM=IPAGE
   37     A1(ISMAX,JSMA)=A1(ISMAX,JSMA)-VAL(J)*AMAXA
   35 CONTINUE
      IF(IPAGEM .NE. 0) CALL  ECRDIR(NULS,IPAGEM,A1)
C
C TRAITEMENT  DELA COLONNE   DE   PLUS GRAND  D.L. LIF
       IPAGEM=0
        NDLMA1=NDLMAX -1
       IF(NCODST .EQ. -1)  NDLMA1=NDTL
C TRAITEMENT   TYPE  6  ET  7
        DO 40  I=1,NDLMA1
       IF(I .EQ. NDLMAX) GOTO 40
          I1A=(I-1)/NSMA + 1
          ISMA= I-NSMA*(I1A-1)
             MO= ADDA(IIN + I1A)
                IF(MO .EQ. 0)  GOTO  40
                IPAGE= MO/LPAGE  + 1
                  IF(IPAGE-IPAGEM) 41,42,41
   41                IF(IPAGEM.NE.0) CALL ECRDIR(NULS,IPAGEM,A1)
                     CALL LECDIR(NUL,IPAGE,A1)
                     IPAGEM= IPAGE
   42       A1(ISMA,ISMAX)= A1(ISMA,ISMAX)/XMAX
   40 CONTINUE
      IF(IPAGEM.NE.0)  CALL ECRDIR(NULS,IPAGEM,A1)
C      FIN   DU   TRAITEMENT   TYPE   7
       IPAGEM=0
        DO  43  I=1,N
        IF(NCODST .EQ. -1 .AND. NDLLE(I) .NE. NDLMAX) GOTO 46
           IF(NDLLE(I) .GE. NDLMAX)  GOTO 43
   46        I1A=(NDLLE(I)-1)/NSMA +1
               MO= ADDA(IIN +I1A)
                   IF(MO .EQ. 0)  GOTO 43
               ISMA= NDLLE(I)-NSMA*(I1A-1)
                   IPAGE= MO/LPAGE +1
                  IF(IPAGE - IPAGEM) 44,45,44
   44           IF(IPAGEM.NE.0) CALL  ECRDIR(NULS,IPAGEM,A1)
                 CALL  LECDIR(NUL,IPAGE,A1)
                 IPAGEM= IPAGE
   45     A1(ISMA,ISMAX)=A1(ISMA,ISMAX) -VAL(I)*AMAXA
   43 CONTINUE
       IF(IPAGEM .NE. 0)  CALL  ECRDIR(NULS,IPAGEM,A1)
C
C  TRAITEMENT   DES   SECONDS MEMBRES
C
C SI NFB<0 LES SECONDS MEMBRES SONT TRAITES DANS CLHM1D
   99 IF(NFBS .LT. 0) RETURN
       IF(NIVO .EQ. 0)  GO TO 98
      IA=(NDLMAX-1)*NDSM
         DO  50  J1=1,NDSM
   50 B(IA + J1)=B(IA+ J1)/XMAX
       DO  51   I=1,N
       IF(I-KMAX)  52,51,52
   52      J=(NDLLE(I)-1)*NDSM
          DO  63  J1=1,NDSM
         B(J + J1)=B(J +J1) - VAL(I)*B(IA+J1)
         IF(IMPRE .EQ. 5) WRITE (IMPRIM,200) J,J1,IA
   63 CONTINUE
   51 CONTINUE
C
C BLOCAGE  A  LA  VALEUR V   DU  PLUS  GRAND DEGRE DE LIBERTE LIE
   98 NMAXL= NDLMAX  -  NDL(NOMAX)
      CALL BLOQHD(NOMAX,NOMAX,1,NMAXL,NMAXL,1,V,A1,B,VTG,X,NDSM,
     +NIVO,NSMA,ADDA,NULS,NCODST,NHYP,A2,NDTL)
      END
