       SUBROUTINE ADIMFE (M,A,B,NX,NY,NC,NUMIT,TOL,ICOST,IUZ,
     +                    DT1,COEF,F,U0,XM0,XL0,NFB,NIB)
C   *********************************************************
C
C                   MODULE  ADIMFE
C
C   *********************************************************
C
C   BUT   : RESOLUTION NUMERIQUE D UN PROBLEME LINEAIRE
C   ---     ELLIPTIQUE D ORDRE DEUX SUR LE RECTANGLE (0,A)X(0,B)
C           PAR LES ELEMENTS MIXTES DE RAVIART-THOMAS.
C           METHODE DE RESOLUTION : DIRECTIONS ALTERNEES DE
C           TYPE UZAWA OU ARROW-HURWITZ.
C
C
C   PARAMETRES D ENTREE
C   -------------------
C   M     : SUPER TABLEAU DE TRAVAIL
C   A,B   : DIMENSIONS DU RECTANGLE (0,A) X (0,B)
C   NX,NY : NOMBRE DE SUBDIVISIONS DANS LA DIRECTION X
C           (RESPECTIVEMENT Y)
C   NC    : LONGUEUR DU CYCLE
C   NUMIT : NBRE MAXIMUM D ITERATIONS
C   TOL   : PARAMETRE D ARRET DE L ALGORITHME
C   IUZ   : =1 => ALGORITHME D UZAWA
C           =0 => ALGORITHME D ARROW-HURWITZ
C   DT1   : PARAMETRE D ACCELERATION
C           (A DONNER SI IUZ=0)
C   COEF  : TABLEAU DE DIMENSION NX*NY CONTENANT LES
C           COEFFICIENTS DE L'OPERR ATEUR ELLIPTIQUE
C   ICOST : =1 => COEFFICIENTS CONSTANTS
C           =0 => COEFFICIENTS CONSTANTS PAR MORCEAUX
C   F     : TABLEAU DE DIMENSION NX*NY CONTENANT LE
C           SECOND MEMBRE
C   U0    : TABLEAU DE DIMENSION NX*NY CONTENANT LE
C           GUESS INITIAL POUR U
C   XM0   : TABLEAU DE DIMENSION (NX+1)*NY CONTENANT LE
C           GUESS INITIAL POUR -A(X,Y)DU/DX
C           (A DONNER SI IUZ=0)
C   XL0   : TABLEAU DE DIMENSION NX*(NY+1) CONTENANT LE
C           GUESS INITIAL POUR -A(X,Y)DU/DY
C           (A DONNER SI IUZ=0)
C   NFB   : NO. DU FICHIER DE SAUVEGUARDE DE LA S.D.S. B
C
C   EN SORTIE
C   ---------
C   LA S.D.S. B CONTIENT LA SOLUTION
C
C   *********************************************************
C
C   PROGRAMMEURS :     L.D.MARINI - P.PIETRA
C                      IAN-CNR,  PAVIA  MARS 1986
C
C   *********************************************************
      CHARACTER*4 CHAR4
      CHARACTER KINFO*80,TITRE*80
      DOUBLE PRECISION U0,XM0,XL0
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,
     +               NB2,IAB2,LB2,NB3,IAB3,LB3,
     +               NB4,IAB4,LB4
      DIMENSION M(*),NZB(16)
      DIMENSION COEF(*),F(*),U0(*),XM0(*),XL0(*)
      EQUIVALENCE (NEB,NZB(1))
  100 FORMAT(//1X,'ERREUR ADIMFE : LA VALEUR DE NFB DOIT ETRE ',
     +'POSITIVE.')
  301 FORMAT(1X,78('&')/' MODULE ADIMFE : ',A/1X,78('&'))
      IMPRE = IINFO('BAVARD')
      IMPRIM = IINFO('IMPRIMANTE')
      IF ( IMPRE .NE. 0 ) THEN
         TITRE = KINFO('TITRE')
         WRITE(IMPRIM,301) TITRE
      END IF
      KX   = NX+1
      KY   = NY+1
      NTE  = NX*NY
      KNX  = NY*KX
      KNY  = NX*KY
      HX   = A/NX
      HY   = B/NY
C
C      ADRESSAGE DES TABLEAUX DE TRAVAIL
C      ---------------------------------
C
      NTY = 5
      IAV  = 0
      LV   = 2*NTE
      CALL READRE(NTY,':  V',IAV,LV,M,NN)
      IAXM = 0
      LXM  = 2*KNX
      CALL READRE(NTY,': XM',IAXM,LXM,M,NN)
      IAXL = 0
      LXL  = 2*KNY
      CALL READRE(NTY,': XL',IAXL,LXL,M,NN)
      IAE  = 0
      LE   = 2*NTE
      CALL READRE(NTY,':  E',IAE,LE,M,NN)
      IAD  = 0
      LD   = 2*KX*KY
      CALL READRE(NTY,':  D',IAD,LD,M,NN)
      IAG1 = 0
      LG1  = 2*NX
      CALL READRE(NTY,': G1',IAG1,LG1,M,NN)
      IAG3 = 0
      LG3  = 2*NX
      CALL READRE(NTY,': G3',IAG3,LG3,M,NN)
      IAG2 = 0
      LG2  = 2*NY
      CALL READRE(NTY,': G2',IAG2,LG2,M,NN)
      IAG4 = 0
      LG4  = 2*NY
      CALL READRE(NTY,': G4',IAG4,LG4,M,NN)
      NTY=2
      IDT2 = 0
      LDT2 =  NC
      CALL READRE(NTY,':DT2',IDT2,LDT2,M,NN)
      IF ( ICOST .EQ. 0 ) THEN
          NNX=NX
          NNY=NY
      ELSE
          NNX=1
          NNY=1
      END IF
      KKY  = NNY*KX
      KKX  = NNX*KY
      IAX1 = 0
      LAX1 =  KKY
      CALL READRE(NTY,':AX1',IAX1,LAX1,M,NN)
      IBX1 = 0
      LBX1 =  KKY
      CALL READRE(NTY,':BX1',IBX1,LBX1,M,NN)
      ICX1 = 0
      LCX1 =  KKY
      CALL READRE(NTY,':CX1',ICX1,LCX1,M,NN)
      IAY1 = 0
      LAY1 =  KKX
      CALL READRE(NTY,':AY1',IAY1,LAY1,M,NN)
      IBY1 = 0
      LBY1 =  KKX
      CALL READRE(NTY,':BY1',IBY1,LBY1,M,NN)
      ICY1 = 0
      LCY1 =  KKX
      CALL READRE(NTY,':CY1',ICY1,LCY1,M,NN)
      IBX2 = 0
      LBX2 =  NNY*NX
      CALL READRE(NTY,':BX2',IBX2,LBX2,M,NN)
      IBY2 = 0
      LBY2 =  NNX*NY
      CALL READRE(NTY,':BY2',IBY2,LBY2,M,NN)
      IF ( KKX .GT. KKY ) THEN
         KK=KKX
         KN=NNX*NY
      ELSE
         KK=KKY
         KN=NNY*NX
      END IF
      IAHX = 0
      LAHX =  KKY
      CALL READRE(NTY,':AHX',IAHX,LAHX,M,NN)
      IBHX = 0
      LBHX =  KKY
      CALL READRE(NTY,':BHX',IBHX,LBHX,M,NN)
      ICHX = 0
      LCHX =  KKY
      CALL READRE(NTY,':CHX',ICHX,LCHX,M,NN)
      IAHY = 0
      LAHY =  KKX
      CALL READRE(NTY,':AHY',IAHY,LAHY,M,NN)
      IBHY = 0
      LBHY =  KKX
      CALL READRE(NTY,':BHY',IBHY,LBHY,M,NN)
      ICHY = 0
      LCHY =  KKX
      CALL READRE(NTY,':CHY',ICHY,LCHY,M,NN)
      IBMM = 0
      LBMM =  KK
      CALL READRE(NTY,':BMM',IBMM,LBMM,M,NN)
      IAMV = 0
      LAMV =  KK
      CALL READRE(NTY,':AMV',IAMV,LAMV,M,NN)
      ICMM = 0
      LCMM =  KK
      CALL READRE(NTY,':CMM',ICMM,LCMM,M,NN)
      ICVM = 0
      LCVM =  KK
      CALL READRE(NTY,':CVM',ICVM,LCVM,M,NN)
      IBVV = 0
      LBVV =  KN
      CALL READRE(NTY,':BVV',IBVV,LBVV,M,NN)
      IABB2 = 0
      LBB2  =  KN
      CALL READRE(NTY,':BB2',IABB2,LBB2,M,NN)
      CALL ADINTL(NX,NY,KX,KY,HX,HY,A,B,NNX,NNY,NC,DT1,TT,TR,IUZ,IN1,
     +   IN2,IN3,IN4,COEF,M(IDT2),M(IAV),M(IAXM),M(IAXL),M(IAD),M(IAG1),
     +     M(IAG2),M(IAG3),M(IAG4),M(IAX1),M(IBX1),M(ICX1),M(IBX2),
     +     M(IAY1),M(IBY1),M(ICY1),M(IBY2),M(IAHX),M(IBHX),M(ICHX),
     +     M(IAHY),M(IBHY),M(ICHY),U0,XM0,XL0,IMPRIM)
      CALL ADI(NX,NY,KX,KY,HX,HY,TOL,NC,NUMIT,NNX,NNY,IN1,IN2,IN3,IN4,
     +     TR,F,M(IDT2),M(IAV),M(IAXM),M(IAXL),M(IAD),M(IAE),M(IAG1),
     +     M(IAG2),M(IAG3),M(IAG4),M(IAX1),M(IBX1),M(ICX1),M(IBX2),
     +     M(IAY1),M(IBY1),M(ICY1),M(IBY2),M(IAHX),M(IBHX),M(ICHX),
     +     M(IBMM),M(IBVV),M(ICVM),M(ICMM),M(IAMV),M(IABB2),IMPRE,
     +     IMPRIM)
C
C       ADRESSAGE ET CONSTRUCTION DU FICHIER B
C       --------------------------------------
C
      CALL INICSD(M,'B   ',NIB,NZB,16,NCB,ICB)
      LB0=32
      NTY=1
      CALL READRE(NTY,CHAR4(NB0),IAB0,LB0,M,NN)
      NTASD=0
      CALL INTAB0('B   ',NIB,NTASD,M(IAB0))
      LB2=11
      NTY=1
      CALL READRE(NTY,CHAR4(NB2),IAB2,LB2,M,NN)
      LB3=2
      NTY=1
      CALL READRE(NTY,CHAR4(NB3),IAB3,LB3,M,NN)
      LB4=6*NTE
      NTY=5
      CALL READRE(NTY,CHAR4(NB4),IAB4,LB4,M,NN)
      M(IAB2)=5
      M(IAB2+1)=2
      M(IAB2+2)=1
      M(IAB2+3)=3*NTE
      M(IAB2+4)=1
      M(IAB2+5)=1
      M(IAB2+6)=NTE
      M(IAB2+7)=1
      M(IAB2+8)=1
      M(IAB2+9)=3*NTE
      M(IAB2+10)=-2
      M(IAB3)=0
      M(IAB3+1)=3*NTE
C      NT2=NTE*2    OPTIM
      DO 90 I=1,LV
      M(IAB4+I-1) = M(IAV+I-1)
      M(IAB4+LV+I-1) = M(IAXM+I-1)
   90 M(IAB4+2*LV+I-1) = M(IAXL+I-1)
C
C      SAUVEGARDE DE LA S.D.S. B
C      -----------------------
C
      LZ=16
C      NOPT=0   OPTIM
      CALL SDSAUV(M,'B   ',NFB,NIB,NZB,LZ,NCB,ICB,NMOT)
      IF ( NFB .GT. 0 ) THEN
C
C      ECRITURE DE B SUR LE FICHIER NFB ( SI NFB > 0 )
C      --------------------------------------------------
C
         WRITE(NFB) LB4,(M(IAB4+I-1),I=1,LB4)
      ELSE
         IF ( NFB .LT. 0 ) THEN
              WRITE(IMPRIM,100) NFB
              STOP
           END IF
      END IF
      END
