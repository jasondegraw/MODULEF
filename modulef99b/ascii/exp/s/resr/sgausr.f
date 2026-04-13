      SUBROUTINE SGAUSR(MATF,SMF,LIGNE,SECOND,FRONT,FRON1,FRON2,BLOC,
     +                  LIBF,IND,NRF,NSECM,KELIM,NOEUD,NDEG,REPS,LONREE,
     +                 NTYPFR,EPS,NFGAUS,IMPRE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  UTILITAIRE  SGAUSR
C                  ******************
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C **********************************************************************
C
C    METHODE DE GAUSS POUR UNE MATRICE SYMETRIQUE : ELIMINATION
C    DES D.L ASSOCIES A UN NOEUD
C
C               VERSION SIMPLE PRECISION
C               ........................
C
C
C    MATF      : MATRICE FRONTALE
C    SMF       : SECOND MEMBRE FRONTAL
C    LIGNE     : TABLEAU UTILITAIRE STOCKANT UNE LIGNE DE MATF
C    SECOND    : TABLEAU UTILITAIRE STOCKANT LES SECONDS MEMBRES
C                ASSOCIES AU TABLEAU LIGNE
C    FRONT     : LISTE DE TOUS LES NOEUDS
C    FRON1(I)  : ADRESSE DANS FRONT DU PREMIER NOEUD DU FRONT NO I
C    FRON2(I)  : ADRESSE DANS FRONT DU DERNIER NOEUD DU FRONT NO I
C    BLOC     : TABLEAU UTILITAIRE DES VALEURS BLOQUEES
C    LIBF(I)     : NOMBRE DE D.L DES NOEUDS DU IEME FRONT
C    IND         ADRESSE DANS SMF DU PREMIER D.L D UN NOEUD
C    NRF       : RANG DU SYSTEME FRONTAL
C    NSECM     : NOMBRE DE SECONDS MEMBRES DU SYSTEME FRONTAL
C    KELIM     : ADRESSE DANS FRONT DU NOEUD A DESACTIVER
C    NOEUD     : NUMERO DU NOEUD A DESACTIVER (NUMEROTATION GLOBALE)
C    NDEG      : NOMBRE DE D.L ASSOCIES AU NOEUD
C    NTYPFR    : NOMBRE DE FRONTS
C    EPS       : VALEUR MINIMALE SIGNIFICATIVE ADMISE POUR UN
C                ELEMENT DE LA MATRICE FRONTALE
C    NFGAUS    : FICHIER STOCKANT LA MATRICE U DE LA FACTORISATION A=L.U
C
C **********************************************************************
      INTEGER FRONT,FRON1,FRON2
      REAL MATF,LIGNE,SECOND,SMF,BLOC,PIVOT
      DIMENSION MATF(*),LIGNE(*),SECOND(*),FRONT(*),FRON1(*),FRON2(*),
     +LIBF(*),IND(*),SMF(NRF,*),BLOC(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
 1000 FORMAT (//,'0',131('+'),/10X,'ERREUR DANS  L''ELIMINATION DU',I3,
     +'IEME D.L DU NOEUD NO',I6,/10X,'VALEUR DU PIVOT',G13.5,'   VALEUR
     +DE EPS',G13.5/,'0',131('+'))
 2000 FORMAT (' ELIMINATION DU NOEUD',I6,3X,I4,'IEME D.L   VALEUR DU PIV
     +OT',2X,G13.5)
C
C
      LE=(NRF+NSECM)*LONREE+1
      LE2=2
      K01=IND(KELIM)
      K02=K01+NDEG
C ......................................................................
C ...................    ENREGISTREMENT DE LA LIGNE A ELIMINER    ......
C ......................................................................
      DO 1 I=1,NDEG
         L=K01+I
         L1=L+1
         LL=(L*L-L)/2
         DO 2 INCO=1,L
           LLINCO=LL+INCO
           LIGNE(INCO)=MATF(LLINCO)
    2    CONTINUE
         IF (L-NRF) 4,3,3
    4    DO 5 INCO=L1,NRF
           LLINCO=L+(INCO*INCO-INCO)/2
           LIGNE(INCO)=MATF(LLINCO)
    5    CONTINUE
    3    DO 6 INC=1,NSECM
    6      SECOND(INC)=SMF(L,INC)
       IF(BLOC(L)-REPS) 510,51,510
C
C
C             %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
C             %    ELIMINATION D UN DEGRE BLOQUE      %
C             %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
C
C
  510    Y=BLOC(L)
         BLOC(L)=REPS
         DO 50 J=1,NTYPFR
         J1=FRON1(J)
         J2=FRON2(J)
         ND=LIBF(J)
         DO 50 INCO=J1,J2
         KFRON=FRONT(INCO)
         IF (KFRON) 520,50,52
   52    KFRON=IND(INCO)
         K1=KFRON+1
         K2=KFRON+ND
         DO 53 INC=K1,K2
         COEF=LIGNE(INC)*Y
         IF (ABS(COEF)-EPS) 53,53,530
  530    DO 531 NS=1,NSECM
  531    SMF(INC,NS)=SMF(INC,NS)-COEF
   53    CONTINUE
         GO TO 50
  520         KFRON=IND(INCO)
              K1=KFRON+1
              K2=KFRON+ND
              DO 663 INC=K1,K2
              IF(BLOC(INC)-REPS) 663,600,663
  600         COEF=LIGNE(INC)*Y
              IF (ABS(COEF)-EPS)  663,663,664
  664         DO 668 NS=1,NSECM
  668          SMF(INC,NS)=SMF(INC,NS)-COEF
  663          CONTINUE
   50    CONTINUE
         IF (I-NDEG) 532,533,533
  532    DO 534 INC=L1,K02
         IF (BLOC(INC)-REPS) 534,538,534
  538    COEF=LIGNE(INC)*Y
         IF(ABS(COEF)-EPS) 534,534,535
  535    DO 536 NS=1,NSECM
  536    SMF(INC,NS)=SMF(INC,NS)-COEF
  534    CONTINUE
  533    DO 537 J=1,NRF
  537    LIGNE(J)=0.
         LIGNE(L)=1.
         DO 511 NS=1,NSECM
  511    SECOND(NS)=Y
         GO TO 30
C
C
C              %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
C              %    ELIMINATION D UN DEGRE NON BLOQUE   %
C              %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
C
C
C ......................................................................
C ...................     ELIMINATION DANS LA MATRICE MATF     .........
C ......................................................................
   51    PIVOT=LIGNE(L)
         IF (ABS(PIVOT)-EPS) 54,54,55
   54      WRITE (IMPRIM,1000) I,NOEUD,PIVOT,EPS
         STOP
   55    PIVOT=1./PIVOT
         DO 10 J=1,NTYPFR
           J1=FRON1(J)
           J2=FRON2(J)
           ND=LIBF(J)
           DO 11 INCO=J1,J2
              KFRON=FRONT(INCO)
              IF (KFRON)  12,11,12
   12         KFRON=IND(INCO)
              K1=KFRON+1
              K2=KFRON+ND
              DO 13 INC=K1,K2
              COEF=LIGNE(INC)*PIVOT
              IF (ABS(COEF)-EPS)  13,13,14
   14         DO 17 JNC=INC,NRF
  170         KI=INC+(JNC*JNC-JNC)/2
              MATF(KI)=MATF(KI)-LIGNE(JNC)*COEF
   17         CONTINUE
C ......................................................................
C ...................    ELIMINATION DANS LE SECOND MEMBRE     .........
C ......................................................................
              DO 18 NS=1,NSECM
   18         SMF(INC,NS)=SMF(INC,NS)-SECOND(NS)*COEF
   13         CONTINUE
   11      CONTINUE
   10    CONTINUE
C ......................................................................
C ...................     ELIMINATION DANS LE BLOC DU NOEUD     ........
C ......................................................................
         IF (I-NDEG)  20,30,30
   20         DO 21 INC=L1,K02
  210      COEF=LIGNE(INC)*PIVOT
           IF (ABS(COEF)-EPS)  21,21,22
   22      DO 24 JNC=INC,NRF
  240         KI=INC+(JNC*JNC-JNC)/2
              MATF(KI)=MATF(KI)-LIGNE(JNC)*COEF
   24      CONTINUE
           DO 23 NS=1,NSECM
   23      SMF(INC,NS)=SMF(INC,NS)-SECOND(NS)*COEF
   21    CONTINUE
C ......................................................................
C ...................    REINITIALISATION DE LA PLACE MEMOIRE     ......
C ...................    ANNULATION DE LA LIGNE L      .................
C ...................    ANNULATION DES SECONDS MEMBRES L     ..........
C ......................................................................
   30    IF (IABS(IMPRE).GT.6)  WRITE (IMPRIM,2000) NOEUD,I,LIGNE(L)
         WRITE (NFGAUS) LE,(LIGNE(J),J=1,NRF),(SECOND(J),J=1,NSECM),L
         DO 31 INCO=1,L
           LLINCO=LL+INCO
   31      MATF(LLINCO)=0.
         IF (L-NRF)  32,33,33
   32    DO 34 INCO=L1,NRF
           LLINCO=L+(INCO*INCO-INCO)/2
   34      MATF(LLINCO)=0.
   33    DO 35 NS=1,NSECM
   35      SMF(L,NS)=0.
    1 CONTINUE
      WRITE (NFGAUS) LE2,NOEUD,NDEG
      END
