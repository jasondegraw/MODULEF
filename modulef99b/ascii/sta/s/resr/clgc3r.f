      SUBROUTINE CLGC3R(M,NTDL,NCLRL,NOPFI,NCART,NFBDCL,NIVO,
     +VTG,NCODSA,LIGNE,VALEUR,V,BDC5,BDC6,IABDC6,AMAT4,AMAT5,AMAT6,
     +NDSM,B)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT :
C    ----
C          PRISE EN COMPTE DES CONDITIONS AUX LIMITES EN R. L.
C          CAS NON SYMETRIQUE
C          SIMPLE PRECISION
C          A STOCKEE SUIVANT AMAT
C          BLOCAGE DE LA R.L. A SA VALEUR FINALE
C
C    PARAMETRES D'ENTREE :
C    --------------------
C          M     : SUPER-TABLEAU
C          NTDL  : NBRE TOTAL DE D.L.
C          NCLRL : NBRE DE RELATIONS LINEAIRES
C          NOPFI : NO D'OPTION DE STOCKAGE DE LA S.D. BDCL
C          NCART : NBRE DE COUPLES DE CARTES DECRIVANT LES
C                  CONDITIONS U(I)=ALPHA(I)
C          NFBDCL: NO DE FICHIER DE LA S.D. BDCL
C          NIVO  : =0  CONDITIONS AUX LIMITES SUR A SEULEMENT
C                  #0  ---------------------------- ET B
C          VTG   : VALEUR DE MULTIPLICATION DES COEFFICIENTS
C                  DIAGONAUX DES D.L. BLOQUES
C          NCODSA: CODE DE STOCKAGE DE A
C          LIGNE : TABLEAU DES NOS GLOBAUX DES D.L. EN R.L.
C          VALEUR: COEFFICIENTS DE LA RELATION LINEAIRE
C          V     : COEFFICIENTS DE LA LIGNE K
C          BDC5  : 5-EME TABLEAU DE LA S.D. BDCL
C          BDC6  : 6-EME TABLEAU DE LA S.D. BDCL
C          IABDC6: ADRESSE DANS M DU TABLEAU PRECEDENT
C          AMAT4 : POINTEUR AMAT4 SUR LES COEFFICIENTS DIAGONAUX
C          AMAT5 : POINTEUR AMAT5 SUR LES NOS DE COLONNE
C          AMAT6 : MATRICE A STOCKEE SUIVANT AMAT NON SYMETRIQUE
C          NDSM  : NOMBRE DE SECONDS MEMBRES
C          B     : SECONDS MEMBRES B(NDSM,NTDL)
C
C    PARAMETRES DE SORTIE :
C    ---------------------
C          A     : EST MODIFIE EN SORTIE SELON NIVO
C          B     : -------------------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C         PROGRAMMEUR : P.JOLY (LABO A.N. PARIS OCTOBRE 80)
C ......................................................................
      INTEGER BDC5,AMAT4,AMAT5
      DIMENSION VALEUR(*),BDC5(*),BDC6(*),AMAT4(*),AMAT5(*),AMAT6(*)
     +,B(NDSM,*),LIGNE(*),M(*),V(*)
C
      IF(NOPFI.EQ.0.OR.NCART.EQ.0) GO TO 1
C    SAUT DES ENREGISTREMENTS INUTILES
      DO 90 I=1,NCART
      READ(NFBDCL)
   90 CONTINUE
C
    1 LL=1
      LL1=0
C
C   BOUCLE SUR LE NOMBRE DE COND. AUX LIMITES EN R.L.
C   ------------------------------------------------
C
      DO 3 IJ=1,NCLRL
C   LECTURE SUR FICHIER NFBDCL DE (N(I),(NOEUD(J),
C                               NDLI(J),V(J),J=1,N(I))
      IF(NOPFI.EQ.1) READ(NFBDCL) LE,L,(BDC5(J),J=1,L),
     +                               L,(M(IABDC6-1+J),J=1,L)
       N=BDC5(LL)
       RMAX=0.D0
       DO 2 J=1,N
       JJ=LL+2*J
       LIGNE(J)=NDL(BDC5(JJ-1))+BDC5(JJ)
       VALEUR(J)=BDC6(LL1+J+1)
       IF(ABS(VALEUR(J)).LE.RMAX) GO TO 2
       JMAX=J
       RMAX=ABS(VALEUR(J))
    2  CONTINUE
       LIGNEN=LIGNE(N)
       LIGNE(N)=LIGNE(JMAX)
       LIGNE(JMAX)=LIGNEN
       VALEUR(N)=BDC6(LL1+JMAX+1)
       VALEUR(JMAX)=BDC6(LL1+N+1)
       NM1=N-1
C
C     CLASSEMENT DES D.L. DE LA R.L. PAR ORDRE CROISSANT
C
       DO 4 J=1,NM1
       DO 4 K=J,NM1
       IF(LIGNE(K)-LIGNE(J)) 5,4,4
    5  LIGNEJ=LIGNE(J)
       LIGNE(J)=LIGNE(K)
       LIGNE(K)=LIGNEJ
       VAL=VALEUR(J)
       VALEUR(J)=VALEUR(K)
       VALEUR(K)=VAL
    4  CONTINUE
       VAL=BDC6(LL1+1)
C
C       SAUVEGARDE DE LA LIGNE K DE AMAT6
C
       K=LIGNE(N)
       L=0
       K1=AMAT4(K)+1
       K2=AMAT4(K+1)
       K3=K2+1-K1
       K2M1=K2-1
       DO 6 JK=K1,K2
       L=L+1
    6  V(L)=AMAT6(JK)
C
C
C                    MODIFICATION DE LA STRUCTURE AMAT
C                    ---------------------------------
C
C
C       INC=0      OPTIM
C       INCO=0    OPTIM
       DO 8 J=1,NTDL
       J1=AMAT4(J)+1
       J2=AMAT4(J+1)-1
C       J3=J2+1      OPTIM
       IF(J2.LT.J1) GO TO 8
C
C
C      ORIENTATION DES RECHERCHES
C      ..........................
C
       DO 7 JR=1,N
       IF(J-LIGNE(JR)) 7,60,7
    7  CONTINUE
C
C   * 1)  LE D.L J NE FAIT PAS PARTIE DE LA  R.L
C   *     RECHERCHE DES ELEMENTS DE LA COLONNE K=LIGNE(N)
C
       JK=J1
       IF(K-AMAT5(J1)) 8,12,9
    9  JK=J2
       IF(AMAT5(J2)-K) 8,12,10
C       LE D.L. K EST DANS L'INTERVALLE AMAT5(J1)....AMAT5(J2)
C       ON RECHERCHE K DANS LA LIGNE J PAR DICHOTOMIE
   10  JI=J1
       JS=J2
   20  JK=(JI+JS)/2
       IF(AMAT5(JK)-K) 11,12,13
   11  JI=JK
       GO TO 40
   13  JS=JK
   40  IF(JI+1-JS)     20,41,14
   41  JK=JI
       IF(AMAT5(JI)-K) 42,12,14
   42  JK=JS
       IF(AMAT5(JS)-K) 14,12,14
C       LE D.L. K N'EST PAS DANS LA LIGNE J
C .......................... FORMULE  0
C      AMAT6(JK)=AMAT6(JK)
   14  GO TO 8
C       LE D.L. K       EST DANS LA LIGNE J
C       ON RECHERCHE DANS CETTE LIGNE CHACUN DES D.L. DE LA R.L.
   12  DO 26  JR=1,NM1
       KR=LIGNE(JR)
       JI=J1
       JS=J2
   21  JKR=(JI+JS)/2
       IF(AMAT5(JKR)-KR) 15,16,17
   15  JI=JKR
       GO TO 22
   17  JS=JKR
   22  IF(JI+1-JS)       21,23,26
   23  IF(AMAT5(JI)-KR)  24,25,24
   24  JKR=JS
       GO TO 16
   25  JKR=JI
   16  J1=JKR
C .......................... FORMULE  3
       AMAT6(JKR)=AMAT6(JKR)-AMAT6(JK)*VALEUR(JR)/VALEUR(N)
   26  CONTINUE
C .......................... FORMULE  6
       AMAT6(JK)=AMAT6(JK)/VALEUR(N)
       GO TO 8
C
C   * 2)  LE D.L J FAIT PARTIE DE LA R.L
C
   60  IF(J-K) 62,61,62
   61  DO 63 JK=K1,K2M1
       KR=AMAT5(JK)
       DO 64 JKR=1,NM1
       IF(KR-LIGNE(JKR)) 64,65,64
   64  CONTINUE
C .......................... FORMULE  2
       AMAT6(JK)=V(JK+1-K1)/VALEUR(N)
       GO TO 63
C .......................... FORMULE  5
   65  AMAT6(JK)=(V(JK+1-K1)-V(K3)*VALEUR(JKR)/VALEUR(N))/VALEUR(N)
   63  CONTINUE
C .......................... FORMULE  8
       AMAT6(K2)=V(K3)/(VALEUR(N)*VALEUR(N))
       GO TO 8
C
   62  DO 73 JK=J1,J2
       IF(AMAT5(JK)-K) 73,74,73
   73  CONTINUE
       AJK=0.D0
       GO TO 620
   74  AJK=AMAT6(JK)
  620  J2=AMAT4(J+1)
       DO 66 JK=J1,J2
       JKL=AMAT5(JK)
       DO 67 JKR=1,N
       IF(JKL-LIGNE(JKR)) 67,68,67
   67  CONTINUE
       DO 69 JKJ=K1,K2M1
       IF(JKL-AMAT5(JKJ)) 69,70,69
   69  CONTINUE
       GO TO 66
C .......................... FORMULE  1
   70  AMAT6(JK)=AMAT6(JK)-V(JKJ+1-K1)*VALEUR(JR)/VALEUR(N)
       GO TO 66
   68  IF(JKL-K) 72,71,72
   72  DO 76 JL=K1,K2M1
       IF(AMAT5(JL)-JKL) 76,77,76
   76  CONTINUE
       AKL=0.D0
       GO TO 78
   77  AKL=V(JL+1-K1)
C .......................... FORMULE  4
   78  AMAT6(JK)=AMAT6(JK)-(AJK*VALEUR(JKR)
     +   +VALEUR(JR)*(AKL-V(K3)*VALEUR(JKR)/VALEUR(N)))/VALEUR(N)
       GO TO 66
C .......................... FORMULE  7
   71  AMAT6(JK)=(AMAT6(JK)-V(K3)*VALEUR(JR)/VALEUR(N))/VALEUR(N)
   66  CONTINUE
    8  CONTINUE
C
C       MODIFICATION DU SECOND MEMBRE : B = TP * B
C
      IF (NIVO .NE. 0)  THEN
         DO 50 JS=1,NDSM
         B(JS,LIGNE(N))=B(JS,LIGNE(N))/VALEUR(N)
         DO 50 JR=1,NM1
   50    B(JS,LIGNE(JR))=B(JS,LIGNE(JR))-B(JS,LIGNE(N))*VALEUR(JR)
      ENDIF
C
C     BLOCAGE DU NOEUD A LA VALEUR FINALE DE LA R.L.
C
C
      NOEUD1=BDC5(LL+2*JMAX-1)
      NOEUD2=NOEUD1
      NOEUD3=1
      ND1=BDC5(LL+2*JMAX)
      ND2=ND1
      ND3=1
      CALL BLGC1R(NOEUD1,NOEUD2,NOEUD3,ND1,ND2,ND3,
     +VAL,NIVO,VTG,NTDL,NCODSA,AMAT4,AMAT5,AMAT6,NDSM,B)
C
C    MISE A JOUR POUR LA R.L. SUIVANTE
C
      IF(NOPFI.EQ.1) GO TO 3
      LL=LL+2*N+1
      LL1=LL1+(N+1)
    3 CONTINUE
C
      END
