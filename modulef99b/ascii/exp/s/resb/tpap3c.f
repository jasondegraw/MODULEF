      SUBROUTINE TPAP3C(N,MBCL5,NOEUD,NDLLE,VAL,NTDL,LBDPDL,NIVEAU,MUDL,
     +A,A1,A2)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     SP  TPAP3C
C                     ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT:   EFFECTUER  LES  PRODUITS A1= A*P  ,  A2=TP*A1
C  ----  POUR  P  MATRICE  DE  CHANGEMENT  DE LASE  ISSUE D'UNE RELATION
C         LINEAIRE ENTRE D.L . A MATRICE-PROFIL NON SYMETRIQUE
C         (NCODST=-1)  VERSION COMPLEXE SIMPLE PRECISION
C  PARAMETRES D'ENTREE:
C  --------------------
C  N     : NBRE DE COEFFICIENTS DE LA RELATION LINEAIRE (R.L)
C  MBCL5 : TABLEAU CONTENANT N,(NO NOEUD,NO D.L,I=1,N) DE LA R.L
C  NOEUD : NO DES NOEUDS ASSOCIES AUX D.L DE LA R.L
C  NDLLE : NOGLOBAL DES D.L DE LA R.L
C  VAL   : COEFFICIENTS DE LA R.L
C  NTDL  : NBRE TOTAL DE D.L OU ORDRE DES MATRICES A,A1,A2
C  LBDPDL: LARGEUR DE LA BANDE EN TERME DE D.L
C  NIVEAU: =0  A2=TP*A* P
C          =1   A1=A*P
C          =2   A2=TP*A1
C  MUDL  : MUDL(1)=0  MUDL(I+1)= ADRESSE DANS A DU I-EME COEF DIAGONAL
C  A       : MATRICE  D'ORDRE NTDL , DE MUDL(NTDL+1) COEFFICIENTS
C
C  PARAMETRES DE SORTIE:
C  ---------------------
C  A1    :  MATRICE  A*P
C  A2    :  MATRICE  TP*A1
C
C  ATTENTION: A1 ET A2 SONT SEULEMENT MODIFIEES ELLES DOIVENT ETRE
C  ---------- INITIALISEES AVANT ENTREE DANS LE SP.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC  1994  TEL : 93 74 94 71 
C  D'APRES : TPAP3D 
C ......................................................................
      COMPLEX VAL,A,A1,A2,VALMA1,VALMAX,X
      DIMENSION MBCL5(*),NOEUD(N),NDLLE(N),VAL(N),MUDL(*),A(*),A1(*),
     +A2(*)
C
C     PERMUTATION POUR AMENER LE PLUS GRAND COEFFICIENT AU DEBUT DE LA R
C     LINEAIRE VAL(1). NDLLE(I)=NO GLOBAL DU D.L I DE LA R.L EN SORTIE
C
      CALL CMAXRC(MBCL5,NOEUD,NDLLE,VAL)
C
      NDLMAX=NDLLE(1)
      VALMAX=VAL(1)
      VALMA1=1.D0/VALMAX
      NDLMA1=NDLMAX+1
      NDLMAB=MIN0(NDLMAX+LBDPDL,NTDL)
      IA0=MUDL(NDLMAX)
      IA1=MUDL(NDLMA1)
      IHM=(IA1-IA0)/2
      IMIMAX=NDLMAX-IHM
      IMAMAX=NTDL
C
C     CALCUL DE A1= A*P
C
      IF(NIVEAU.EQ.2)GOTO 10
C
C     TRAITEMENT DES COEFFICIENTS A (I,NDLMAX) IMIMAX=<I=<NDLMAX
C
      IA=IA0+IHM
              DO 1 I=IMIMAX,NDLMAX
              IA=IA+1
              A1(IA)=A(IA)/VALMAX
    1         CONTINUE
      IF(NDLMAX.GE.NTDL) GOTO4
      NM=MUDL(NDLMA1)
C     TRAITEMENT DES COEFFICIENTS A(I,NDLMAX)  I>NDLMAX
              DO 2 I=NDLMA1,NDLMAB
              NM1=MUDL(I+1)
              JH=(NM1-NM)/2
              JMI=I-JH
              IF(JMI.GT. NDLMAX) GOTO 3
              IA=NM1-I+NDLMAX-JH
              IMAMAX=I
              A1(IA)=A(IA)*VALMA1
    3         NM=NM1
    2         CONTINUE
C
C     TRAITEMENT DES COEFFICIENTS A(I,J) J APPARTIENT A LA RELATION LINE
C
    4         DO  5  I=IMIMAX,IMAMAX
              IAM=NCMUNS(I,NDLMAX,MUDL)
              IF(IAM.LE.0) GOTO 5
              X=A1(IAM)
                   DO 6  JJ=2,N
                   J=NDLLE(JJ)
                   IA=NCMUNS(I,J,MUDL)
                   IF(IA.EQ.0) GOTO 6
                   A1(IA)=A(IA)-VAL(JJ)*X
    6              CONTINUE
    5         CONTINUE
      IF(NIVEAU.EQ.1) RETURN
C
C     CALCUL DE A2= TP*A1
C
C     TRAITEMENT DES COEFFICIENTS A(NDLMAX,J)  IMAMAX=< J < NDLMAX
C
   10 IA=IA0
      NM=NDLMAX-1
      IF(NM.LT.IMIMAX) GOTO 14
              DO  11 J=IMIMAX,NM
              IA= IA+1
              A2(IA)=A1(IA)*VALMA1
   11         CONTINUE
C
C     TRAITEMENT DES COEFFICIENTS  A(NDLMAX,J)  J>=NDLMAX
C
   14 NM=MUDL(NDLMAX)
              DO  12 I= NDLMAX,NDLMAB
              NM1=MUDL(I+1)
              JH=(NM1-NM)/2
              JMI=I-JH
              IF(JMI.GT.NDLMAX) GOTO13
              IA= NM1-I+NDLMAX
              IMAMAX= I
              A2(IA) =A1(IA)/VALMAX
   13         NM=NM1
   12         CONTINUE
C
C     TRAITEMENT DES COEFFICIENTS  A(I,J)  I APPARTENANT A LA R.L
C
              DO 15 J=IMIMAX,IMAMAX
              IAM=NCMUNS(NDLMAX,J,MUDL)
              IF(IAM.LE.0) GOTO 15
              X=A2(IAM)
                   DO 16 JJ=2,N
                   I=NDLLE(JJ)
                   IA=NCMUNS(I,J,MUDL)
                   IF(IA.LE.0) GOTO 16
                   A2(IA)=A1(IA)-VAL(JJ)* X
   16              CONTINUE
   15         CONTINUE
C
      END
