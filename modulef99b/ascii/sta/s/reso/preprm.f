      SUBROUTINE PREPRM(M,NTDL,NTYB,NCLRL,NCART,NOPTFI,NFBDCL,BDC5,
     +RBDC6,DBDC6,IABDC6,AMAT4,AMAT5,ZMAT5,LIGNE,LIGN,IA1,IA2,L5)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                        SP  PREPRM
C                        ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT :
C     ----
C           MODIFICATION DES POINTEURS AMAT4 ET AMAT5 DE LA MATRICE
C           EN CAS DE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C                      (NCLRL>0)
C                  CAS NON SYMETRIQUE
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PARAMETRES D'ENTREE :
C     -------------------
C     M       : SUPER-TABLEAU
C     NTDL    : NBRE TOTAL DE D.L. (ORDRE DE LA MATRICE)
C     NTYB    : TYPE DES TABLEAUX BDC4 ET BDC6 DE LA S.D.E. BDCL
C     NCLRL   : NBRE DE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C     NCART   : NBRE DE CARTES DECRIVANT LES BLOCAGES DES D.L.
C               DU TYPE U(I)=ALPHA(I)
C     NOPTFI  : NUMERO D'OPTION DE STOCKAGE DE LA S.D.E. BDCL
C     NFBDCL  : NUMERO DE FICHIER DE LA S.D.E. BDCL
C     BDC5    : CONTIENT LES NOS DES NOEUDS ET D.L. LOCAUX
C               DES NOEUDS EN RELATION LINEAIRE
C     RBDC6   : VALEUR DES R.L. ET COEFFICIENTS
C     DBDC6   :--------------------------------(DOUBLE PRECISION)
C     IABDC6  : ADRESSE DU TABLEAU PRECEDENT DANS M
C     AMAT4   : POINTEUR AMAT4 SUR LES COEFFICIENTS DIAGONAUX
C               (AMAT4 EST MODIFIE DANS CE PROGRAMME)
C     AMAT5   : POINTEUR AMAT5 SUR LES NUMEROS DE COLONNE
C               (AMAT5 EST MODIFIE DANS CE PROGRAMME)
C     ZMAT5   : TABLEAU AUXILIAIRE
C     LIGNE   : -----------------
C     LIGN    : -----------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PARAMETRE DE SORTIE :
C     --------------------
C     L5      : NOUVELLE TAILLE DU TABLEAU AMAT5
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : P.JOLY (LABO A.N. PARIS OCTOBRE 80)
C ......................................................................
C ......................................................................
      DOUBLE PRECISION DBDC6(*),RMAX
      INTEGER AMAT4(*),AMAT5(*),ZMAT5(*),BDC5(*)
      DIMENSION RBDC6(*),LIGNE(*),LIGN(*),M(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
 1000 FORMAT(//,10X,'LONGUEUR DU TABLEAU ZMAT5',I5,'   INSUFFISANTE',//)
C
      CALL TYPMOT(NTYB,NBREMO)
      IF(NOPTFI.EQ.0.OR.NCART.EQ.0) GO TO 98
C   SAUT DES ENREGISTREMENTS INUTILES
      DO 97 I=1,NCART
      READ(NFBDCL)
   97 CONTINUE
   98 LL=1
      LL1=0
C
C   BOUCLE SUR LE NBRE DE CONDITIONS  LIMITES EN R.L.
C   ---------------------------------------------------
C
C
      DO 1 I=1,NCLRL
C   LECTURE SUR FICHIER NFBDCL DE N(I),(NOEUD(J),NDLI(J)
C                                     V(J)) ,J=1,N(I))
      IF(NOPTFI.EQ.1) READ(NFBDCL) LE,L,(BDC5(J),J=1,L),
     +                          L,(M(IABDC6-1+J),J=1,L)
      N=BDC5(LL)
C
C      CALCUL DE L'INDICE DE LA R.L. QUI A LE COEFFICIENT
C      LE PLUS GRAND EN VALEUR ABSOLUE
C
       RMAX=0.D0
       DO 2 J=1,N
       JJ=LL+2*J
       LIGNE(J)=NDL(BDC5(JJ-1))+BDC5(JJ)
       IF(NTYB.EQ.5) GO TO 3
       IF(ABS(RBDC6(LL1+J+1)).LT.RMAX) GO TO 2
       JMAX=J
       RMAX=ABS(RBDC6(LL1+J+1))
       GO TO 2
    3  IF(DABS(DBDC6(LL1+J+1)).LT.RMAX) GO TO 2
       JMAX=J
       RMAX=DABS(DBDC6(LL1+J+1))
    2  CONTINUE
       LIGNEN=LIGNE(N)
       LIGNE(N)=LIGNE(JMAX)
       LIGNE(JMAX)=LIGNEN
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
    4  CONTINUE
C
C       TABLEAU LIGN
C
        K1=AMAT4(LIGNE(N))+1
        K2=AMAT4(LIGNE(N)+1)
        L=0
        DO 6 JK=K1,K2
        L=L+1
    6   LIGN(L)=AMAT5(JK)
        NBRE=L
        DO 7 J=1,NM1
        LIGNEJ=LIGNE(J)
        DO 70 J1=1,NBRE
        IF(LIGN(J1).EQ.LIGNEJ) GO TO 7
   70   CONTINUE
        L=L+1
        LIGN(L)=LIGNEJ
    7   CONTINUE
        NP=L
C
C        RECLASSEMENT PAR ORDRE CROISSANT
C
        DO 71 J1=1,NP
        DO 71 J2=J1,NP
        IF(LIGN(J2)-LIGN(J1)) 72,71,71
   72   LIGNJ=LIGN(J1)
        LIGN(J1)=LIGN(J2)
        LIGN(J2)=LIGNJ
   71   CONTINUE
C
C                    MODIFICATION DE LA STRUCTURE AMAT
C                    ---------------------------------
C
       K=LIGNE(N)
       INC=0
       INCO=0
       DO 8 J=1,NTDL
       J1=AMAT4(J)+1
       J2=AMAT4(J+1)-1
C
C           ORIENTATION DES RECHERCHES
C           ..........................
C
       DO 60 JN=1,N
       IF(J-LIGNE(JN)) 60,61,60
   60  CONTINUE
C
C  *  1)     LE  D.L NE FAIT PAS PARTIE DE LA  R.L
C
       NBRE=NM1
       IA=IA1
       IF(J2.LT.J1) GO TO 8
       IF(K-AMAT5(J1)) 8,12,9
    9  IF(AMAT5(J2)-K) 8,12,10
C       RECHERCHE DES ELEMENTS DE LA COLONNE K=LIGNE(N)
C       LE D.L. K EST DANS L'INTERVALLE AMAT5(J1)....AMAT5(J2)
C       ON RECHERCHE K DANS LA LIGNE J PAR DICHOTOMIE
   10  JI=J1
       JS=J2
   20  JM=(JI+JS)/2
       IF(AMAT5(JM)-K) 11,12,13
   11  JI=JM
       GO TO 40
   13  JS=JM
   40  IF(JI+1-JS)     20,41,14
   41  IF(AMAT5(JI)-K) 42,12,14
   42  IF(AMAT5(JS)-K) 14,12,14
C       LE D.L. K N'EST PAS DANS LA LIGNE J
   14  GO TO 8
C       LE D.L. K       EST DANS LA LIGNE J
C       ON RECHERCHE DANS CETTE LIGNE CHACUN DES D.L. DE LA R.L.
C       S'IL EST PRESENT PAS DE MODIFICATION DES POINTEURS
C       SINON ON MODIFIE AMAT4 ET AMAT5
   12  JTEST=0
       DO 19 J0=1,NBRE
       K0=M(IA+J0)
       JI=J1
       JS=J2
       IF(AMAT5(J2+1)-K0) 21,19,21
   21  JM=(JI+JS)/2
       IF(AMAT5(JM)-K0) 15,16,17
   15  JI=JM
       GO TO 45
   17  JS=JM
   45  IF(JI+1-JS)        21,43,44
   43  IF(AMAT5(JI)-K0)  44,16,44
   44  IF(AMAT5(JS)-K0)  18,16,18
C       LE D.L. K0=LIGNE(J0) FAIT DEJA PARTIE DE LA LIGNE J
C       =>  PAS DE MODIFICATION DE LA STRUCTURE AMAT
   16  GO TO 19
C        LE D.L. K0=LIGNE(J0) NE FAIT PAS PARTIE DE LA LIGNE J
C        =>  MODIFICATION DE LA STRUCTURE AMAT
C
C            CREATION D'UN NOUVEAU COEFFICIENT DE LA MATRICE
   18   JTEST=1
        INC=INC+1
        ZMAT5(INC)=K0
   19   CONTINUE
        IF(JTEST) 8,8,22
   22   INC=INC+1
        INCO=INCO+1
        ZMAT5(INC)=-J
        IF(INC.GE.L5) GO TO 100
        GO TO 8
C
C  *  2)     LE D.L FAIT PARTIE DE LA  R.L
C
   61   NBRE=NP
        IA=IA2
        GO TO 12
    8   CONTINUE
C
C           MISE A JOUR DES POINTEURS AMAT4 ET AMAT5
C
       NN=NTDL+1
       K0=-ZMAT5(INC)
       LONG=INC-INCO
       L50=AMAT4(NN)+LONG
       DO 30 JJ=1,NTDL
       J=NN-JJ
       J1=AMAT4(J)+1
       J2=AMAT4(J+1)
       JS=J1+J2
       DO 33 J4=J1,J2
       J3=JS-J4
   33  AMAT5(J3+LONG)=AMAT5(J3)
       AMAT4(J+1)=J2+LONG
       IF(K0-J) 32,31,32
C      PAS DE MODIFICATION DE LA LIGNE J
   32  GO TO 30
C      MODIFICATION DE LA LIGNE J : INSERTION DE NOUVELLES COLONNES
   31  J20=J2+LONG-1
       INCM1=INC-1
       DO 34 J3=1,INCM1
       INC=INC-1
       J4=ZMAT5(INC)
       IF(J4) 35,35,36
   36  LONG=LONG-1
       AMAT5(J1+LONG)=J4
   34  CONTINUE
C
C      RECLASSEMENT PAR ORDRE CROISSANT
   35  J10=J1+LONG
       DO 38 J1=J10,J20
       DO 38 J2=J1 ,J20
       IF(AMAT5(J2)-AMAT5(J1)) 39,38,38
   39  J3=AMAT5(J1)
       AMAT5(J1)=AMAT5(J2)
       AMAT5(J2)=J3
   38  CONTINUE
C
C      MISE A JOUR DES POINTEURS
       K0=-ZMAT5(INC)
       IF(LONG) 50,50,30
   30  CONTINUE
C
C
C   MISE A JOUR POUR LA RELATION LINEAIRE SUIVANTE
C
   50 IF(NOPTFI.EQ.1) GO TO 1
      LL=LL+2*N+1
      LL1=LL1+N+1
    1 CONTINUE
      L5=L50
      RETURN
  100 WRITE (IMPRIM,1000) L5
      STOP
      END
