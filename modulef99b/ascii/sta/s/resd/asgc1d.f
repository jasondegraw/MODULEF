      SUBROUTINE ASGC1D(NONOEU,AA,AAA,LOA,NTAE6,N4,N5,NODL,NFTAE,NOTMAE,
     +    NETAE,NE,NTDL,NCODSA,NTACE,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP  ASGC1D
C                   ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :  CE SP ASSEMBLE LA MATRICE DU SYSTEME A PARTIR DES MATRICES
C -----  ELEMENTAIRES POUR 1 OU PLUSIEURS DL PAR NOEUD
C        VERSION DOUBLE PRECISION
C
C PARAMETRES D'ENTREE:
C -------------------
C NONOEU : NO DES NOEUDS DE L'ELEMENT COURANT
C AA     : MATRICE ELEMENTAIRE
C N4     : POINTEUR AMAT4 SUR LES NUMEROS DES COEFFICIENTS DIAGONAUX
C N5     : POINTEUR AMAT5 SUR LES COLONNES
C NODL   : TABLEAU DES NUMEROS DE CHAQUE DL DE CHAQUE ELEMENT
C                (NODL EST CALCULE DANS CE PROGRAMME)
C NFTAE  : NO DU FICHIER EN ACCES SEQUENTIEL DE LA SD TAE
C NOTMAE : NO PARMI LES TABLEAUX ASSOCIES A CHAQUE ELEMENT
C          DE LA MATRICE ELEMENTAIRE A ASSEMBLER
C NETAE  : NBRE D'ENREGISTREMENTS A LIRE AVANT D'ARRIVER A LA BOUCLE
C          SUR LES ELEMENTS DE LA SD TAE
C NE     : NBRE D'ELEMENTS DU MAILLAGE
C NTDL   : ORDRE DE LA MATRICE A
C NCODSA :  1 SYMETRIQUE,0 DIAGONALE , -1 NON SYMETRIQUE
C NTACE  : NBRE TOTAL DE TABLEAUX ASSOCIES A CHAQUE ELEMENT
C
C PARAMETRES DE SORTIE :
C ---------------------
C A      : MATRICE STOCKEE LIGNE PAR LIGNE ET NE COMPORTANT
C          QUE LES ELEMENTS NON NULS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET  LAN189 PARIS ET IRIA   DECEMBRE 1979
C                 P.JOLY       LAN189 PARIS           OCTOBRE  1992
C ......................................................................
      DOUBLE PRECISION A,AA,AAA
      DIMENSION NONOEU(*),N4(*),N5(*),NODL(*),NTAE6(*)
      DIMENSION A(*),AA(*),AAA(LOA,*)
C
C
C     SAUT DES NETAE PREMIERS ENREGISTREMENTS DE LA SD TAE
C
      REWIND NFTAE
             DO 6 N=1,NETAE
             READ (NFTAE)
    6        CONTINUE
C
C     INITIALISATIONS DE LA MATRICE A
C
C
      IF(NCODSA) 7,8,7
    7 N=N4(NTDL+1)
      GO TO 9
    8 N=NTDL
C
    9       DO 32 I=1,N
            A(I)=0.D0
   32       CONTINUE
C
      NOT1=NOTMAE-1
      NOT2=NTACE-(NOT1+1)
C
C     NTYPE : NO CODE DE L'ELEMENT ACTUEL
C     NOEUD :NOMBRE DE SES NOEUDS
C     NONOEU:NO DES NOEUDS DE L'ELEMENT
C
C
C     BOUCLE SUR LES ELEMENTS
C
            DO 1 II=1,NE
            READ(NFTAE) LE,NTYPE,NOEUD,(NONOEU(I),I=1,NOEUD)
            IF(NOT1) 40,40,41
C           SAUT DES TABLEAUX INUTILES
   41            DO 42 J=1,NOT1
                 READ(NFTAE)
   42            CONTINUE
   40       JNUM=1
C
C           LECTURE SUR LE FICHIER NFTAE DES MATRICES ELEMENTAIRES AA
C
           READ(NFTAE) LE,(NTAE6(I),I=1,LE)   
           IF(NCODSA) 62,63,63
   63       IF(LE.EQ.3.AND.AA(1).EQ.0.D0) JNUM=0
            GO TO 64                            
   62       IF(LE.EQ.4.AND.AAA(1,1).EQ.0.D0) JNUM=0
C
   64       IF(NOT2) 50,50,51
   51            DO 52 J=1,NOT2
                 READ(NFTAE)
   52            CONTINUE
C
C          NODL CONTIENT LE NO DE CHAQUE DL DE L'ELEMENT
C
   50      IF(JNUM.EQ.0) GO TO 1
           NDLEL=0
                 DO 10 J=1,NOEUD
                 JNUM=NONOEU(J)
                 JM6=NDL(JNUM)
                 JL=NDL(JNUM+1)-JM6
                      DO 11 JJ=1,JL
                      NODL(NDLEL+JJ)=JM6+JJ
   11                 CONTINUE
                 NDLEL=NDLEL+JL
   10            CONTINUE
C
C           CHOIX DU TRAITEMENT D'ASSEMBLAGE
C                          
            IF(NCODSA) 17,16,15
C
C           A DIAGONALE
C
   16            DO 21 J=1,NDLEL
                 JNUM=NODL(J)
                 A(JNUM)=A(JNUM)+AA(J)
   21            CONTINUE
            GO TO 1
C
C           A SYMETRIQUE
C
   15       IAA=0
                 DO 35 J=1,NDLEL
                      DO 36 I=1,J
                      INUM=NODL(I)
                      JNUM=NODL(J)
                      IAA=IAA+1
                      IF(JNUM-INUM) 37,38,38
C
C                     ON INTERVERTIT INUM ET JNUM POUR ETRE DANS LA PART
C                     TRIANGULAIRE INFERIEURE DE LA MATRICE
C
   37                 III=INUM
                      INUM=JNUM
                      JNUM=III
C
C                     K1,K2:ADRESSES DES PREMIERS ET DERNIERS COEFFICIEN
C                     DE LA LIGNE
C
   38                 K1=N4(JNUM)+1
                      K2=N4(JNUM+1)
C
C                     RECHERCHE DE L'ADRESSE DE STOCKAGE DU COEFFICIENT
C                     DANS LA MATRICE
C
                           DO 22 K=K1,K2
                           IF(INUM.NE.N5(K)) GO TO 22
                           A(K)=A(K)+AA(IAA)
                           GO TO 36
   22                      CONTINUE
   36                 CONTINUE
   35            CONTINUE
                 GO TO 1
C
C
C           A NON SYMETRIQUE
C
   17            DO 45 J=1,NDLEL
                      JNUM=NODL(J)
C
C                     K1,K2:ADRESSES DES PREMIERS ET DERNIERS COEFFICIEN
C                     DE LA LIGNE
C
                      K1=N4(JNUM)+1
                      K2=N4(JNUM+1)
                      DO 46 I=1,NDLEL
                      INUM=NODL(I)
C
C                     RECHERCHE DE L'ADRESSE DE STOCKAGE DU COEFFICIENT
C                     DANS LA MATRICE
C
                           DO 43 K=K1,K2
                           IF(INUM.NE.N5(K)) GO TO 43
                           A(K)=A(K)+AAA(J,I)
                           GO TO 46
   43                      CONTINUE
   46                 CONTINUE
   45            CONTINUE
    1       CONTINUE
      END
