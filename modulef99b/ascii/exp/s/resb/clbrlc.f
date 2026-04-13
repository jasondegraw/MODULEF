      SUBROUTINE CLBRLC(M,MBCL2,MBCL5,BCL6,IABCL6,NCLRL,NFBDCL,NOPFI,
     +NDSM,NTDL,LBDPDL,IMPRE,NIVO,NCODST,VTG,MUDL,A,B, A1,A2,B1,NMA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                         SP CLBRLC
C                         ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT:BLOQUER LES CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C ----         A MATRICE PROFIL  NON SYMETRIQUE . POINTEUR PAR D.L
C              VERSION COMPLEXE SIMPLE PRECISION 
C
C PARAMETRES D'ENTREE:
C ---------------------
C M      : SUPER-TABLEAU
C MBCL2  : 3-EME TABLEAU DE LA S.D BDCL
C MBCL5  : CONTIENT LES NOS DES NOEUDS ET D.L LOCAUX DES R.L
C BCL6   : VALEUR DES R.L ET COEFFICIENTS (CF S.D BDCL )( COMPLEXE)
C IABCL6 : ADRESSE DU TABLEAU PRECEDENT DANS M
C NCLRL  : NBRE DE C.L EN R.L
C NFBDCL : NO SUPPORT DE LA S.D BDCL
C NOPFI  : PARAMETRE D'OPTION DE LECTURE DE LA S.D BDCL
C          =0  TOUT EST DEJA LU ET SE TROUVE EN M.C
C          =1  1 ENREGISTREMENT DE NFBDCL >0 PAR R.L
C NDSM   : NBRE DE SECONDS MEMBRES
C NTDL   : ORDRE DE A,A1,A2 ET MAX DU 2-EME INDICE DE B,B1
C LBDPDL : PLUS GRANDE DIFFERENCE ENTRE 2 D.L D'UN MEME ELEMENT
C IMPRE  : PARAMETRE D'IMPRESSION: <3 RIEN ; =3 LES BLOCAGES ;
C          =4 10 LIGNES DE A2 ET B1 ; =5 TOUT A2 ET B1
C NIVO   : =0 A1(IA)=VTG  B1 NON MODIFIE
C          =1 B1(IB)=VTG*V  A1 NON MODIFIEE
C          =2  A1(IA)=A(IA)*VTG ET B1(IB)=A(IA)*VTG*V
C          =3  B1(J)=B(J)-A(I,J)*V  POUR I  D.L BLOQUE A V
C               A1(I,I)=VTG   A1(I,J)=0.  B1(I)=V*VTG
C          =4  A1(I,I)=VTG  A1(I,J)=0. B1 NON MODIFIE
C NCODST : CODE DE STOCKAGE DE A ICI=-1 (A NON SYMETRIQUE)
C VTG    : (CF NIVO)
C NUDL   : MUDL(1)=0  ; MUDL(I+1) = ADRESSE DU I-EME COEFFICIENT DIAGONA
C A      : MATRICE A A TRANSFORMER EN A1= TP*A*P ( COMPLEXE)
C B      : SECONDS MEMBRES B(NDSM,NTDL) A TRANSFORMER EN B1=TP*B
C          CE TABLEAU EST PROGRAMME AVEC UNE SEULE DIMENSION (COMPLEXE)
C
C PARAMETRES DE SORTIE:
C ---------------------
C A1     :  = A* P
C A2     :  = TP*A1
C B1     :  = TP* B
C NMA    :  NBRE DE MOTS DES TABLEAUX AUXILIAIRES
C
C  ATTENTION: A1,A2,B1 DOIVENT ETRE INITIALISES AVANT CLBRL3 RESPECTIVEM
C  ----------  A  A  ET B .
C             LA FONCTION  LRNDL1 A DU ETRE EXECUTEE AUPARAVANT.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : TECHSONIC    1994     TEL : 93 74 94 71 
C D'APRES     : CLBRLD (A.PERONNET LAN 189 ET IRIA PARIS OCTOBRE 1977)
C ......................................................................
      COMPLEX  V,BCL6,A,A1,A2,B,B1
      DIMENSION MBCL2(*),MBCL5(*),BCL6(*),MUDL(*),A(*),A1(*),A2(*),B(*),
     +B1(*),M(*)
C
      LL=1
      LL1=1
      NMA=0
              DO 1 II=1,NCLRL
              IF ( NOPFI .EQ. 0 ) GOTO 8
              READ(NFBDCL) LE,L,(MBCL5(I),I=1,L),
     +                                    L, (M(IABCL6-1+I),I=1,L)
              LL1 = 1
    8         N=MBCL5(LL)
              V=BCL6(LL1)
              LL1=LL1+1
C
C             ADRESSAGES DES TABLEAUX AUXILIAIRES  : NOE  :NDL
C
              IANOEU=0
              CALL ADRESS(1,':NOE',IANOEU,N,M)
              IANDLE=0
              CALL ADRESS (1,':NDL',IANDLE,N,M)
              NMA=MAX0(NMA,2*N)
C
C             INITIALISATION DE CES TABLEAUX . PROTECTION MBCL5,BCL6
C
                   DO 2 J=1,N
                   JJ=LL+2*J
                   K=MBCL5(JJ-1)
                   M(IANOEU-1+J)= K
                   M(IANDLE-1+J)=NDL(K)+MBCL5(JJ)
    2              CONTINUE
C
C             CALCUL DE A1= A*P ,A2=TP*A  :A2=TP*A*P
C
              IF(NIVO.EQ.1) GOTO 6
              IF(NCODST .EQ.-1) GOTO 7
              CALL TPAP1C(N,MBCL5(LL),M(IANOEU),M(IANDLE),BCL6(LL1),NTDL
     +        ,LBDPDL,MUDL,A)
              GOTO 6
    7         CALL TPAP3C(N,MBCL5(LL),M(IANOEU),M(IANDLE),BCL6(LL1),NTDL
     +        ,LBDPDL,0,MUDL,A,A1,A2)
C
C             CALCUL DE B1= TP* B
C
    6         IF(NIVO.EQ.0 .OR. NIVO.EQ. 4) GOTO 5
              CALL TPBC(N,MBCL5(LL),M(IANOEU),M(IANDLE),BCL6(LL1),NTDL
     +        ,NDSM,B,B1)
C
C             BLOCAGE DU D.L ASSOCIE AU PLUS GRAND COEF DE LA R.L
C             A LA SORTIE DE TPAP3R OU TPB3R C'EST LE 1-ER.
C
    5         JJ=M(IANOEU)
              K1=M(IANDLE)-NDL(JJ)
              K=1
              CALL BLOQ1C(JJ,JJ,K,K1,K1,K,V,NIVO,VTG,IMPRE,NTDL,LBDPDL,
     +        NCODST, MUDL,A2,NDSM,B1,A2,B1)
C
C             MISE A JOUR  POUR LA R.L SUIVANTE
C
              IF(NOPFI.EQ.1) GOTO 3
              LL=LL+2*N+1
              LL1=LL1+N
    3         CALL TUER(':NOE',M)
              CALL TUER (':NDL',M)
    1         CONTINUE
C
      END
