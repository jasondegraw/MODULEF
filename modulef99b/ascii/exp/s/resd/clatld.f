      SUBROUTINE CLATLD(M,MBCL5,BCL6,IABCL6,NCLRL,NFBDCL,NOPFI,NDSM,NOE,
     +                  NTDL,IMPRE,NIVO,VTG,A,B,B1,NMA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    SP CLATLD
C                    ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :  PRISE EN COMPTE DES C.L EN R.L SUR UNE MATRICE
C -----  SYMETRIQUE ISSUE DE LA S.D. ATRI
C
C PARAMETRES D'ENTREE
C --------------------
C M      : SUPER TABLEAU DE TRAVAIL
C MBCL5  : CONTIENT LES NOEUDS ET DL DE LA R.L
C BCL6   : COEFFICIENTS DES D.L DE LA R.L
C IABCL6 : ADRESSE DU 7 IEME TABLEAU DE LA SD BDCL
C NCLRL  : NOMBRE DE C.L EN R.L
C NFBDCL : NO DU FICHIER SUPPORT DE LA SD BDCL
C NOPFI  : OPTION DE LECTURE SUR FICHIER DE LA SD BDCL
C NDSM   : NOMBRE DE SECONDS MEMBRES
C NOE    : NOMBRE DE NOEUDS
C NTDL   : NOMBRE DE D.L
C IMPRE  : PARAMETRE D'IMPRESSION
C NIV0   : CF MODULE CLATRI
C VTG    : VALEUR TRES GRANDE SERVANT AU BLOCAGE
C A      : 4 EME TABLEAU DE LA SD ATRI
C B      : LE SECOND MEMBRE
C
C PARAMETRES DE SORTIE
C --------------------
C B1     : B1=T(P).B
C NMA    : NOMBRE DE MOTS DES TABLEAUX AUXILLIAIRES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : FORGES LABO ANALYSE NUMERIQUE PARIS OCTOBRE 1979
C ......................................................................
      DOUBLE PRECISION V,BCL6,A,B,B1
      DIMENSION M(*),MBCL5(*),BCL6(*),A(*),B(*),B1(*)
      LL=1
      LL1=1
      NMA=0
         DO 1 II=1,NCLRL
         IF(NOPFI.NE.1) GOTO 10
         READ(NFBDCL) LE,L,(MBCL5(I),I=1,L),
     +                L,(M(IABCL6-1+I),I=1,L)
         LL1=1
   10    N=MBCL5(LL)
         V=BCL6(LL1)
         LL1=LL1+1
C
C ADRESSAGE DES TABLEAUX AUXILLIAIRES
C
         IANOEU=0
         CALL ADRESS(1,':NOE',IANOEU,N,M)
         IANDLE=0
         CALL ADRESS(1,':NDL',IANDLE,N,M)
         NMA=MAX0(NMA,2*N)
C
C INITALISATION DE CES TABLEAUX.PROTECTION MBCL5,BCL6
C
                DO 2 J=1,N
                JJ=LL+2*J
                K=MBCL5(JJ-1)
                M(IANOEU-1+J)=K
                M(IANDLE-1+J)=NDL(K)+MBCL5(JJ)
    2           CONTINUE
C
C CALCUL DE A=T(P)*A*P
C
         IF(NIVO.EQ.1) GOTO 7
         CALL TPATRD(N,MBCL5(LL),M(IANOEU),M(IANDLE),BCL6(LL1),NTDL,A)
     +
         IF(NIVO.EQ.0 .OR. NIVO.EQ.4) GOTO 5
    7    CALL TPBD(N,MBCL5(LL),M(IANOEU),M(IANDLE),BCL6(LL1),NTDL,
     +             NDSM,B,B1)
C
C BLOCAGE DU D.L ASSOCIE AU + GRAND COEFFICIENT DE LA R.L
C
    5    JJ=M(IANOEU)
         K1=M(IANDLE)-NDL(JJ)
         K=1
         CALL BLOATD(JJ,JJ,K,K1,K1,K,V,A,B,VTG,NDSM,NIVO,NOE)
     +
C MISE A JOUR POUR LA R.L SUIVANTE
         IF(NOPFI.EQ.1) GOTO 3
         LL=LL+2*N+1
         LL1=LL1+N
    3    CALL TUER(':NOE',M)
         CALL TUER(':NDL',M)
    1    CONTINUE
      END
