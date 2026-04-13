      SUBROUTINE LINOP1 (M)
C
C***********************************************************************
C     BUT : EXPLOITATION DU TABLEAU NOP5 D'UNE S.D. NOPO POUR UN
C           MAILLAGE BI-DIMENSIONNEL. CONSTITUTION DES FICHIERS INTER-
C           MEDIAIRES 'TAB0MN.DAT' (M = ORDRE DU TABLEAU, N = NIVGRI).
C
C     CONTENU DES FICHIERS :
C     ----------------------
C      FICHIER TAB01N.DAT :
C        * NREF  (      NOE) : IDENTIFICATEUR '*X1N', NUMEROS DE
C                              REFERENCE DES NOEUDS DU MAILLAGE,
C      FICHIER TAB02N.DAT :
C        * NOP   (  MNNO,NE) : IDENTIFICATEUR '*X2N', CONNEXIONS DES
C                              NE ELEMENTS DU MAILLAGE OU, POUR
C                              L'ELEMENT K :
C          NOP(    1:NCGE,K) : NUMEROS DE NOEUDS DES NCGE SOMMETS DE
C                              CET ELEMENT,
C          NOP(NCGE+1:NNO,K) : NUMEROS DES NOEUD SUR LES ARETES,
C                                  PUIS INTERNES EVENTUELLEMENT,
C      FICHIER TAB03N.DAT :
C        * COOR  (    2,NOE) : IDENTIFICATEUR '*X3N', TABLEAU DOUBLE
C                              PRECISION DES COORDONNEES DES NOEUDS
C                              DU MAILLAGE,
C      FICHIER TAB04N.DAT :
C        * NELR  (MNMAE,NEF) : IDENTIFICATEUR '*X4N', TABLEAU DES
C                              REFERENCES DES ARETES ET DES SOMMETS
C                              DES ELEMENTS DU MAILLAGE.
C                              POUR L'ELEMENT K :
C          NELR(   1,K) : NUMERO DE L'ELEMENT,
C          NELR(   2,K) : NUMEROS DE REFERENCE DES ARETES PUIS DES
C          ...            SOMMETS DE L'ELEMENT (INING=2) OU BIEN DES
C          NELR(NMAE,K) : SOMMETS SEULS (INING=3),
C                              QUI N'EXISTE QUE SI NEF > 0,
C      FICHIER TAB05N.DAT :
C        * NPARAM (    3,NE) : IDENTIFICATEUR '*X5N', PARAMETRES
C                              COMPLEMENTAIRES POUR LES ELEMENTS.
C                              POUR L'ELEMENT K :
C          NPARAM(1,K) : NMAE,
C          NPARAM(2,K) : NNO,
C          NPARAM(3,K) : INING,
C                              SELON LA NOTATION ADOPTEE POUR LA
C                              DESCRIPTION DES S.D. NOPO,
C      FICHIER TAB06N.DAT :
C        * IMAT   (      NE) : IDENTIFICATEUR '*X6N', TABLEAU DES
C                              NUMEROS DE MATERIAUX DES ELEMENTS,
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AOUT 1990                    :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR4
      INTEGER         M(*)
      COMMON /ALNOPO/ NENOPO, NNOP0,IANOP0,LNOP0, NNOP1,IANOP1,LNOP1,
     .                        NNOP2,IANOP2,LNOP2, NNOP3,IANOP3,LNOP3,
     .                        NNOP4,IANOP4,LNOP4, NNOP5,IANOP5,LNOP5
      COMMON /CTFPAR/ NTDL,NOE,NE,CTFPA1(6),NEF,CTFPA2(5)
      COMMON /CTFINT/ IBID1,NMAT,CTFIN1(9)
C
C - - COORDONNEES EN DOUBLE PRECISION
C
* - - COOR :
      LX3     = 2*NTDL
      CALL READRE (5,'*X30',IACOOR,LX3,M,NSS)
      CALL RECOOR (M(IANOP2+22),M(IANOP4),M(IANOP4),M(IACOOR))
C
C - - DETERMINATION DES NNO, NMAE, NPO MAXIMUMS
C
C      NCOPNP = M(IANOP2+ 3)
      CALL READRE (1,'**TT',IATR,NOE,M,NSS)
      CALL EXPLMG (M,M(IATR),MNNO,MNMAE,MNPO)
      CALL TUER   ('**TT',M)
C
C - - ADRESSAGE ET REMPLISSAGE DES AUTRES TABLEAUX
C
* - - NREF :
      LX1     = NOE
      CALL READRE (1,'*X10',IANREF,LX1,M,NSS)
* - - NOP  :
      LX2     = MNNO*NE
      CALL READRE (1,'*X20',IANOP ,LX2,M,NSS)
* - - NELR :
      LX4     = MNMAE*NEF
      CALL READRE (1,'*X40',IANELR,LX4,M,NSS)
* - - NPARAM :
      LX5     = 3*NE
      CALL READRE (1,'*X50',IANPAR,LX5,M,NSS)
* - - IMAT :
      LX6     = NE
      CALL READRE (1,'*X60',IAIMAT,LX6,M,NSS)
C
      CALL NOREFE (M,MNNO,MNMAE,M(IAIMAT),M(IANREF),M(IANOP ),
     .                          M(IANELR),M(IANPAR))
C
C - - CONSTITUTION DES FICHIERS 'TAB0MN.DAT'
C
      CALL CONTXN (M)
      CALL SUPTXN (M)
C
      END
