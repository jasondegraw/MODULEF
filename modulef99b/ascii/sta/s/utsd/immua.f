      SUBROUTINE IMMUA(M,NFMUA,NIMUA,IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DES TABLEAUX DE LA SD MUA , CROISSANTE AVEC IMPR
C  ---    FICHIER NFMUA ( OU MC SI 0 ) , NIVEAU NIMUA
C  ...................................................................
      DIMENSION M(*),NZMUA(19)
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMUA4,IAMUA4,LMUA4,NMUA5,IAMUA5,LMUA5
      EQUIVALENCE(NEMUA,NZMUA(1))
  100 FORMAT(/' TABLEAU  M U A 2'/1X,16('-')/
     +' TYPE DE MUA5                              (NTYP) : ',I6,2X,2A4/
     +' NOMBRE DE PAGES DE MUA5                  (NBLOC) : ',I6/
     +' NOMBRE DE COLONNES DU PLUS GRAND BLOC     (NCOL) : ',I6/
     +' NOMBRE DE MOTS D''UNE PAGE DE MUA5       (NMMAPB) : ',I6/
     +' NOMBRE DE TABLEAUX MUA5 DANS LA S.D.     (NMATA) : ',I6/
     +' CODE DE STOCKAGE DE MUA5                (NCODST) : ',I6/
     +' ECART MAXIMAL ENTRE 2 NOEUDS PAR ELEMENT  (LBDP) : ',I6/
     +' ECART MAXIMAL ENTRE 2 D.L. PAR ELEMENT  (LBDPDL) : ',I6)
  110 FORMAT(/' TABLE  M U A 2'/1X,14('-')/
     +' TYPE OF TABLE MUA5                        (NTYP) : ',I6,2X,2A4/
     +' NUMBER OF PAGES OF TABLE MUA5            (NBLOC) : ',I6/
     +' NUMBER OF COLUMNS OF THE LARGEST BLOCK    (NCOL) : ',I6/
     +' NUMBER OF WORDS OF A PAGE OF MUA5       (NMMAPB) : ',I6/
     +' NUMBER OF TABLES MUA5 IN THE D.S.        (NMATA) : ',I6/
     +' STORAGE OPTION FOR MUA5                 (NCODST) : ',I6/
     +' MAX DIFFERENCE FROM 2 NODES BY ELEMENT    (LBDP) : ',I6/
     +' MAX DIFFERENCE FROM 2 D.O.F. BY ELEMENT (LBDPDL) : ',I6)
  101 FORMAT(' NOMBRE CONSTANT DE D.L. PAR NOEUDS          (ND) : ',I6)
  111 FORMAT(' CONSTANT NUMBER OF D.O.F. BY NODES          (ND) : ',I6)
  102 FORMAT(' NOMBRE NON CONSTANT DE D.L. PAR NOEUDS      (ND) : ',I6)
  112 FORMAT(' NON CONSTANT NUMBER OF D.O.F. BY NODES      (ND) : ',I6)
  103 FORMAT(' NOMBRE DE NOEUDS                           (NOE) : ',I6/
     +       ' NOMBRE DE D.L. OU ORDRE DE MUA5           (NTDL) : ',I6)
  113 FORMAT(' NUMBER OF NODES                            (NOE) : ',I6/
     +       ' NUMBER OF D.O.F. OR RANK OF MUA5          (NTDL) : ',I6)
  104 FORMAT(' LE TABLEAU MUA5 EXISTE                  (MUA5AR) : ',I6)
  114 FORMAT(' TABLE MUA5 EXISTS                       (MUA5AR) : ',I6)
  105 FORMAT(' LE TABLEAU MUA5 N''EXISTE PAS            (MUA5AR) : ',I6)
  115 FORMAT(' TABLE MUA5 DOES NOT EXIST               (MUA5AR) : ',I6)
  200 FORMAT(/' TABLEAU  M U A 3'/1X,16('-')/'  DESCRIPTION DES BLOCS')
  210 FORMAT(/' TABLE  M U A 3'/1X,14('-')/'  DESCRIPTOR OF BLOCKS')
  300 FORMAT(/' TABLEAU  M U A 4'/1X,16('-')/
     +        '  POINTEUR SUR LES COEFFICIENTS DIAGONAUX')
  310 FORMAT(/' TABLE  M U A 4'/1X,14('-')/
     +        '  POINTER ON DIAGONAL COEFFICIENTS')
  400 FORMAT(/' TABLEAU  M U A 5'/1X,16('-')/
     +        '  COEFFICIENTS DE LA MATRICE')
  410 FORMAT(/' TABLE  M U A 5'/1X,14('-')/
     +        '  COEFFICIENTS OF THE MATRIX')
  500 FORMAT(' PAGE : ',I6,'  LIGNES : ',I6,' A ',I6,' . AJOUTER ',
     +I6,' POUR OBTENIR LE NUMERO REEL DU COEFFICIENT'/)
  510 FORMAT(' PAGE : ',I6,'  ROWS   : ',I6,' TO  ',I6,' . ADD ',
     +I6,' TO COMPUTE THE REAL NUMBER OF THE COEFFICIENT'/)
C
      IMPRIM = IINFO('IMPRIMANTE')
      ILANG  = IINFO('LANGUE')
      IF ( IMPR .EQ. 0 ) RETURN
C
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,
     +            NCMUA,ICMUA)
      IF ( NFMUA .GT. 0  .AND.  M(IAMUA2+11) .GT. 0 )
     +         READ (NFMUA) LE,(M(IAMUA5-1+I),I=1,LE)
      IMPR1 = ABS(IMPR)
C     ---   IMPRESSION DES 2 PREMIERS TABLEAUX   ---
      IF ( IMPR1 .GE. 2 ) CALL IMTA01(M,M(IAMUA0),M(IAMUA1),IMPR1)
C     ---   TABLEAU MUA2   ---
      CALL TYPMOT(M(IAMUA2),NBREMO)
      CALL TYPCLA(M(IAMUA2),NM1,NM2)
      ND = M( IAMUA2 + 8 )
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,110) M(IAMUA2),NM1,NM2,(M(IAMUA2+I),I=1,7)
         IF ( ND .EQ. 0 ) WRITE (IMPRIM,112) ND
         IF ( ND .NE. 0 ) WRITE (IMPRIM,111) ND
      ELSE
         WRITE (IMPRIM,100) M(IAMUA2),NM1,NM2,(M(IAMUA2+I),I=1,7)
         IF ( ND .EQ. 0 ) WRITE (IMPRIM,102) ND
         IF ( ND .NE. 0 ) WRITE (IMPRIM,101) ND
      END IF
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,113) (M(IAMUA2+I),I=9,10)
      ELSE
         WRITE (IMPRIM,103) (M(IAMUA2+I),I=9,10)
      END IF
      MUA5AR = M( IAMUA2 + 11 )
      IF ( ILANG.EQ.1 ) THEN
         IF ( MUA5AR .EQ. 0 ) WRITE (IMPRIM,115) MUA5AR
         IF ( MUA5AR .NE. 0 ) WRITE (IMPRIM,114) MUA5AR
      ELSE
         IF ( MUA5AR .EQ. 0 ) WRITE (IMPRIM,105) MUA5AR
         IF ( MUA5AR .NE. 0 ) WRITE (IMPRIM,104) MUA5AR
      END IF
      IF ( IMPR1 .LT. 4 ) RETURN
C     ---   TABLEAU MUA3   ---
      LE = M(IAMUA2+1) + 1
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,210)
      ELSE
         WRITE (IMPRIM,200)
      END IF
      CALL IMPRIA('    ',1,1,LE,M(IAMUA3),M(IAMUA3),M(IAMUA3),M(IAMUA3))
C     ---   TABLEAU MUA4   ---
      IF ( IMPR1 .LT. 5 ) RETURN
      NCODST = M(IAMUA2+5)
      LE = M(IAMUA2+10) + 1
      IF(NCODST.EQ.0) LE = 2
      IF ( IMPR1 .LE. 7 ) LE  = MIN(LE,10)
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,310)
      ELSE
         WRITE (IMPRIM,300)
      END IF
      CALL IMPRIA('    ',1,1,LE,M(IAMUA4),M(IAMUA4),M(IAMUA4),M(IAMUA4))
C     ---   TABLEAU MUA5   ---
      IF ( IMPR1 .LE. 5  .OR.  M(IAMUA2+11) .EQ. 0 ) RETURN
      LE = LE - 1
      IF ( NCODST .EQ. 0 ) LE = M(IAMUA2+2)
      IF ( IMPR1 .LE. 7 ) LE  = MIN(LE,10)
      ND   = M(IAMUA2+8)
      NOE1 = M(IAMUA2+9) + 1
      I    = 0
      IF(ND .GT. 0 ) NTDL = LRNDL1(NOE1,M,ND,NOE1,I)
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,410)
      ELSE
         WRITE (IMPRIM,400)
      END IF
      IF ( NFMUA ) 4,5,5
C     ---    MUA5 EST EN M.C   ---
    5 CONTINUE
      CALL ECRIA1(1,LE,M(IAMUA2),M(IAMUA4),M(IAMUA5))
      RETURN
C     ---   MUA5 EST SUR M.S A ACCES DIRECT   ---
    4 CONTINUE
      LPAGE = M(IAMUA2+3)
      NPAGE = M(IAMUA2+1)
      IF ( IMPR1 .LE. 8 ) NPAGE = MIN(3,NPAGE)
      IF ( IMPR1 .LE. 6 ) NPAGE = MIN(1,NPAGE)
      DO 8 I=1,NPAGE
         L2 = M(IAMUA3-1+I)
         L1 = M(IAMUA4+L2)
         L3 = M(IAMUA3+I)
         L  = M(IAMUA4+L3)-L1
         L2 = L2+1
         CALL ESTASF(M,IAMUA5,L*NBREMO,1,NFMUA,LPAGE,NEMUA)
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,510) I,L2,L3,L1
         ELSE
            WRITE (IMPRIM,500) I,L2,L3,L1
         END IF
         IF ( IMPR1 .LE. 7 ) L = MIN(L,50)
         CALL IMPRIA('    ',M(IAMUA2),1,L,M(IAMUA5),M(IAMUA5),
     +                M(IAMUA5),M(IAMUA5))
    8 CONTINUE
      END



