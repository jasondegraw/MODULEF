      SUBROUTINE IMMPLR(M,NFMPLR,NIMPLR,IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DES TABLEAUX DE LA SD MPLR , CROISSANTE AVEC IMPR
C  ---    FICHIER NFMPLR ( OU MC SI 0 ) , NIVEAU NIMPLR
C  ...................................................................
      DIMENSION M(*),NZMPLR(19)
      COMMON/ALMPLR/NEMPLR,NMPL0,IAMPL0,LMPL0,  NMPL1,IAMPL1,LMPL1,
     +                     NMPL2,IAMPL2,LMPL2,  NMPL3,IAMPL3,LMPL3,
     +                     NMPL4,IAMPL4,LMPL4,  NMPL5,IAMPL5,LMPL5
      EQUIVALENCE (NEMPLR,NZMPLR(1))
  100 FORMAT(/' TABLEAU  M P L 2 '/1X,16('-')/
     +' TYPE DU TABLEAU MPL5                            (NTY) : ',I6/
     +' NOMBRE DE SES INDICES                         (NINDI) : ',I6/
     +' CODE DE SYMETRIE                               (NSYM) : ',I6/
     +' NOMBRE DE NOEUDS DU MAILLAGE                    (NOE) : ',I6/
     +' NOMBRE DE NOEUDS REFERENCES                   (NOEFF) : ',I6/
     +' NOMBRE DE NUMEROS DE REFERENCE                 (NBFR) : ',I6/
     +' EXISTENCE (1) OU NON (0) DU TABLEAU MPL5      (IMPL5) : ',I6/
     +' TAILLE DU TABLEAU MPL5                        (LMPL5) : ',I6/
     +' NOMBRE DE MATRICES DANS CETTE S.D.             (NMAT) : ',I6/
     +' DONNEE DANS MPL4 DU NOMBRE DE D.L. PAR NOEUD   (IMPL) : ',I6/
     +'   < 0 MPL4 POSSEDE UNE TROISIEME COLONNE ( CF BROCHURE 2 )'/
     +'   = 0 MPL4 NE POSSEDE PAS DE TROISIEME COLONNE'/
     +'   > 0 NOMBRE DE D.L. PAR NOEUDS')
  110 FORMAT(/' TABLE  M P L 2 '/1X,14('-')/
     +' TYPE OF TABLE MPL5                              (NTY) : ',I6/
     +' NUMBER OF ITS INDICES                         (NINDI) : ',I6/
     +' SYMMETRY CODE                                  (NSYM) : ',I6/
     +' NUMBER OF NODES IN THE MESH                     (NOE) : ',I6/
     +' NUMBER OF REFERENCED NODES                    (NOEFF) : ',I6/
     +' NUMBER OF REFERENCES                           (NBFR) : ',I6/
     +' TABLE MPL5 EXISTS (1) OR NOT (0)              (IMPL5) : ',I6/
     +' SIZE OF THE TABLE MPL5                        (LMPL5) : ',I6/
     +' NUMBER OF MATRICES IN THIS D.S.                (NMAT) : ',I6/
     +' DATA IN MPL4 OF THE NUMBER OF D.O.F. BY NODE   (IMPL) : ',I6/
     +'   < 0 MPL4 HAS A THIRD COLUMN ( SEE BOOKLET 2 )'/
     +'   = 0 MPL4 HAS NO THIRD COLUMN'/
     +'   > 0 NUMBER OF D.O.F. BY NODES')
  101 FORMAT(/' TABLEAU  M P L 3 '/1X,16('-')/'  LISTE DES NUMEROS DE',
     +      ' REFERENCE TRAITES'//(5('  MPL3(',I4,')=',I6)))
  111 FORMAT(/' TABLE  M P L 3 '/1X,14('-')/'  LIST OF REFERENCE',
     +      ' OF INTEREST'//(5('  MPL3(',I4,')=',I6)))
  102 FORMAT(/' TABLEAU  M P L 4 '/1X,16('-')/2(6X,31('-'))/2(6X,'|',
     +      8X,'|',8X,'|',3X,'NO DE',3X,'|')/2(6X,'| NUMERO |  NOEUD |',
     +      ' REFERENCE |')/2(6X,31('-'))/(2(6X,'| ',I6,' | ',I6,' |',
     +      2X,I6,3X,'|')))
  112 FORMAT(/' TABLE  M P L 4 '/1X,14('-')/2(6X,31('-'))/2(6X,'|',
     +      8X,'|',8X,'|',3X,'NO DE',3X,'|')/2(6X,'| NUMBER |  NODE  |',
     +      ' REFERENCE |')/2(6X,31('-'))/(2(6X,'| ',I6,' | ',I6,' |',
     +      2X,I6,3X,'|')))
  105  FORMAT(2(6X,31('-'))//)
  103 FORMAT(/' TABLEAU  M P L 4 '/1X,16('-')/2(1X,39('-'))/2(1X,'|',
     +      8X,'|',8X,'|',2X,'NO DE',2X,'|',1X,'NBRE DE |')/2(1X,
     +      '| NUMERO | NOEUD  |REFERENCE|   D.L.  |')/2(1X,39('-'))/
     +      (2(1X,'| ',I6,' | ',I6,' |',1X,I6,2X,'|',1X,I6,2X,'|')))
  113 FORMAT(/' TABLE  M P L 4 '/1X,14('-')/2(1X,39('-'))/2(1X,'|',
     +      8X,'|',8X,'|',2X,'NO DE',2X,'|',1X,'NBRE OF |')/2(1X,
     +      '| NUMBER | NODE   |REFERENCE|  D.O.F. |')/2(1X,39('-'))/
     +      (2(1X,'| ',I6,' | ',I6,' |',1X,I6,2X,'|',1X,I6,2X,'|')))
  106 FORMAT(2(1X,39('-'))//)
  104 FORMAT(/' TABLEAU  M P L 5 '/1X,16('-')/)
  114 FORMAT(/' TABLE  M P L 5 '/1X,14('-')/)
C
      IF ( IMPR .EQ. 0 ) RETURN
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
      IMPR1  = IABS(IMPR)
C
      CALL SDREST(M,'MPLR',NFMPLR,NIMPLR,NZMPLR,19,NCMPLR,ICMPLR)
      IF ( NFMPLR.GT.0 .AND. M(IAMPL2+6).EQ.1 ) READ(NFMPLR) LE,
     +                                    (M(IAMPL5+I-1),I=1,LE)
C     ---   TABLEAUX MPL0,MPL1 ET ASSOCIES A LA S.D  ---
      IF ( IMPR1 .GE. 2 ) CALL IMTA01(M,M(IAMPL0),M(IAMPL1),IMPR1)
C     ---   TABLEAU MPL2  ---
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,110) (M(IAMPL2+I-1),I=1,10)
      ELSE
         WRITE (IMPRIM,100) (M(IAMPL2+I-1),I=1,10)
      END IF
      IF ( IMPR1 .LT. 3 ) RETURN
      NBFR = M(IAMPL2+5)
C     ---   TABLEAU MPL3   ---
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,111) (I,M(IAMPL3+I-1),I=1,NBFR)
      ELSE
         WRITE (IMPRIM,101) (I,M(IAMPL3+I-1),I=1,NBFR)
      END IF
C     ---   TABLEAU MPL4   ---
      NOEFF = M(IAMPL2+4)
      NOEF  = NOEFF
      INDIC = M(IAMPL2+9)
      IF ( INDIC .LT. 0 ) GO TO 1
      IF ( ILANG.EQ.1 ) THEN
       WRITE (IMPRIM,112) (I,M(IAMPL4+I-1),M(IAMPL4+NOEFF+I-1),I=1,NOEF)
      ELSE
       WRITE (IMPRIM,102) (I,M(IAMPL4+I-1),M(IAMPL4+NOEFF+I-1),I=1,NOEF)
      END IF
      WRITE (IMPRIM,105)
      GO TO 2
C
    1 CONTINUE
      IA1 = IAMPL4 + NOEFF
      IA2 = IA1 + NOEFF
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,113) (I,M(IAMPL4+I-1),M(IA1+I-1),M(IA2+I-1),
     +                       I=1,NOEF)
      ELSE
         WRITE (IMPRIM,103) (I,M(IAMPL4+I-1),M(IA1+I-1),M(IA2+I-1),
     +                       I=1,NOEF)
      END IF
      WRITE (IMPRIM,106)
    2 CONTINUE
      IF ( IMPR1.LE.4 .OR. M(IAMPL2+6).EQ.0 ) RETURN
C     ---   TABLEAU MPL5   ---
      L = M(IAMPL2+7)
      IF ( M(IAMPL2) .GE. 5 ) L = L/2
      IF ( M(IAMPL2) .EQ. 7 ) L = L/2
      IF ( IMPR1 .LT. 9 ) L = MIN(L,10)
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,114)
      ELSE
         WRITE (IMPRIM,104)
      END IF
      CALL IMPRIA('    ',M(IAMPL2),1,L,M(IAMPL5),M(IAMPL5),M(IAMPL5),
     +            M(IAMPL5))
      END
