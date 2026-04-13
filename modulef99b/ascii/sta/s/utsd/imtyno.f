      SUBROUTINE IMTYNO(M,NFTYNO,NITYNO,IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DES TABLEAUX DE LA SD TYNO , CROISSANTE AVEC IMPR
C  ---    FICHIER NFTYNO ( OU MC SI 0 ) , NIVEAU NITYNO
C  ...................................................................
      DIMENSION M(*),NZTYNO(25)
      COMMON/ALTYNO/NETYNO,NTYN0,IATYN0,LTYN0,NTYN1,IATYN1,LTYN1,
     +  NTYN2,IATYN2,LTYN2,NTYN3,IATYN3,LTYN3,NTYN4,IATYN4,LTYN4,
     +  NTYN5,IATYN5,LTYN5,NTYN6,IATYN6,LTYN6,NTYN7,IATYN7,LTYN7
      EQUIVALENCE(NETYNO,NZTYNO(1))
  100 FORMAT(/' TABLEAU  T Y N 2 '/1X,16('-')//
     +' NOMBRE DE NOEUDS                          (NOE) :',I6/
     +' NOMBRE DE TYPES DE NOEUDS              (NTYNOE) :',I6/
     +' NOMBRE D''INCONNUES DE LA FORMULATION VARIATIONNELLE ',
     +    '(NINCFV) :',I6/
     +' LONGUEUR DU TABLEAU TYN4                (LTYN4) :',I6/
     +' NOMBRE DE PAGES DU TABLEAU TYN7          (NPAG) :',I6/
     +' LONGUEUR MAXIMUM D''UNE PAGE              (LMAX) :',I6/
     +' NOMBRE D''ELEMENTS                          (NE) :',I6/
     +' NOMBRE CONSTANT DE D.L. PAR NOEUD ,0 SINON (ND) :',I6/
     +' NOMBRE MAXIMUM DE D.L. PAR NOEUD       (NDLMAX) :',I6)
  200 FORMAT(/' TABLE  T Y N 2 '/1X,14('-')//
     +' NUMBER OF NODES                          (NOE) :',I6/
     +' NUMBER OF TYPES OF NODES              (NTYNOE) :',I6/
     +' NUMBER OF UNKNOWNS OF THE VARIATIONAL FORMULATION ',
     +    '(NINCFV) :',I6/
     +' LENGHT OF TABLE TYN4                   (LTYN4) :',I6/
     +' NUMBER OF PAGES OF TABLE TYN7           (NPAG) :',I6/
     +' MAX LENGHT OF A PAGE                    (LMAX) :',I6/
     +' NUMBER OF ELEMENTS                        (NE) :',I6/
     +' CONSTANT NUMBER OF D.O.F. BY NODES OR 0   (ND) :',I6/
     +' MAX NUMBER OF D.O.F. BY NODE          (NDLMAX) :',I6)
  101 FORMAT(/' TABLEAU  T Y N 3 '/1X,16('-')//2X,
     +      'SIGNIFICATION PHYSIQUE DES INCONNUES VARIATIONNELLES'//
     +      (' INCONNUE NUMERO :',I6,10X,4A4))
  201 FORMAT(/' TABLE  T Y N 3 '/1X,14('-')//2X,
     +      'PHYSICAL MEANING OF VARIATIONAL UNKNOWNS'//
     +      (' UNKNOWN NUMBER :',I6,10X,4A4))
  102 FORMAT(/' TABLEAU  T Y N 4 '/1X,16('-')//2X,
     +      'DESCRIPTION DES TYPES DE NOEUDS'//)
  202 FORMAT(/' TABLE  T Y N 4 '/1X,14('-')//2X,
     +      'DESCRIPTOR OF TYPES OF NODES'//)
  103 FORMAT(' TYPE DE NOEUD NUMERO : ',I6)
  203 FORMAT(' TYPE OF NODE NUMBER  : ',I6)
  110 FORMAT('    INCONNUE VARIATIONNELLE NUMERO :',I6/
     +       '    NOMBRE DE D.L. ASSOCIES :',I6/
     +      (10X,3(' D.L. NUMERO :',I3,5X,A4)))
  210 FORMAT('    VARIATIONAL UNKNOWN NUMBER :',I6/
     +       '    NUMBER OF ASSOCIATED D.O.F. :',I6/
     +      (10X,3(' D.O.F. NUMBER :',I3,5X,A4)))
  105 FORMAT(/' TABLEAU  T Y N 6 '/1X,16('-')//2X,'POINTEUR SUR LA ',
     +       'DERNIERE LIGNE DE CHAQUE PAGE DE TYN7'/)
  205 FORMAT(/' TABLE  T Y N 6 '/1X,14('-')//2X,'POINTER ON THE ',
     +       'LAST ROW OF EACH PAGE OF TYN7'/)
  106 FORMAT(/' TABLEAU  T Y N 7 '/1X,16('-')//2X,'TYPE DES NOEUDS')
  206 FORMAT(/' TABLE  T Y N 7 '/1X,14('-')//2X,'TYPE OF NODES')
  107 FORMAT(4(5X,23('-'))/4(5X,'|',10X,'|',10X,'|')/4(5X,
     +       '|  NOEUD   |   TYPE   |')/4(5X,'|',10X,'|',10X,'|')/
     +       4(5X,23('-'))/(4(5X,'|',2X,I6,2X,'|',2X,I6,2X,'|')))
  207 FORMAT(4(5X,23('-'))/4(5X,'|',10X,'|',10X,'|')/4(5X,
     +       '|  NODE    |   TYPE   |')/4(5X,'|',10X,'|',10X,'|')/
     +       4(5X,23('-'))/(4(5X,'|',2X,I6,2X,'|',2X,I6,2X,'|')))
  108 FORMAT(4(5X,23('-')))
C
      IF ( IMPR .EQ. 0 ) RETURN
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
      IMPR1  = IABS(IMPR)
C
      CALL SDREST(M,'TYNO',NFTYNO,NITYNO,NZTYNO,25,NCTYNO,ICTYNO)
      IF ( NFTYNO.GT.0) READ(NFTYNO) LE,(M(IATYN7+I-1),I=1,LE)
C     ---   TABLEAUX TYN0,TYN1 ET ASSOCIES A LA SD   ---
      IF ( IMPR1.GE.2) CALL IMTA01(M,M(IATYN0),M(IATYN1),IMPR1)
C     ---   TABLEAU TYN2   ---
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,200) (M(IATYN2+I-1),I=1,9)
      ELSE
         WRITE (IMPRIM,100) (M(IATYN2+I-1),I=1,9)
      END IF
      IF ( IMPR1 .LT. 3 ) RETURN
      NINCFV = M(IATYN2+2)
C     ---   TABLEAU TYN3   ---
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,201) (I,(M(IATYN3+4*(I-1)+J-1),J=1,4),I=1,NINCFV)
      ELSE
         WRITE (IMPRIM,101) (I,(M(IATYN3+4*(I-1)+J-1),J=1,4),I=1,NINCFV)
      END IF
C     ---   TABLEAUX TYN4,TYN5   ---
      NTYNOE = M(IATYN2+1)
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,202)
      ELSE
         WRITE (IMPRIM,102)
      END IF
      DO 1 I=1,NTYNOE
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,203) I
         ELSE
            WRITE (IMPRIM,103) I
         END IF
         ND1 = M(IATYN5+I-1)
         ND2 = M(IATYN5+I)
         IT = ND1
    2    IT = IT + 1
C        NO DE L INCONNUE VARIATIONNELLE
         INC = M(IATYN4+IT-1)
         IT = IT + 1
C        NBRE DE DL DE L INCONNUE VARIATIONNELLE
         NDE = M(IATYN4+IT-1)
         IAD = IATYN4 + IT - 1
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,210) INC,NDE,(J,M(IAD+J),J=1,NDE)
         ELSE
            WRITE (IMPRIM,110) INC,NDE,(J,M(IAD+J),J=1,NDE)
         END IF
         IT = IT + NDE
         IF ( IT .NE. ND2 ) GO TO 2
    1 CONTINUE
      NSEG = M(IATYN2+4) + 1
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,205)
      ELSE
         WRITE (IMPRIM,105)
      END IF
      CALL IMPRIA('    ',1,1,NSEG,M(IATYN6),M(IATYN6),M(IATYN6),
     +            M(IATYN6))
      IF ( IMPR1 .LT. 5 ) RETURN
C
C ON CONSIDERE QUE LE TABLEAU TYN7 A UNE SEULE PAGE
C
      NOE = M(IATYN2)
      IF ( IMPR1 .LT. 10 ) NOE = MIN(NOE,10)
C     ---   TABLEAU TYN7   ---
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,206)
         WRITE (IMPRIM,207) (I,M(IATYN7+I-1),I=1,NOE)
      ELSE
         WRITE (IMPRIM,106)
         WRITE (IMPRIM,107) (I,M(IATYN7+I-1),I=1,NOE)
      END IF
      WRITE (IMPRIM,108)
      END
