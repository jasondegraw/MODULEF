      SUBROUTINE IMATRI(M,NFATRI,NIATRI,IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DES TABLEAUX DE LA SD ATRI , CROISSANTE AVEC IMPR
C  ---    FICHIER NFATRI ( OU MC SI 0 ) , NIVEAU NIATRI
C  RESTRICTION:ON CONSIDERE QUE LA SD ATRI A UN SEUL BLOC
C  ...................................................................
      DIMENSION M(*),NZATRI(16)
      COMMON/ALATRI/NEATRI,NATR0,IAATR0,LATR0,NATR1,IAATR1,LATR1,
     +  NATR2,IAATR2,LATR2,NATR3,IAATR3,LATR3,NATR4,IAATR4,LATR4
      EQUIVALENCE (NEATRI,NZATRI(1))
  100 FORMAT(/' TABLEAU  A T R 2 '/1X,16('-')/
     +        ' TYPE DE LA MATRICE                (NTYT) : ',I6/
     +        ' NOMBRE DE CES INDICES             (NIND) : ',I6/
     +        ' VALEUR MAXIMALE DE L''INDICE         (M1) : ',I6/
     +        ' CODE DE SEGMENTATION              (NCOD) : ',I6/
     +        ' NOMBRE DE SEGMENTS               (NBLOC) : ',I6/
     +        ' NOMBRE MAXI DE COLONNE D''UNE PAGE (NCOL) : ',I6/
     +        ' NOMBRE DE MATRICES              (NBBLOC) : ',I6/
     +        ' CODE DE STOCKAGE                (NCODSA) : ',I6/
     +        ' NOMBRE DE D.L. PAR NOEUDS           (ND) : ',I6/
     +        ' NOMBRE DE NOEUDS                   (NOE) : ',I6/
     +        ' NOMBRE DE DEGRES DE LIBERTES      (NTDL) : ',I6/)
  101 FORMAT(/' TABLE  A T R 2 '/1X,14('-')/
     +        ' TYPE OF THE MATRIX                (NTYT) : ',I6/
     +        ' NUMBER OF ITS INDICES             (NIND) : ',I6/
     +        ' MAX VALUE OF THESE                  (M1) : ',I6/
     +        ' SEGMENTATION CODE                 (NCOD) : ',I6/
     +        ' NUMBER OF BLOCKS                 (NBLOC) : ',I6/
     +        ' MAX NUMBER OF COLUMN OF EACH PAGE (NCOL) : ',I6/
     +        ' NUMBER OF MATRICES              (NBBLOC) : ',I6/
     +        ' STORAGE CODE                    (NCODSA) : ',I6/
     +        ' NUMBER OF D.O.F. BY NODES           (ND) : ',I6/
     +        ' NUMBER OF NODES                    (NOE) : ',I6/
     +        ' NUMBER DE DEGRES OF FREEDOM       (NTDL) : ',I6/)
  110 FORMAT(/' TABLEAU  A T R 3 '/1X,16('-')/4(1X,I7,10X))
  111 FORMAT(/' TABLE  A T R 3 '/1X,14('-')/4(1X,I7,10X))
  120 FORMAT(/' TABLEAU  A T R 4 '/1X,16('-')/)
  121 FORMAT(/' TABLE  A T R 4 '/1X,14('-')/)
  130 FORMAT (/'     MATRICE NUMERO : ',I6/ '     -------------------')
  131 FORMAT (/'     MATRIX NUMBER  : ',I6/ '     -------------------')
  200 FORMAT(' %% ERREUR IMATRI : ACCES DIRECT')
  201 FORMAT(' %% ERROR IMATRI : DIRECT ACCES')
C
      IF ( IMPR .EQ. 0 ) RETURN
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
      IF (NFATRI .LT. 0) THEN
         IF ( ILANG.EQ.1 ) THEN
            WRITE(IMPRIM,201)
         ELSE
            WRITE(IMPRIM,200)
         END IF
         STOP
      ENDIF
      IMPR1=IABS(IMPR)
C
      CALL SDREST(M,'ATRI',NFATRI,NIATRI,NZATRI,16,NCATRI,ICATRI)
C     ---   LES TABLEAUX ATR0,ATR1 ET LES TABLEAUX ASSOCIES   ---
      IF(IMPR1.GE.2) CALL IMTA01(M,M(IAATR0),M(IAATR1),IMPR1)
C     ---   LE TABLEAU ATR2   ---
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,101) (M(IAATR2+I-1),I=1,11)
      ELSE
         WRITE (IMPRIM,100) (M(IAATR2+I-1),I=1,11)
      END IF
      IF ( IMPR1 .LT. 3 ) RETURN
C     ---   LE TABLEAU ATR3   ---
      K1=M(IAATR2+4)+1
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,111) (M(IAATR3+I-1),I=1,K1)
      ELSE
         WRITE (IMPRIM,110) (M(IAATR3+I-1),I=1,K1)
      END IF
      IF ( IMPR1 .LE. 4 ) RETURN
C     ---   LE TABLEAU ATR4   ---
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,121)
      ELSE
         WRITE (IMPRIM,120)
      END IF
      NL = MIN(10,M(IAATR2+5))
      NBBLOC =MIN(3,M(IAATR2+6))
      IF ( IMPR1 .GE. 9 ) THEN
         NL = M(IAATR2+5)
         NBBLOC = M(IAATR2 + 6)
      ENDIF
      IF ( NFATRI .EQ. 0 ) NBBLOC = 1
      DO 10 I = 1,NBBLOC
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,131) I
         ELSE
            WRITE (IMPRIM,130) I
         END IF
         IF(NFATRI .GT. 0) READ (NFATRI) LE,(M(IAATR4+J-1),J=1,LE)
         CALL IMATR1(NL,M(IAATR2),M(IAATR4))
   10 CONTINUE
      END
