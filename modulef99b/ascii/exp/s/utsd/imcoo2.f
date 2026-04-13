       SUBROUTINE IMCOO2(COO2)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DU TABLEAU 2 DE LA SD COOR
C  ---
C  ...................................................................
      INTEGER COO2(*)
  100 FORMAT(/' TABLEAU C O O 2 '/1X,15('-'),/,
     +  ' TYPE DU TABLEAU COO4                 (NTYT) :',I6/
     +  ' NOMBRE DE SES INDICES               (NINDI) :',I6/
     +  ' DIMENSION DU DOMAINE                 (NDIM) :',I6/
     +  ' VALEUR MAXIMALE DU DEUXIEME INDICE     (M2) :',I6/
     +  ' CODE DE LA SEGMENTATION             (NCODS) :',I6/
     +  ' NOMBRE DE BLOCS                     (NBLOC) :',I6/
     +  ' TYPE DES AXES DES COORDONNEES      (NTACOO) :',I6)
  101 FORMAT(/' TABLE C O O 2 '/1X,13('-'),/,
     +  ' TYPE OF THE TABLE COO4               (NTYT) :',I6/
     +  ' NUMBER OF ITS INDEX                 (NINDI) :',I6/
     +  ' SPACE DIMENSION                      (NDIM) :',I6/
     +  ' MAX VALUE OF THE SECOND INDEX          (M2) :',I6/
     +  ' SEGMENTATION CODE                   (NCODS) :',I6/
     +  ' NUMBER OF BLOCS                     (NBLOC) :',I6/
     +  ' TYPE OF THE COORDINATE AXIS        (NTACOO) :',I6)
C
      IMPRIM = IINFO('I')
      ILANG = IINFO('LANGUE')
C     ---  LE TABLEAU COO2   ---
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,101) (COO2(I),I=1,7)
      ELSE
         WRITE (IMPRIM,100) (COO2(I),I=1,7)
      END IF
      END
