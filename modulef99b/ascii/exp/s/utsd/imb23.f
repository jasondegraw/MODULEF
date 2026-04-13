      SUBROUTINE IMB23(B2,B3,IMPR1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DES TABLEAUX B2 ET B3 ( SD B ) , VOIR IMB ET IMBND0
C  ---
C  ...................................................................
      INTEGER B2(*),B3(*)
C
      IMPRIM = IINFO('I')
C      ILANG  = IINFO('LANGUE')     OPTIM
C     ---   TABLEAU B2   ---
      WRITE (IMPRIM,100) (B2(I),I=1,11)
C     ---   TABLEAU B3   ---
      IF(IMPR1 .LT. 3) RETURN
      NBLOC  = B2(6)  + 1
      WRITE (IMPRIM,200)
      CALL IMPRIA('    ',1,1,NBLOC,B3,B3,B3,B3)
C
C 100 FORMAT(/' TABLE  B 2'/1X,10('-')/                                 #GB
C    +' TYPE OF THE TABLE                           (NTYT) : ',I6/      #GB
C    +' NUMBER OF INDICES AND THEIR MAX VALUES    (NIND..) : ',3I6/     #GB
C    +' OPTION (1: PAGES OF SAME SIZE , 0: IF NOT)  (NCOD) : ',I6/      #GB
C    +' NUMBER OF PAGES OF THE TABLE B4            (NBLOC) : ',I6/      #GB
C    +' NUMBER OF NODES                              (NOE) : ',I6/      #GB
C    +' NUMBER OF TABLES B4 IN THIS D.S.          (NBBLOC) : ',I6/      #GB
C    +' CONSTANT NUMBER OF D.O.F. AT EACH NODE OR 0   (ND) : ',I6/      #GB
C    +' NUMBER OF D.O.F. OR LENGHT OF A B4 PAGE     (NTDL) : ',I6/      #GB
C    +' STORAGE OPTION FOR B4                     (NCODSB) : ',I6)      #GB
C 200 FORMAT(/' TABLE  B 3 '/1X,10('-')/                                #GB
C    +'  POINTER ON THE LAST ROW OF EACH PAGE OF B4'//)                 #GB
C
  100 FORMAT(/' TABLEAU  B 2'/1X,12('-')/                               #F
     +' TYPE DU TABLEAU                             (NTYT) : ',I6/      #F
     +' NOMBRE DE SES INDICES ET LEURS MAXI       (NIND..) : ',3I6/     #F
     +' TRAITEMENT (1:PAGES DE MEME TAILLE,0:SINON) (NCOD) : ',I6/      #F
     +' NOMBRE DE PAGES DU TABLEAU B4              (NBLOC) : ',I6/      #F
     +' NOMBRE DE NOEUDS                             (NOE) : ',I6/      #F
     +' NOMBRE DE TABLEAUX B4 DANS CETTE S.D.     (NBBLOC) : ',I6/      #F
     +' NOMBRE CONSTANT DE D.L. PAR NOEUD OU 0        (ND) : ',I6/      #F
     +' NOMBRE DE D.L. OU LONGUEUR D''UNE PAGE DE B4 (NTDL) : ',I6/     #F
     +' CODE DE STOCKAGE DE B                     (NCODSB) : ',I6)      #F
  200 FORMAT(/' TABLEAU  B 3 '/1X,12('-')/                              #F
     +'  POINTEUR SUR LA DERNIERE LIGNE DE CHAQUE PAGE DE B'//)         #F
C
      END
