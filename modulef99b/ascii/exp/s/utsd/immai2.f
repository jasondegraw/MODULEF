         SUBROUTINE IMMAI2(MAIL2)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DU TABLEAU 2 DE LA SD MAIL
C  ---
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION MAIL2(*),NZMAIL(67)
C
      IMPRIM = IINFO('I')
C     ---     IMPRESSION DE MAI2    ---
C      NCACAR = MAIL2(7)    OPTIM
C      NCOPNP = MAIL2(8)    OPTIM
      WRITE (IMPRIM,1100)
      WRITE (IMPRIM,100) (MAIL2(J),J=1,6),MAIL2(9)
      IF ( MAIL2(7) .EQ. 0 ) THEN
         WRITE (IMPRIM,101)
      ELSE
         WRITE (IMPRIM,201)
      END IF
      IF ( MAIL2(8) .EQ. 1 ) THEN
         WRITE (IMPRIM,102) MAIL2(8)
      ELSE
         WRITE (IMPRIM,202) MAIL2(8)
      END IF
      WRITE (IMPRIM,110) (MAIL2(J),J=10,12)
C
C 100 FORMAT(' SPACE DIMENSION                           (NDIM) : ',I6/ #GB
C    +' NUMBER OF UNKNOWNS OF THE VARIATIONAL FORMULATION (NINCFV) ',   #GB
C    +': ',I6/                                                          #GB
C    +       ' NUMBER OF TYPES OF ELEMENTS             (NTYELM) : ',I6/ #GB
C    +       ' NUMBER OF REFERENCES                       (NNR) : ',I6/ #GB
C    +       ' NUMBER OF TYPES OF NODES                (NTYNOE) : ',I6/ #GB
C    +       ' NUMBER OF TYPES OF POINTS               (NTYPOI) : ',I6/ #GB
C    +       ' NUMBER OF WORDS OF TABLE MAI3            (LMAI3) : ',I6) #GB
C 101 FORMAT(' POINTS ARE ONLY DEFINED BY THEIR COORDINATES')           #GB
C 201 FORMAT(' POINTS ARE DEFINED BY THEIR COORDINATES AND OTHER ',     #GB
C    +       'VALUES ')                                                 #GB
C 102 FORMAT(' NODES AND POINTS ACOINCIDE EVERYWHERE   (NCOPNP) : ',I6) #GB
C 202 FORMAT(' NODES AND POINTS DO NOT COINCIDE        (NCOPNP) : ',I6) #GB
C 110 FORMAT(' MAX NUMBER OF WORDS FOR AN ELEMENT      (NMMAEL) : ',I6/ #GB
C    +       ' NUMBER OF WORDS OF THE TABLE MAIL        (LMAIL) : ',I6/ #GB
C    +       ' STORAGE OPTION                           (NOPFI) : ',I6) #GB
C1100 FORMAT(/' TABLE  M A I 2 '/1X,14('-')/)                           #GB
C
  100 FORMAT(' DIMENSION DE L''ESPACE                     (NDIM) : ',I6/#F
     +' NOMBRE D''INCONNUES DE LA FORMULATION VARIATIONNELLE ',         #F
     +'(NINCFV) : ',I6/                                                 #F
     +       ' NOMBRE DE TYPES D''ELEMENTS              (NTYELM) : ',I6/#F
     +       ' NOMBRE DE NUMEROS DE REFERENCES            (NNR) : ',I6/ #F
     +       ' NOMBRE DE TYPES DE NOEUDS               (NTYNOE) : ',I6/ #F
     +       ' NOMBRE DE TYPES DE POINTS               (NTYPOI) : ',I6/ #F
     +       ' NOMBRE DE MOTS DU TABLEAU MAI3           (LMAI3) : ',I6) #F
  101 FORMAT(' LES POINTS NE SONT DEFINIS QUE PAR LEURS COORDONNEES')   #F
  201 FORMAT(' LES POINTS SONT DEFINIS PAR LEURS COORDONNEES ET '       #F
     +       ,' D''AUTRES VALEURS')                                     #F
  102 FORMAT(' NOEUDS ET POINTS COINCIDENT PARTOUT     (NCOPNP) : ',I6) #F
  202 FORMAT(' NOEUDS ET POINTS NE COINCIDENT PAS PARTOUT (NCO) : ',I6) #F
  110 FORMAT(' NOMBRE MAXIMUM DE MOTS POUR UN ELEMENT  (NMMAEL) : ',I6/ #F
     +       ' NOMBRE DE MOTS DU TABLEAU MAIL           (LMAIL) : ',I6/ #F
     +       ' OPTION DE STOCKAGE                       (NOPFI) : ',I6) #F
 1100 FORMAT(/' TABLEAU  M A I 2 '/1X,16('-')/)                         #F
C
      END
