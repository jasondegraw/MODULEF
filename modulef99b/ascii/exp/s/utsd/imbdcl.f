      SUBROUTINE IMBDCL (M,NFBDCL,NIBDCL,IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DES TABLEAUX DE LA SD BDCL , CROISSANTE AVEC IMPR
C  ---    FICHIER NFBDCL ( OU MC SI 0 ) , NIVEAU NIBDCL
C  ...................................................................
C  REMARQUE :    SI L OPTION DE STOCKAGE NOPFI=1
C     IL FAUT QUE SDLECT OU SDRECH AIT ETE ACTIVE AUPARAVANT
C  .....................................................................
      DIMENSION M(*),NZBDCL(22)
      COMMON/ALBDCL/NEBDCL,NBDC0,IABDC0,LBDC0,NBDC1,IABDC1,LBDC1,
     +                     NBDC2,IABDC2,LBDC2,NBDC3,IABDC3,LBDC3,
     +                     NBDC4,IABDC4,LBDC4,NBDC5,IABDC5,LBDC5,
     +                     NBDC6,IABDC6,LBDC6
      EQUIVALENCE (NEBDCL,NZBDCL(1))
C
      IF ( IMPR .EQ. 0 ) RETURN
      IMPRIM = IINFO('I')
      IMPR1 = IABS(IMPR)
C
      CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,NCBDCL,ICBDCL)
C     ---   TABLEAUX BDCL0,BDCL1 ET TABLEAUX ASSOCIES A LA SD   ---
      IF(IMPR1.GE.2) CALL IMTA01(M,M(IABDC0),M(IABDC1),IMPR1)
C     ---   TABLEAU BDCL2   ---
      WRITE (IMPRIM,100) (M(IABDC2-1+I),I=1,8)
C     ---   AUTRES TABLEAUX   ---
      IF(IMPR1.GE.5) CALL IM1BDC(M,M,M,NFBDCL,IMPR1)
C
C 100 FORMAT(/' TABLE  B D C 2 '/1X,14('-')/                            #GB
C    +       ' TYPE OF CONSTRAINED VALUES                (NTYB) : ',I6/ #GB
C    +       ' NUMBER OF CARDS DESCRIBING CONSTRAINTS   (NCART) : ',I6/ #GB
C    +' NUMBER OF LINEAR RELATIONS BETWEEN CONSTRAINTS  (NCLRL) : ',I6/ #GB
C    +       ' STORAGE OPTION                          (NOPTFI) : ',I6/ #GB
C    +       ' NUMBER OF WORDS OF TABLE BDC3           (NMMAT3) : ',I6/ #GB
C    +       ' NUMBER OF WORDS OF TABLE BDC4           (NMMAT4) : ',I6/ #GB
C    +       ' NUMBER OF WORDS OF TABLE BDC5           (NMMAT5) : ',I6/ #GB
C    +       ' NUMBER OF WORDS OF TABLE BDC6           (NMMAT6) : ',I6) #GB
C
  100 FORMAT(/' TABLEAU  B D C 2 '/1X,16('-')/                          #F
     +       ' TYPE DES VALEURS DE BLOCAGE               (NTYB) : ',I6/ #F
     +       ' NOMBRE DE CARTES DECRIVANT LES BLOCAGES  (NCART) : ',I6/ #F
     +       ' NOMBRE DE RELATIONS LINEAIRES DE BLOCAGE (NCLRL) : ',I6/ #F
     +       ' NUMERO D''OPTION DE STOCKAGE             (NOPTFI) : ',I6/#F
     +       ' NOMBRE DE MOTS DU TABLEAU BDC3          (NMMAT3) : ',I6/ #F
     +       ' NOMBRE DE MOTS DU TABLEAU BDC4          (NMMAT4) : ',I6/ #F
     +       ' NOMBRE DE MOTS DU TABLEAU BDC5          (NMMAT5) : ',I6/ #F
     +       ' NOMBRE DE MOTS DU TABLEAU BDC6          (NMMAT6) : ',I6) #F
C
      END
