      SUBROUTINE  IMTADE(M,IMPR,NZTAE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : IMPRESSION DES PREMIERS TABLEAUX DE LA S.D. TAE SELON IMPR
C ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA MARS 1980
C               MODIFIE 1990 MARINA VIDRASCU
C ......................................................................
      DIMENSION  M(*),NZTAE(3,0:6)
C
      IMPRIM = IINFO('I')
C      ILANG  = IINFO('LANGUE')     OPTIM
      IF ( IMPR .EQ. 0) RETURN
      IMPR1 = IABS( IMPR )
      IF (IMPR1 .GE. 2) CALL IMTA01(M,M(NZTAE(2,0)),M(NZTAE(2,1)),IMPR1)
      WRITE (IMPRIM,200) (M(NZTAE(2,2)+I-1),I=1,8)
      WRITE (IMPRIM,350) M(NZTAE(2,2)+8),M(NZTAE(2,2)+9)
      IADES = NZTAE(2,2) + 9
      WRITE (IMPRIM,360) (M(IADES+I),I=1,6)
C
      IF( IMPR1 .LT. 3 ) RETURN
      NTYELM = M(NZTAE(2,2)+6)
      LNOET  = M(NZTAE(2,2)+7)
      WRITE (IMPRIM,300) (M(NZTAE(2,3)+I-1),I=1,NTYELM)
      WRITE (IMPRIM,400) (M(NZTAE(2,3)+NTYELM+I-1),I=1,LNOET)
      IF(IMPR1.LE.2) RETURN
C
C   IMPRESSION DE TEAE4
C    -----------------
      IADEB = NZTAE(2,4)-1
      NTACE = M(NZTAE(2,2)+2)
      DO 9 J=1,NTACE
         WRITE (IMPRIM,500) J,(M(IADEB+I),I=1,4)
         IADEB = IADEB+4
    9 CONTINUE
C
C 200 FORMAT(/' TABLE  T A E 2 '/1X,14('-')//                           #GB
C    + ' NUMBER OF ELEMENTS                                (NE) :',I6/  #GB
C    + ' NUMBER OF NODES                                  (NOE) :',I6/  #GB
C    + ' NUMBER OF ARRAYS CORRESPONDING TO EACH ELEMENT (NTACE) :',I6/  #GB
C    + ' MAX NUMBER OF NODES PER ELEMENT               (NNOMAX) :',I6/  #GB
C    + ' CONSTANT NUMBER OF D.O.F. PER NODE ( 0 IF NOT )   (ND) :',I6/  #GB
C    + ' MAXIMUM NUMBER OF D.O.F. PER NODE             (NDLMAX) :',I6/  #GB
C    + ' NUMBER OF TYPES OF ELEMENTS                   (NTYELM) :',I6/  #GB
C    + ' SUM OF THE NUMBER OF NODES OF THESE ELEMENT TYPES ',           #GB
C    + ' (LNOET) :',I6)                                                 #GB
C 350 FORMAT(/' PROBLEM  : 1 THERMAL, 2 ELASTIC, 3 OTHER   ',           #GB
C    +        '    (NPROV) :',I6/                                       #GB
C    + ' REQUESTED OPTION                              (NOPTNT) :',I6/) #GB
C 300 FORMAT(/' TABLE  T A E 3 '/1X,14('-')//                           #GB
C    +       ' NUMBER OF NODES BY TYPE OF ELEMENT        :',10I6/)      #GB
C 400 FORMAT(' NUMBER OF D.O.F. AT EACH NODE             :',10I6/)      #GB
C 360 FORMAT(/' NUMBER OF THE ASSOCIATED ARRAY CONTAINING :'/           #GB
C    + ' THE MASS MATRIX                           :',I6/               #GB
C    + ' THE STIFFNESS MATRIX                      :',I6/               #GB
C    + ' THE FIRST LINEAR COMBINATION              :',I6/               #GB
C    + ' THE LAST ONE                              :',I6/               #GB
C    + ' THE RIGHT HAND SIDE(S)                    :',I6/               #GB
C    + ' THE STRESSES OR THE FLUX                  :',I6/)              #GB
C 500 FORMAT(/' TABLE  T A E 4'/1X,14('-')/                             #GB
C    +' ASSOCIATED ARRAY NUMBER               ------------  :',I6/      #GB
C    +' MAX NUMBER OF WORDS NECESSARY FOR STORAGE  (NMMAST) :',I6/      #GB
C    +' TYPE OF THE ARRAY                           (NTYTA) :',I6/      #GB
C    +' NUMBER OF INDICES                           (NINDI) :',I6/      #GB
C    +' STORAGE OPTION                              (NSTOC) :',I6)      #GB
C
  200 FORMAT(/' TABLEAU  T A E 2 '/1X,16('-')//                         #F
     + ' NOMBRE D''ELEMENTS                                 (NE) :',I6/ #F
     + ' NOMBRE DE NOEUDS                                 (NOE) :',I6/  #F
     + ' NOMBRE DE TABLEAUX ASSOCIES A CHAQUE ELEMENT   (NTACE) :',I6/  #F
     + ' NOMBRE MAXIMUM DE NOEUDS D''UN ELEMENT         (NNOMAX) :',I6/ #F
     + ' NOMBRE CONSTANT DE D.L. PAR NOEUD ( 0 SI NON )    (ND) :',I6/  #F
     + ' NOMBRE MAXIMUM DE D.L. PAR NOEUD              (NDLMAX) :',I6/  #F
     + ' NOMBRE DE TYPE D''ELEMENTS                     (NTYELM) :',I6/ #F
     + ' SOMME DU NOMBRE DE NOEUDS DES TYPES D''ELEMENTS (LNOET) :',I6) #F
  350 FORMAT(/' PROBLEME : 1 THERMIQUE, 2 ELASTIQUE, 3 AUTRE   ',       #F
     +        '(NPROV) :',I6/                                           #F
     + ' LES OPTIONS CHOISIES                          (NOPTNT) :',I6/) #F
  300 FORMAT(/' TABLEAU  T A E 3 '/1X,16('-')//                         #F
     +       ' NOMBRE DE NOEUDS PAR TYPE D''ELEMENT      :',10I6/)      #F
  400 FORMAT(' NOMBRE DE D.L. EN CHAQUE NOEUD           :',10I6/)       #F
  360 FORMAT(/' NUMERO DU TABLEAU ASSOCIE QUI REPRESENTE :'/            #F
     + ' LA MASSE                                 :',I6/                #F
     + ' LA RAIDEUR                               :',I6/                #F
     + ' LA PREMIERE COMBINAISON LINEAIRE         :',I6/                #F
     + ' LA DERNIERE                              :',I6/                #F
     + ' LE(S) SECOND(S) MEMBRE(S)                :',I6/                #F
     + ' LES CONTRAINTES OU LE FLUX               :',I6/)               #F
  500 FORMAT(/' TABLEAU  T A E 4'/1X,16('-')/                           #F
     +' TABLEAU ASSOCIE NUMERO     ------------  : ',I6/                #F
     +' NOMBRE MAX DE MOTS NECESSAIRES AU STOCKAGE (NMMAST) :',I6/      #F
     +' TYPE DU TABLEAU                             (NTYTA) :',I6/      #F
     +' NOMBRE D''INDICES                            (NINDI) :',I6/     #F
     +' CODE DE STOCKAGE                            (NSTOC) :',I6)      #F
C
      END
