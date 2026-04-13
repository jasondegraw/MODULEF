      SUBROUTINE CNVSDB(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE COBSDB , COSNOB
C  ---     OU COSMCB
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE    INRIA 1989
C                VERSION MODIFIEE
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      CHARACTER*72 NOMFIC,NOMFIS,NOMFIM,OUINON*4,NOMSD*4
      LOGICAL ITEST,ISORT
      DIMENSION M(*)
C
      WRITE (IMPRIM,100)
C
C  AFFECTATION DU FICHIER DES DONNEES
C  ----------------------------------
      WRITE (IMPRIM,110)
      CALL LIBCAR(NOMFIC)
      NOMFIS = NOMFIC
      NFDATA = 37
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C  APPEL DU MODULE COSDB , COSNOB OU COSMCB = >  S.D. B
C  ----------------------------------------------
C
      NOMSD = 'B   '
      WRITE (IMPRIM,125) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL NIVLIB(M,NOMSD,NIBS,1)
      WRITE (NFDATA,520) NOMFIC,NIBS,NOMSD
C
      WRITE (IMPRIM,130)
      CALL LIBENT(ICONST)
      IF ( ICONST .EQ. 1 ) THEN
C        ------   POUR COSDB   ------
         WRITE (IMPRIM,310)
         CALL LIBENT(NOE)
         CALL LIBENT(ND)
         CALL LIBENT(NVEC)
         WRITE (NFDATA,505) ICONST,NOE,ND,NVEC
         WRITE (IMPRIM,220)
         CALL LIBRSP(VAL)
         WRITE (NFDATA,515) VAL
         IF ( NVEC .EQ. 2 ) THEN
            WRITE (IMPRIM,225)
            CALL LIBRSP(VAL)
            WRITE (NFDATA,515) VAL
         END IF
         WRITE (IMPRIM,140)
         CALL LIBENT(NTYP)
         NPROV = NTYP / 2
         WRITE (NFDATA,535) NPROV
      ELSEIF (ICONST .EQ. 2) THEN
C        ------   POUR COSNOB   ------
         WRITE (IMPRIM,320)
         CALL LIBENT(ND)
         CALL LIBENT(NVEC)
         WRITE (NFDATA,540) ICONST,ND,NVEC
         NOMSD = 'NOPO'
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL NIVLIB(M,NOMSD,NINOPO,1)
         WRITE (NFDATA,520) NOMFIC,NINOPO,NOMSD
         WRITE (IMPRIM,140)
         CALL LIBENT(NTYP)
         NPROV = NTYP / 2
         WRITE (NFDATA,535) NPROV
  161    IFONC = 0
         WRITE (IMPRIM,230)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 161
         IF ( ITEST ) THEN
            IFONC = 1
            WRITE (NFDATA,530) IFONC
         ELSE
            WRITE (NFDATA,530) IFONC
            WRITE (IMPRIM,235) NTYP
         END IF
         IF ( IFONC .NE. 0 ) CALL COSDIN(NFDATA,NTYP,NVEC,ND)
      ELSE
C        ------  POUR COSMCB  ------
         WRITE (IMPRIM,330)
         CALL LIBENT (ND)
         NDLSOM = ND
         IF (ND .EQ. 0) THEN
           WRITE (IMPRIM,340)
           CALL LIBENT (NDLSOM)
         ENDIF
         WRITE (IMPRIM,325)
         CALL LIBENT (NVEC)
         WRITE (NFDATA,545) ICONST,NVEC
         NOMSD = 'MAIL'
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR (NOMFIC)
         CALL NIVLIB (M,NOMSD,NIMAIL,1)
         WRITE (NFDATA,520) NOMFIC,NIMAIL,NOMSD
         NOMSD = 'COOR'
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR (NOMFIC)
         CALL NIVLIB (M,NOMSD,NICOOR,1)
         WRITE (NFDATA,520) NOMFIC,NICOOR,NOMSD
         WRITE (IMPRIM,140)
         CALL LIBENT(NTYP)
  171    IFONC = 0
         WRITE (IMPRIM,230)
         CALL LIBMAJ (OUINON)
         CALL REPONS (OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 171
         IF ( ITEST ) THEN
            IFONC = 1
            WRITE (NFDATA,530) IFONC
         ELSE
            WRITE (NFDATA,530) IFONC
            WRITE (IMPRIM,235) NTYP
         END IF
         IF (IFONC .NE. 0) CALL COSDIN (NFDATA,NTYP,NVEC,NDLSOM)
      END IF
C
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION FOR COSDB ',      #GB
C    +  'COSNOB OR COSMCB',/,79('*'),/)                                 #GB
C 110 FORMAT(' --NAME OF DATA FILE TO CREATE ?')                        #GB
C 120 FORMAT(' -- FILE NAME OF THE INPUT D.S. ',A,' ?')                 #GB
C 125 FORMAT(' -- FILE NAME OF THE OUTPUT D.S. ',A,' ?')                #GB
C 130 FORMAT(' -- THE IMPOSED BOUNDARY CONDITIONS :'/                   #GB
C    +       '    1 ==> ARE CONSTANT'/                                  #GB
C    +       '    2 ==> GIVEN BY FUNCTION  '/                           #GB
C    +       '          WHICH USES DS NOPO '/                           #GB
C    +       '    3 ==> THE NUMBER OF D.O.F. PER NODE IS VARIABLE '/    #GB
C    +       '          AND/OR DS MAIL AND COOR ARE NECESSARY ? ')      #GB
C 310 FORMAT(' -- NUMBER OF NODES                      (NOE)'/          #GB
C    +       '    NUMBER OF DEGREES OF FREEDOM PER NODE (ND)'/          #GB
C    +       '    NUMBER OF VECTORS ( 1 OR 2 )        (NVEC) ? ')       #GB
C 320 FORMAT(' -- NUMBER OF DEGREES OF FREEDOM PER NODE (ND)'/          #GB
C    +       '    NUMBER OF VECTORS ( 1 OR 2 )        (NVEC) ? ')       #GB
C 325 FORMAT(' -- NUMBER OF VECTORS ( 1 OR 2 )        (NVEC) ? ')       #GB
C 330 FORMAT(' -- NUMBER OF DEGREES OF FREEDOM PER NODE (ND) ?'/        #GB
C    +       '    IF IT IS NOT CONSTANT TYPE 0 ')                       #GB
C 340 FORMAT(' -- SUM OVER THE NODES THE NUMBER OF DEGREES OF '/        #GB
C    +       '    FREEDOM (NDLSOM) ? ')                                 #GB
C 220 FORMAT(' -- VALUE ( CONSTANT ) FOR VECTOR 1 ? ')                  #GB
C 225 FORMAT(' -- VALUE ( CONSTANT ) FOR VECTOR 2 ? ')                  #GB
C 140 FORMAT(' -- TYPE OF PRESCRIBED VALUES : 2 (SIMPLE) 5 (DOUBLE',    #GB
C    +       ' PRECISION) ?')                                           #GB
C 235 FORMAT(' ** NTYP = ',I6/                                          #GB
C    +       '    SUPPLY AT EXECUTION VALCLR IF NTYP = 2'/              #GB
C    +       '                        VALCLD IF NTYP = 5')              #GB
C 230 FORMAT(' -- DO YOU USE INTERPRETATION FUNCTIONS (YES-NO) ?')      #GB
C 500 FORMAT(I6,T40,'$ NTBDCL')                                         #GB
C 505 FORMAT(4I6,T40,'$ ICONST  NOE ND NVEC ')                          #GB
C 515 FORMAT(1X,G15.7,T40,'$ VALUE ')                                   #GB
C 520 FORMAT(1X,A,T40,'$ FILE NAME'                                     #GB
C    +       /,I6,T40,'$     AND LEVEL OF THE D.S. ',A)                 #GB
C 530 FORMAT(I6,T40,'$ 1 IF INTERPRETATION FUNCTIONS')                  #GB
C 535 FORMAT(I6,T40,'$ TYPE ( 1==> 2 OR 2 ==> 5 ) ')                    #GB
C 540 FORMAT(3I6,T40,'$ ICONST ND NVEC ')                               #GB
C 545 FORMAT(2I6,T40,'$ ICONST NVEC ')                                  #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE',    #F
     +' COSDB, COSNOB OU COSMCB',/,79('*'),/)                           #F
  110 FORMAT(' -- NOM DU FICHIER DE COMMANDES A CREER ?')               #F
  120 FORMAT(' -- NOM DU FICHIER  DE LA S.D.E. ',A,' ?')                #F
  125 FORMAT(' -- NOM DU FICHIER  DE LA S.D.S. ',A,' ?')                #F
  130 FORMAT(' -- LES VALEURS DE BLOCAGES :'/                           #F
     +       '    1 ==> SONT CONSTANTES '/                              #F
     +       '    2 ==> DONNEES PAR FONCTION '/                         #F
     +       '          EN UTILISANT LA SD NOPO '/                      #F
     +       '    3 ==> LE NOMBRE DE DL PAR NOEUD EST VARIABLE '/       #F
     +       '          ET/OU ON UTILISE LES SD MAIL ET COOR ?')        #F
  310 FORMAT(' -- NOMBRE DE NOEUDS                     (NOE)'/          #F
     +       '    NOMBRE DE DEGRE DE LIBERTE PAR NOEUD (ND)'/           #F
     +       '    NOMBRE DE VECTEURS ( 1 OU 2 )        (NVEC) ? ')      #F
  320 FORMAT(' -- NOMBRE DE DEGRE DE LIBERTE PAR NOEUD (ND)'/           #F
     +       '    NOMBRE DE VECTEURS ( 1 OU 2 )        (NVEC) ? ')      #F
  325 FORMAT(' -- NOMBRE DE VECTEURS ( 1 OU 2 )        (NVEC) ? ')      #F
  330 FORMAT(' -- NOMBRE DE DEGRES DE LIBERTE PAR NOEUD (ND) ?'/        #F
     +       '    S IL N EST PAS CONSTANT TAPEZ 0 ')                    #F
  340 FORMAT(' -- SOMME SUR LES TYPES DE NOEUDS DU NOMBRE DE DEGRE'/    #F
     +       '    DE LIBERTE (NDLSOM) ? ')                              #F
  220 FORMAT(' -- VALEUR ( CONSTANTE ) POUR LE VECTEUR 1 ? ')           #F
  225 FORMAT(' -- VALEUR ( CONSTANTE ) POUR LE VECTEUR 2 ? ')           #F
  140 FORMAT(' -- TYPE DES VALEURS A BLOQUER : 2 (SIMPLE) 5 (DOUBLE',   #F
     +       ' PRECISION) ?')                                           #F
  235 FORMAT(' ** NTYP = ',I6/                                          #F
     +       '    FOURNIR  A L''EXECUTION VALCLR SI NTYP = 2'/          #F
     +       '                           VALCLD SI NTYP = 5')           #F
  230 FORMAT(' -- UTILISEZ-VOUS LES FONCTIONS INTERPRETEES (OUI-NON) ?')#F
  500 FORMAT(I6,T40,'$ NTBDCL')                                         #F
  505 FORMAT(4I6,T40,'$ ICONST  NOE ND NVEC ')                          #F
  515 FORMAT(1X,G15.7,T40,'$ VALEUR ')                                  #F
  520 FORMAT(1X,A,T40,'$ NOM DU FICHIER'                                #F
     +       /,I6,T40,'$     ET NIVEAU DE LA SD ',A)                    #F
  530 FORMAT(I6,T40,'$ 1 SI FONCTIONS INTERPRETEES')                    #F
  535 FORMAT(I6,T40,'$ TYPE ( 1==> 2 OU 2 ==> 5 ) ')                    #F
  540 FORMAT(3I6,T40,'$ ICONST ND NVEC ')                               #F
  545 FORMAT(2I6,T40,'$ ICONST NVEC ')                                  #F
C
      END
