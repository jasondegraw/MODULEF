      SUBROUTINE CNVCOB(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE COBDC1
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : P-L GEORGE    INRIA 1987
C                 TECHSONIC AOUT 1993
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      CHARACTER*72 NOMFIC,NOMFIS,NOMFIM,OUINON*4,NOMSD*4
      LOGICAL ITEST,ISORT
      DIMENSION NOFR(300),VAL(1000),M(*)
      DOUBLE PRECISION DVAL(1000)
      COMPLEX CVAL(1000)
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
C  APPEL DU MODULE COBDC2  = >  S.D. BDCL
C  ----------------------------------------------
C
C    LES FICHIERS ( NOM ET NIVEAU )
C    ------------------------------
      NOMSD = 'MAIL'
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      NOMFIM = NOMFIC
      NFMAIL = 10
      CALL NIVLIB(M,NOMSD,NIMAIL,1)
      WRITE (NFDATA,520) NOMFIC,NIMAIL,NOMSD
C
      NOMSD = 'BDCL'
      WRITE (IMPRIM,125) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL NIVLIB(M,NOMSD,NIBDCL,1)
      WRITE (NFDATA,520) NOMFIC,NIBDCL,NOMSD
C
C    LES TABLEAUX ASSOCIES
C    ---------------------
   14 WRITE (IMPRIM,310)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 14
      NTBDCL = 0
      IF ( ITEST ) THEN
         WRITE (IMPRIM,320)
         CALL LIBENT(NTBDCL)
      END IF
      WRITE (NFDATA,500) NTBDCL
C
      WRITE (IMPRIM,130)
      CALL LIBENT(ICONST)
      WRITE (IMPRIM,140)
      CALL LIBENT(NTYP)
      IEDES = 0
   15 WRITE (IMPRIM,150)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 15
      IF ( ITEST ) IEDES = 1
      IF ( IEDES .EQ. 0 ) THEN
  156     WRITE(IMPRIM,155)
          CALL LIBMAJ(OUINON)
          CALL REPONS(OUINON,ITEST,ISORT)
          IF ( ISORT ) GO TO 156
          IF ( ITEST ) THEN
             ICONST = -ICONST
             IMIXTE = 1
          ELSE
             IMIXTE = 0
          ENDIF
  151     WRITE (IMPRIM,160)
          CALL LIBENT(NBFR)
          IF ( NBFR .EQ. 0 ) THEN
             ICONST = 0
             WRITE (IMPRIM,250)
          END IF
          WRITE (NFDATA,505) ICONST,NBFR,NTYP
          IF ( NBFR .GT. 0 ) THEN
             WRITE (IMPRIM,180) NBFR
             DO 3 J=1,NBFR
                CALL LECTU2(1,NOFR(3*J-2),NOFR(3*J-1))
                CALL LIBHOL(NOFR(3*J))
    3        CONTINUE
             WRITE (NFDATA,510) (NOFR(I),I=1,3*NBFR)
          END IF
      ELSE
          CALL CNVCL1(M,NOMFIM,NFMAIL,NIMAIL,ICONST,NTYP,VAL,DVAL,
     +                CVAL,NFDATA,NBFR,NOFR,IMIXTE)
      END IF
C
      IECORN = 0
      IF ( NBFR .GT. 0 ) THEN
        IF ( ICONST .EQ. 1 ) THEN
           IF ( IEDES .EQ. 0 ) THEN
              WRITE (IMPRIM,170) NBFR,NTYP
              IF ( NTYP .EQ. 2 ) THEN
                  CALL LECTUT(NTYP,VAL,NBFR)
                  WRITE (NFDATA,515) (VAL(I),I=1,NBFR)
              END IF
              IF ( NTYP .EQ. 5 ) THEN
                  NBFR2 = 2 * NBFR
                  CALL LECTUT(NTYP,DVAL,NBFR2)
                  WRITE (NFDATA,525) (DVAL(I),I=1,NBFR)
              END IF
              IF ( NTYP .EQ. 6 ) THEN
                  NBFR3 = 2 * NBFR
                  CALL LECTUT(NTYP,CVAL,NBFR3)
                  WRITE (NFDATA,516) (CVAL(I),I=1,NBFR)
              END IF
           END IF
           IF (IMIXTE .NE. 0 ) THEN
C
C      RECUPERATION DE LA S.D COOR
C
             NOMSD  = 'COOR'
             WRITE (IMPRIM,120) NOMSD
             CALL LIBCAR(NOMFIC)
             CALL NIVLIB(M,NOMSD,NICOOR,1)
             WRITE (NFDATA,520) NOMFIC,NICOOR,NOMSD
          ENDIF
        ELSE IF ( ICONST .EQ. 2 ) THEN
  161      IFONC = 0
           WRITE (IMPRIM,230)
           CALL LIBMAJ(OUINON)
           CALL REPONS(OUINON,ITEST,ISORT)
           IF ( ISORT ) GO TO 161
           IF ( ITEST ) THEN
              IFONC = 1
              WRITE (NFDATA,530) IFONC
           ELSE
              WRITE (NFDATA,530) IFONC
              WRITE (IMPRIM,220) NTYP
           END IF
           NOMSD  = 'COOR'
           WRITE (IMPRIM,120) NOMSD
           CALL LIBCAR(NOMFIC)
           CALL NIVLIB(M,NOMSD,NICOOR,1)
           WRITE (NFDATA,520) NOMFIC,NICOOR,NOMSD
           IF (IMIXTE .NE. 0 ) THEN
             WRITE(NFDATA,535) IECORN
           ELSE
   16        WRITE (IMPRIM,190)
             CALL LIBMAJ(OUINON)
             CALL REPONS(OUINON,ITEST,ISORT)
             IF ( ISORT ) GO TO 16
             IF ( ITEST ) IECORN = 1
             WRITE (NFDATA,535) IECORN
           ENDIF
           IF ( IFONC .NE. 0 ) CALL COBDIN(NFDATA,NTYP,NBFR,NOFR)
        END IF
   19   CONTINUE
      END IF
C
      IENDL1 = 0
   17 WRITE (IMPRIM,210)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 17
      IF ( .NOT. ITEST ) THEN
          IENDL1 = 1
          NOMSD = 'NDL1'
          WRITE (IMPRIM,125) NOMSD
          CALL LIBCAR(NOMFIC)
          NINDL1 = 1
          WRITE (NFDATA,540) IENDL1
          WRITE (NFDATA,520) NOMFIC,NINDL1,NOMSD
      ELSE
          WRITE (NFDATA,540) IENDL1
      END IF
C
C     RELATION LINEAIRE ?
C     -----------------
   18 WRITE (IMPRIM,240)
      CALL LIBENT(IECLRL)
      IF(IECLRL.NE.0 .AND. IECLRL.NE.2 .AND. IECLRL.NE.-1) GO TO 18
      WRITE (NFDATA,545) IECLRL
      IF ( IECLRL .EQ. 2 )THEN
C         CALL CNVCRL(M,ITA5,TA6,DTA6,NFDATA,NTYP)
         CALL CNVCRL(M,NOMFIM,NFMAIL,NIMAIL,NFDATA,NTYP)
      ELSE IF(IECLRL .EQ. -1 .AND. ICONST.NE. 2) THEN
         NOMSD  = 'COOR'
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL NIVLIB(M,NOMSD,NICOOR,1)
         WRITE (NFDATA,520) NOMFIC,NICOOR,NOMSD
  888    WRITE (IMPRIM,190)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 888
         IF ( ITEST ) IECORN = 1
         WRITE (NFDATA,535) IECORN
      END IF
C
      IF ( NTBDCL .NE. 0 ) CALL LITAB(NTBDCL,NFDATA,'BDCL',NRET)
C
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION OF COBDC1'        #GB
C    +,/,79('*'),/)                                                     #GB
C 110 FORMAT(' -- NAME OF FILE TO CREATE ?')                            #GB
C 120 FORMAT(' -- FILE NAME OF THE INPUT D.S. ',A,' ?')                 #GB
C 125 FORMAT(' -- FILE NAME OF THE OUTPUT D.S. ',A,' ?')                #GB
C 130 FORMAT(' -- THE RESTRICTED VALUES ARE :'/                         #GB
C    +       '    1 ==> CONSTANTS , 2 ==> GIVEN BY FUNCTION ?')         #GB
C 140 FORMAT(' -- TYPE OF PRESCRIBED VALUES : 2 (SIMPLE) 5 (DOUBLE',    #GB
C    +       ' PRECISION) 6 ( COMPLEX SIMPLE PRECISION) ?')             #GB
C 150 FORMAT(' -- WOULD YOU LIKE TO RESTORE THE D.S.E. MAIL TO GUIDE'   #GB
C    +      ,' YOU (YES-NO) ?')                                         #GB
C 155 FORMAT(' -- DO YOU USE MIXED ELEMENTS (YES-NO) ?')                #GB
C 250 FORMAT(' ** WARNING CNVCOB : D.O.F. NOT RESTRICTED ')             #GB
C 160 FORMAT(' -- NUMBER OF BOUNDARY NUMBERS TO CONSIDER ?'/            #GB
C    +       '    COUNTED AS MANY TIMES AS NECESSARY !')                #GB
C 170 FORMAT(' -- ENTER THE ',I6,' PRESCRIBED VALUES OF TYPE ',I6)      #GB
C 180 FORMAT(' -- ENTER THE ',I6,' TRIPLETS NOFR(I,J) ?'/               #GB
C    +       '    NOFR(I,1) = ITH REFERENCE NUMBER'/                    #GB
C    + '    NOFR(I,2) = NUMBER OF THE PRESCRIBED VARIATIONAL UNKNOWNN'  #GB
C    +/'    NOFR(I,3) = MNEMONIC OF THE RESTRICTED D.O.F.')             #GB
C 190 FORMAT(' -- DO YOU USE THE COORDINATES OF THE NON-VERTEX POINTS', #GB
C    +' (YES-NO) ?')                                                    #GB
C 210 FORMAT(' -- THE NUMBER OF D.O.F. PER NODE IS CONSTANT (YES-NO) ?')#GB
C 220 FORMAT(' ** NTYP = ',I6/                                          #GB
C    +       '    ENTER AT EXECUTION VALCLR IF NTYP = 2'/               #GB
C    +       '                       VALCLD IF NTYP = 5')               #GB
C 230 FORMAT(' -- DO YOU USE INTERPRETATION FUNCTIONS (YES-NO) ?')      #GB
C 240 FORMAT(' -- CONDITIONS BY LINEAR RELATIONS :',/,                  #GB
C    +       '    0  NO CONDITIONS ',/,                                 #GB
C    +       '    2  ENTERED MANUALLY ',/,                              #GB
C    +       '   -1  ENTERED BY SUBROUTINE SPCLRL ')                    #GB
C 310 FORMAT(' --THERE ARE ASSOCIATED TABLES (YES-NO) ?')               #GB
C 320 FORMAT(' -- NUMBER OF TABLES ASSOCIATED WITH THE D.S. BDCL ?')    #GB
C 500 FORMAT(I6,T40,'$ NTBDCL')                                         #GB
C 505 FORMAT(3I6,T40,'$ ICONST  NBFR  NTYP')                            #GB
C 510 FORMAT(2I6,2X,A4,T40,'$ REF   VARIATIONAL UNKN.  MNEMO ')         #GB
C 515 FORMAT(1X,G15.7,T40,'$ VALUE ')                                   #GB
C 516 FORMAT(1X,G15.7,2X,G15.7,T40,'$ VALUE ')                          #GB
C 525 FORMAT(1X,D15.7,T40,'$ VALUE ')                                   #GB
C 520 FORMAT(1X,A,T40,'$ FILE NAME'                                     #GB
C    +       /,I6,T40,'$    AND LEVEL OF THE D.S. ',A)                  #GB
C 530 FORMAT(I6,T40,'$ 1 IF INTERPRETATION FUNCTIONS')                  #GB
C 535 FORMAT(I6,T40,'$ 1 IF D.S. COOR OF NODES ')                       #GB
C 540 FORMAT(I6,T40,'$ 1 IF D.S. NDL1')                                 #GB
C 545 FORMAT(I6,T40,'$ 2 IF B.C. IN L.R. MANUALLY ;',                   #GB
C    +      ' -1 IF B.C. IN L.R. BY SUBROUTINE')                        #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE COBDC#F
     +1',/,79('*'),/)                                                   #F
  110 FORMAT(' -- NOM DU FICHIER A CREER ?')                            #F
  120 FORMAT(' -- NOM DU FICHIER  DE LA S.D.E. ',A,' ?')                #F
  125 FORMAT(' -- NOM DU FICHIER  DE LA S.D.S. ',A,' ?')                #F
  130 FORMAT(' -- LES VALEURS DE BLOCAGES SONT :'/                      #F
     +       '    1 ==> CONSTANTES , 2 ==> DONNEES PAR FONCTION ?')     #F
  140 FORMAT(' -- TYPE DES VALEURS A BLOQUER : 2 (SIMPLE) 5 (DOUBLE',   #F
     +       ' PRECISION) 6 (COMPLEXE SIMPLE PRECISION) ?')             #F
  150 FORMAT(' -- VOULEZ-VOUS RESTAURER LA S.D.E. MAIL POUR VOUS GUIDER'#F
     +      ,' (OUI-NON) ?')                                            #F
  155 FORMAT(' -- UTILISEZ VOUS DES ELEMENTS MIXTES (OUI-NON) ?')       #F
  250 FORMAT(' ** WARNING CNVCOB : PAS DE BLOCAGE DE D.L. ')            #F
  160 FORMAT(' -- NOMBRE DE NUMEROS DE FRONTIERES CONSIDERES ?'/        #F
     +       '    COMPTES AUTANT DE FOIS QUE NECESSAIRES !')            #F
  170 FORMAT(' -- DONNER LES ',I6,' VALEURS DE BLOCAGES DE TYPE ',I6)   #F
  180 FORMAT(' -- DONNER LES ',I6,' TRIPLETS NOFR(I,J) ?'/              #F
     +       '    NOFR(I,1) = IEME NUMERO DE REFERENCE'/                #F
     + '    NOFR(I,2) = NUMERO DE L''INCONNUE VARIATIONNELLE A BLOQUER' #F
     +/'    NOFR(I,3) = MNEMONIQUE DU DL A BLOQUER')                    #F
  190 FORMAT(' -- UTILISEZ VOUS LES COORDONNEES DE POINTS NON SOMMETS', #F
     +' (OUI-NON) ?')                                                   #F
  210 FORMAT(' -- LE NOMBRE DE DL PAR NOEUD EST CONSTANT (OUI-NON) ?')  #F
  220 FORMAT(' ** NTYP = ',I6/                                          #F
     +       '    FOURNIR  A L''EXECUTION VALCLR SI NTYP = 2'/          #F
     +       '                           VALCLD SI NTYP = 5')           #F
  230 FORMAT(' -- UTILISEZ-VOUS LES FONCTIONS INTERPRETEES (OUI-NON) ?')#F
  240 FORMAT(' -- CONDITIONS EN RELATION LINEAIRE :',/,                 #F
     +       '    0  PAS DE CONDITIONS ',/,                             #F
     +       '    2  ENTREE A LA MAIN ',/,                              #F
     +       '   -1  ENTREE PAR S.P. SPCLRL ')                          #F
  310 FORMAT(' -- IL Y A DES TABLEAUX A ASSOCIER  (OUI-NON) ?')         #F
  320 FORMAT(' -- NOMBRE DE TABLEAUX A ASSOCIER A LA SD BDCL ?')        #F
  500 FORMAT(I6,T40,'$ NTBDCL')                                         #F
  505 FORMAT(3I6,T40,'$ ICONST  NBFR  NTYP')                            #F
  510 FORMAT(2I6,2X,A4,T40,'$ REF   INC.VARIATIONNELLE  MNEMO ')        #F
  515 FORMAT(1X,G15.7,T40,'$ VALEUR ')                                  #F
  516 FORMAT(1X,G15.7,2X,G15.7,T40,'$ VALEUR ')                         #F
  525 FORMAT(1X,D15.7,T40,'$ VALEUR ')                                  #F
  520 FORMAT(1X,A,T40,'$ NOM DU FICHIER'                                #F
     +       /,I6,T40,'$     ET NIVEAU DE LA SD ',A)                    #F
  530 FORMAT(I6,T40,'$ 1 SI FONCTIONS INTERPRETEES')                    #F
  535 FORMAT(I6,T40,'$ 1 SI SD COOR DES NOEUDS ')                       #F
  540 FORMAT(I6,T40,'$ 1 SI SD NDL1')                                   #F
  545 FORMAT(I6,T40,'$ 2 SI CL EN RL A LA MAIN ; -1 SI CL EN RL PAR SP')#F
C
      END
