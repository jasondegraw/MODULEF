      SUBROUTINE CNVCOL(M,NOMFIC)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE COLIBR
C  ---
C  PARAMETRE D'ENTREE :  M         : SUPER-TABLEAU
C  ------------------
C  PARAMETRE DE SORTIE :  NOMFIC   : NOM DU FICHIER DE DONNEES
C  -------------------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :  P-L GEORGE     INRIA 89
C  ....................................................................
      CHARACTER*68 TEXTE,NOMFIC*72,OUINON*4
      LOGICAL ITEST,ISORT,ICONT,DETAIL
      DIMENSION NB(3),IBUF(18),XBUF(15),M(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/ NTITRE(20),NN2(2),NOMCRE(6),IFIL(5)
C  ....................................................................
      ICONT = .FALSE.
      IBACK = 0
      WRITE (IMPRIM,5000)
      TEXTE = 'POIN'
C
C   NOM
C   ---
      NFDATA = 37
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
      CALL SAVDAT(NFDATA,NOMFIC)
      WRITE(IMPRIM,5002)
      WRITE(NFDATA, 6005) ( NTITRE(J),J=1,17)
C
C    LA S.D.S.
C    --------
   10 WRITE (IMPRIM,5685)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,DETAIL,ISORT)
      IF ( ISORT ) GO TO 10
      IF ( DETAIL ) WRITE (IMPRIM,5595)
      WRITE (IMPRIM,5600)
      CALL LIBENT(IMPRE)
      CALL LIBENT(NINOPO)
      CALL LIBCAR(NOMFIC)
      IBACK = IBACK + 2
      WRITE(NFDATA, 6605) IMPRE,NINOPO,NOMFIC
C
C    GENERALITES
C    -----------
      IF ( DETAIL ) WRITE (IMPRIM,5610)
      WRITE (IMPRIM,4080)
      CALL LIBENT(NPOINT)
      CALL LIBENT(NBARE)
      CALL LIBENT(NBGRO)
      CALL LIBENT(NBFR)
      CALL LIBENT(NDIMS)
      IBACK = IBACK + 1
      WRITE (NFDATA,6610) NPOINT,NBARE,NBGRO,IMPRE,NBFR,NDIMS
C
    1 CONTINUE
C
C    MOT CLEF 'POIN'
C    --------------
      IF ( TEXTE(1:4) .EQ. 'POIN' ) THEN
         IBACK = 0
         NFDATA = - NFDATA
         CALL CNVA3P(M,M,NFDATA,DETAIL,NPOINT,ICONT,IBACK)
         IF ( IBACK .NE. 0 ) GO TO 3006
         TEXTE = 'ARET'
      END IF
C
C    MOT CLEF 'ARET'
C    --------------
      IF ( TEXTE(1:4) .EQ. 'ARET' ) THEN
         IBACK = 0
         IF ( DETAIL ) WRITE (IMPRIM,5615)
         DO 40 I=1,NBARE
            WRITE (IMPRIM,4020) I
            CALL LIBENT(NS1)
            CALL LIBENT(NS2)
            CALL LIBENT(IDEC)
            CALL LIBENT(NP)
            CALL LIBENT(NOREF)
            IBACK = IBACK + 1
            WRITE (NFDATA,6615 ) I,NS1,NS2,IDEC,NP,NOREF
            IF ( IDEC .EQ. 1 ) THEN
               DO 41 J=1,NP
                  IF ( DETAIL .AND. J .EQ. 1 ) WRITE (IMPRIM,5620)
                  WRITE (IMPRIM,4030) J
                  CALL LIBRSP(XX)
                  CALL LIBRSP(YY)
                  CALL LIBRSP(ZZ)
                  IBACK = IBACK + 1
                  WRITE (NFDATA,6620 ) XX,YY,ZZ,I
   41          CONTINUE
            END IF
   40    CONTINUE
    4    WRITE (IMPRIM,5650)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 4
         TEXTE = 'FACE'
         IF ( .NOT. ITEST ) GO TO 1
            TEXTE = 'ARET'
            GO TO 3006
      END IF
C
C    MOT CLE 'FACE'
C    --------------
      IF ( TEXTE(1:4) .EQ. 'FACE' ) THEN
         TEXTE = 'GROS'
         IBACK = 0
         IF ( NBFR .NE. 0 ) THEN
            IF ( DETAIL ) WRITE (IMPRIM,5625)
            DO 50 I=1,NBFR
               WRITE (IMPRIM,4040) I
               CALL LIBENT(NOREF)
               CALL LIBENT(NCGE)
               NBSO = NBSOME(NCGE)
               WRITE (IMPRIM,4050) NBSO
               DO 51 J=1,NBSO
                  CALL LIBENT(IBUF(J))
   51          CONTINUE
               IBACK = IBACK + 1
               IF ( NCGE .EQ. 3 ) THEN
                  WRITE (NFDATA,6625) NOREF,NCGE,(IBUF(J),J=1,NBSO)
               ELSE IF ( NCGE .EQ. 4 ) THEN
                  WRITE (NFDATA,6626) NOREF,NCGE,(IBUF(J),J=1,NBSO)
               ELSE
                WRITE (IMPRIM,4000)
               END IF
   50       CONTINUE
    5       WRITE (IMPRIM,5650)
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 5
            IF ( .NOT. ITEST ) GO TO 1
               TEXTE = 'FACE'
               GO TO 3006
         END IF
      END IF
C
C    MOT CLE 'GROS'
C    -------------
      IF ( TEXTE(1:4) .EQ. 'GROS' ) THEN
         IBACK = 0
         IF ( DETAIL ) WRITE (IMPRIM,5630)
         DO 60 I=1,NBGRO
            WRITE (IMPRIM,4060) I
            CALL LIBENT(NCGE)
            CALL LIBENT(NDSDE)
            NBSO = NBSOME(NCGE)
               WRITE (IMPRIM,4050) NBSO
            DO 61 J=1,NBSO
               CALL LIBENT(IBUF(J))
   61       CONTINUE
            IBACK = IBACK + 1
            IF ( NCGE .EQ. 2 ) THEN
            WRITE (NFDATA,6630) I,NCGE,(IBUF(J),J=1,NBSO),NCGE,NDSDE
            ELSE IF ( NCGE .EQ. 3 ) THEN
            WRITE (NFDATA,6631) I,NCGE,(IBUF(J),J=1,NBSO),NCGE,NDSDE
            ELSE IF ( NCGE .EQ. 4 .OR. NCGE .EQ. 5 ) THEN
            WRITE (NFDATA,6632) I,NCGE,(IBUF(J),J=1,NBSO),NCGE,NDSDE
            ELSE IF ( NCGE .EQ. 6 ) THEN
            WRITE (NFDATA,6633) I,NCGE,(IBUF(J),J=1,NBSO),NCGE,NDSDE
            ELSE IF ( NCGE .EQ. 7 ) THEN
            WRITE (NFDATA,6634) I,NCGE,(IBUF(J),J=1,NBSO),NCGE,NDSDE
            ELSE
               WRITE (IMPRIM,4010)
            END IF
   60    CONTINUE
    6    WRITE (IMPRIM,5650)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 6
         TEXTE = 'FINI'
         IF ( .NOT. ITEST ) GO TO 1
            TEXTE = 'GROS'
            GO TO 3006
      END IF
C
C    MOT CLEF 'FINI'
C    -------------
      IF ( TEXTE(1:4) .EQ. 'FINI' ) THEN
         CLOSE (NFDATA)
         RETURN
      END IF
C
C    ANNULATION EVENTUELLE DU PARAGRAPHE PRECEDENT
C    ---------------------------------------------
 3006 CONTINUE
      DO 3007 J1 = 1,IBACK
 3007 BACKSPACE NFDATA
      GO TO 1
C
C4000 FORMAT(' %% FACE TYPE ERRONEOUS')                                 #GB
C4010 FORMAT(' %% ELEMENT TYPE ERRONEOUS' )                             #GB
C4020 FORMAT(' -- SIDE ',I6,' : NS1 NS2 IDEC NP NOREF ? ' )             #GB
C4030 FORMAT(' -- POINT ',I6,' : X Y ET Z ? ' )                         #GB
C4040 FORMAT(' -- FACE REFERENCE ',I6,' : NOREF NCGE ? ' )              #GB
C4050 FORMAT(' -- LIST OF THE ',I6, ' VERTICES ? ')                     #GB
C4060 FORMAT(' -- ELEMENT ',I6,' : NCGE NDSDE ? ')                      #GB
C4080 FORMAT(' -- NBS NBA NBGRO NBFR NDIM ? ' )                         #GB
C5001 FORMAT(' --  KEYWORD ? ')                                         #GB
C5000 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION OF COLIBR         #GB
C    +',/,79('*'))                                                      #GB
C5002 FORMAT(' **  WRITE IN CAPITALS PLEASE '/)                         #GB
C6005 FORMAT('''',17A4,'''')                                            #GB
C5595 FORMAT(' -- PRINT PARAMETER                      (I) IMPRE'/      #GB
C    +       '    LEVEL OF THE RESULTING FILE          (I) NINOPO'/     #GB
C    +       '    NAME OF THE RESULTING FILE           (A) NOM NOPO')   #GB
C5600 FORMAT(' -- IMPRE NINOPO NOM_NOPO ?')                             #GB
C5650 FORMAT(' -- DELETE THIS PARAGRAPH (YES-NO) ?')                    #GB
C6605 FORMAT(2I6,T41,'$ IMPRE NINOPO '/1X,A,/,'$ FILE NAME')            #GB
C5610 FORMAT(' **  GENERALITIES (SUPER ELEMENT) ** '/                   #GB
C    +       ' -- NUMBER OF VERTICES OF THE S.E.        (I) NBS'/       #GB
C    +       '    NUMBER OF SIDES OF THE S.E.           (I) NBA'/       #GB
C    +       '    NUMBER OF ELEMENTS (SUPER)            (I) NBGRO'/     #GB
C    +       '    NUMBER OF FACES TO REFERENCE          (I) NBFR'/      #GB
C    +       '    DIMENSION OF RESULTANT SPACE          (I) NDIM')      #GB
C6610 FORMAT(6I6,T41,'$ NBS NBA NBGRO IMPRE NBFR NDIMS')                #GB
C5615 FORMAT(' ** DESCRIPTION OF THE SIDES ** '/                        #GB
C    +       ' -- NUMBER OF THE VERTEX AT THE SIDE      (I) NS1'/       #GB
C    +       '    NUMBER OF THE EXTREMITY VERTEX        (I) NS2'/       #GB
C    +       '    CODE FOR SIDE INTERSECTION            (I) IDEC'/      #GB
C    +       '    ** 0 : INTERSECT AUTOMATICALLY, 1 MANUALLY '/         #GB
C    +       '    NUMBER OF POINTS TO GENERATE ON EACH SIDE ( ',        #GB
C    +       ' WITHOUT EXTREMITIES ) (I) NP'/                           #GB
C    +       '    REFERENCE OF THE SIDE                 (I) NOREF')     #GB
C6615 FORMAT(6I6,T41,'$ NA NS1 NS2 IDEC NP NOREF')                      #GB
C5620 FORMAT(' -- COORDINATES OF THE INTERMEDIATE POINTS (3R) X Y Z ')  #GB
C6620 FORMAT(3E15.7,T50,' $ POINT INTER, SIDE ',I6)                     #GB
C5625 FORMAT(' ** DESCRIPTION OF THE FACES TO REFERENCE **'/            #GB
C    +       ' -- REFERENCE ASSIGNED TO THE FACE        (I) NOREF'/     #GB
C    +       '    GEOMETRIC CODE OF THE FACE  ( 3 OU 4 )(I) ITYPE'/     #GB
C    +       '    LIST OF THE VERTICES                  (I) LISTE')     #GB
C6625 FORMAT(5I6,T41,'$ NOREF ITYPE AND VERTEX FACES')                  #GB
C6626 FORMAT(6I6,T41,'$ NOREF ITYPE AND VERTEX FACES')                  #GB
C5630 FORMAT(' ** DESCRIPTIONOF THE ELEMENTS **'/                       #GB
C    +       ' -- GEOMETRIC CODE OF THE ELEMENT         (I) NCGE'/      #GB
C    +       '    NUMBER OF THE SUB-DOMAIN              (I) NDSDE'/     #GB
C    +       '    LIST OF THE VERTICES OF THE ELEMENT   (I) LISTE')     #GB
C6630 FORMAT(I6,I3,2I6,T70,'$ ELEMENT')                                 #GB
C6631 FORMAT(I6,I3,3I6,T70,'$ ELEMENT')                                 #GB
C6632 FORMAT(I6,I3,4I6,T70,'$ ELEMENT')                                 #GB
C6633 FORMAT(I6,I3,6I6,T70,'$ ELEMENT')                                 #GB
C6634 FORMAT(I6,I3,8I6,T70,'$ ELEMENT')                                 #GB
C5685 FORMAT(' --  HELP (YES-NO) ?')                                    #GB
C
 4000 FORMAT(' %% TYPE DE FACE ERRONE')                                 #F
 4010 FORMAT(' %% TYPE D''ELEMENT ERRONE' )                             #F
 4020 FORMAT(' -- ARETE ',I6,' : NS1 NS2 IDEC NP NOREF ? ' )            #F
 4030 FORMAT(' -- POINT ',I6,' : X Y ET Z ? ' )                         #F
 4040 FORMAT(' -- FACE REFERENCE ',I6,' : NOREF NCGE ? ' )              #F
 4050 FORMAT(' -- LISTE DES ',I6, ' SOMMETS ? ')                        #F
 4060 FORMAT(' -- ELEMENT ',I6,' : NCGE NDSDE ? ')                      #F
 4070 FORMAT(' -- LISTE DES ',I6, ' SOMMETS ? ')                        #F
 4080 FORMAT(' -- NBS NBA NBGRO NBFR NDIM ? ' )                         #F
 5001 FORMAT(' --  MOT CLEF ? ')                                        #F
 5000 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE ',   #F
     +'COLIBR',/,79('*'))                                               #F
 5002 FORMAT(' **  ECRIRE EN MAJUSCULES S.V.P. '/)                      #F
 6005 FORMAT('''',17A4,'''')                                            #F
 5595 FORMAT(' -- PARAMETRE D''IMPRESSION                  (I) IMPRE'/  #F
     +       '    NIVEAU DU FICHIER RESULTAT              (I) NINOPO'/  #F
     +       '    NOM DU FICHIER RESULTAT                 (A) NOM NOPO')#F
 5600 FORMAT(' -- IMPRE NINOPO NOM_NOPO ?')                             #F
 5650 FORMAT(' -- ANNULER CE PARAGRAPHE (OUI-NON) ?')                   #F
 6605 FORMAT(2I6,T41,'$ IMPRE NINOPO '/1X,A,/,'$ NOM DU FICHIER')       #F
 5610 FORMAT(' **  GENERALITES ** '/                                    #F
     +       ' -- NOMBRE DE SOMMETS GROSSIERS          (I) NBS'/        #F
     +       '    NOMBRE D''ARETES GROSSIERES           (I) NBA'/       #F
     +       '    NOMBRE D''ELEMENTS GROSSIERS          (I) NBGRO'/     #F
     +       '    NOMBRE DE FACES A REFERENCER         (I) NBFR'/       #F
     +       '    DIMENSION DE L''ESPACE DE SORTIE      (I) NDIM')      #F
 6610 FORMAT(6I6,T41,'$ NBS NBA NBGRO IMPRE NBFR NDIMS')                #F
 5615 FORMAT(' ** DESCRIPTION DES ARETES ** '/                          #F
     +       ' -- NUMERO DU SOMMET ORIGINE DE L''ARETE  (I) NS1'/       #F
     +       '    NUMERO DU SOMMET EXTREMITE           (I) NS2'/        #F
     +       '    CODE DE DECOUPAGE DE L''ARETE         (I) IDEC'/      #F
     +       '    ** 0 : DECOUPE AUTOMATIQUE, 1 DONNEE MANUELLE '/      #F
     +       '    NOMBRE DE POINTS A GENERER SUR L''ARETE ( HORS',      #F
     +       ' EXTREMITES ) (I) NP'/                                    #F
     +       '    REFERENCE DE L''ARETE                   (I) NOREF')   #F
 6615 FORMAT(6I6,T41,'$ NA NS1 NS2 IDEC NP NOREF')                      #F
 5620 FORMAT(' -- COORDONNEES DES POINTS INTERMEDIAIRES  (3R) X Y Z ')  #F
 6620 FORMAT(3E15.7,T50,' $ POINT INTER, ARETE ',I6)                    #F
 5625 FORMAT(' ** DESCRIPTION DES FACES A REFERENCER **'/               #F
     +       ' -- REFERENCE A AFFECTER A LA FACE        (I) NOREF'/     #F
     +       '    CODE GEOMETRIQUE DE LA FACE ( 3 OU 4 )(I) ITYPE'/     #F
     +       '    LISTE DE SES SOMMETS                  (I) LISTE')     #F
 6625 FORMAT(5I6,T41,'$ NOREF ITYPE ET SOMMETS FACES')                  #F
 6626 FORMAT(6I6,T41,'$ NOREF ITYPE ET SOMMETS FACES')                  #F
 5630 FORMAT(' ** DESCRIPTION DES ELEMENTS **'/                         #F
     +       ' -- CODE GEOMETRIQUE DE L''ELEMENT         (I) NCGE'/     #F
     +       '    NUMERO DE SOUS-DOMAINE                (I) NDSDE'/     #F
     +       '    LISTE DES SOMMETS DE L''ELEMENT        (I) LISTE')    #F
 6630 FORMAT(I6,I3,2I6,T70,'$ ELEMENT')                                 #F
 6631 FORMAT(I6,I3,3I6,T70,'$ ELEMENT')                                 #F
 6632 FORMAT(I6,I3,4I6,T70,'$ ELEMENT')                                 #F
 6633 FORMAT(I6,I3,6I6,T70,'$ ELEMENT')                                 #F
 6634 FORMAT(I6,I3,8I6,T70,'$ ELEMENT')                                 #F
 5685 FORMAT(' --  DES DETAILS (OUI-NON) ?')                            #F
C
      END
