      SUBROUTINE CNVTES(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE COMACO
C  ---    THELCT OU ELASCT COBDC2 CHOLPC
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE    INRIA 1985
C  ...................................................................
      CHARACTER*72 NOMGEN,NOMFIC,NOMFIS,NNTAE*4,OUINON*4,NOMBIB*4
      CHARACTER*80  KINFO , NOMFI1*72
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      LOGICAL ITEST,ISORT,ITEST1
      DIMENSION IOPT(4),M(*),NONDSD(100),NOREFD(100),RO(100),GTRANS(100)
     +       ,CONDUC(100),FOMEGA(100),FGAMMA(100),THEPSI(100),VAL(100),
     +        NOFR(300)
      DOUBLE PRECISION D1(100),D2(100),ERO(100),TENSEL(100),EFOMEG(100),
     +                 EFGAMM(100),EPSZER(100),SIGZER(100),DVAL(100)
C
      WRITE (IMPRIM,100)
C
C  AFFECTATION DU FICHIER DES DONNEES
C  ----------------------------------
      WRITE (IMPRIM,110)
      CALL LIBCAR(NOMFIC)
      NOMFIS = NOMFIC
      NFDATA = 37
      CALL TRUNIT(NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C  APPEL DU MODULE COMACO  = >  S.D. MAIL ET COOR
C  ----------------------------------------------
      WRITE (IMPRIM,125)
      CALL LIBENT(NDIM)
      WRITE (IMPRIM,130)
      CALL LIBENT(NNR)
      WRITE (NFDATA,500) NDIM,NNR
C
C  ENTREE DES DONNEES PAR LA BIBLIOTHEQUE
C  --------------------------------------
      WRITE (IMPRIM,135)
      CALL LIBMAJ(NOMBIB)
      WRITE (NFDATA,505) NOMBIB
      WRITE (IMPRIM,140)
      CALL LECTU2(4,NOM1,NOM2)
    2 WRITE (IMPRIM,144)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 2
      ICOUR = 0
      IF ( ITEST ) ICOUR = 1
      WRITE (NFDATA,510) NOM1,NOM2,ICOUR
C
C  LES FICHIERS ( NOM ET NIVEAU )
C  ------------------------------
      WRITE (IMPRIM,115) 'NOPO'
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NINOPO)
      WRITE (NFDATA,520) NOMFIC,NINOPO,'NOPO'
      WRITE (IMPRIM,120)
      CALL LIBMAJ(NOMGEN)
      NIVEAU = 0
      NOMFIC = 'MAIL.'//NOMGEN
      WRITE (NFDATA,520) NOMFIC,NIVEAU,'MAIL'
      NOMFIC = 'COOR.'//NOMGEN
      WRITE (NFDATA,520) NOMFIC,NIVEAU,'COOR'
      NOMFIC = 'TAE.'//NOMGEN
      WRITE (NFDATA,520) NOMFIC,NIVEAU,'TAE '
C
C  POBA EST UTILE ?
C  ----------------
    1 WRITE (IMPRIM,145)
      NFPOBA = 0
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      IF ( ITEST ) THEN
         NOMFI1 = KINFO('POBA')
         NFPOBA = 1
         WRITE (NFDATA,515) NFPOBA,'POBA'
         WRITE (NFDATA,525) NOMFI1
                    ELSE
         WRITE (NFDATA,515) NFPOBA,'POBA'
      END IF
C
C  PROVENANCE DU PROBLEME
C  ----------------------
      NPROV = 2
      IF ( NOMBIB .EQ. 'THER') NPROV = 1
      WRITE (NFDATA,530) NPROV
C
C  TRAITEMENT PARTICULIER
C  ----------------------
      IF ( NPROV .EQ. 2 ) WRITE (IMPRIM,155)
      IF ( NPROV .EQ. 1 ) WRITE (IMPRIM,160)
         CALL LIBENT(NTHELA)
         WRITE (NFDATA,535) NTHELA
         IF ( NTHELA .NE. 0  .AND.  NTHELA .NE. 4 ) THEN
C                                  B    ------
            NOMFIC = 'B.'//NOMGEN
            WRITE (NFDATA,520) NOMFIC,NIVEAU,'B   '
         END IF
C
C  LE TABLEAU IOPT(*)
C  ------------------
      WRITE(IMPRIM,165)
      IOPT(1) = 0
    3 CONTINUE
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 3
      IF ( ITEST ) THEN
         IOPT(1) = 1
      END IF
    5 CONTINUE
      IOPT(2) = 0
      WRITE (IMPRIM,170)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 5
      IF ( ITEST ) IOPT(2) = 1
    7 CONTINUE
      IOPT(3) = 0
      WRITE (IMPRIM,175)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 7
      IF ( ITEST ) THEN
         IOPT(3) = 1
      END IF
    9 CONTINUE
      IOPT(4) = 0
      IF ( NPROV .EQ. 1 ) WRITE (IMPRIM,180)
      IF ( NPROV .EQ. 2 ) WRITE (IMPRIM,185)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 9
      IF ( ITEST ) IOPT(4) = 1
      WRITE (NFDATA,540) IOPT(1),IOPT(2),IOPT(3),IOPT(4)
C
   11 WRITE (IMPRIM,190)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 11
      NAXIS = 0
      IF ( ITEST ) NAXIS = 1
C
   13 WRITE (IMPRIM,290)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 13
      ISO = 0
      IF ( ITEST ) ISO = 1
      WRITE (NFDATA,545) NAXIS,ISO
C
C  LES DONNEES DANS LE CAS THERMIQUE
C  ---------------------------------
      IF ( NPROV .EQ. 1 ) THEN
         IF ( IOPT(1) .NE. 0 ) THEN
            WRITE (IMPRIM,200)
            CALL LIBRSP(RO(1))
            WRITE (NFDATA,550) RO(1)
         END IF
         IFLU  = 0
         NDIM1 = 3
         IF ( NDIM .EQ. 3 ) NDIM1 = 6
         IF ( IOPT(2) .EQ. 0 )  GO TO 123
   15       CONTINUE
            CALL AZEROR(1,1,NDIM1,CONDUC)
            IF ( ISO .EQ. 1 ) THEN
               WRITE (IMPRIM,205)
               CALL LIBRSP(CONDUC(1))
               NOPTIO = 1
            ELSE
               WRITE (IMPRIM,210) NDIM1
               DO 17 K=1,NDIM1
                  CALL LIBRSP(CONDUC(K))
   17          CONTINUE
               NOPTIO = - 1
            END IF
            DO 19 I=1,NNR
               WRITE (IMPRIM,225) I
               CALL LIBRSP(GTRANS(I))
   19       CONTINUE
            WRITE (NFDATA,555) NOPTIO
            WRITE (NFDATA,560) (CONDUC(J),J=1,NDIM1)
            WRITE (NFDATA,565) (GTRANS(J),J=1,NNR)
            IF ( IFLU .EQ. 1 ) GO TO 23
  123    CONTINUE
         IF ( IOPT(3) .NE. 0 ) THEN
            IF ( NDIM .EQ. 2 ) WRITE (IMPRIM,220)
            IF ( NDIM .EQ. 3 ) WRITE (IMPRIM,215)
            CALL LIBRSP(FOMEGA(1))
            DO 21 I=1,NNR
               IF ( NDIM .EQ. 2 ) WRITE (IMPRIM,235) I
               IF ( NDIM .EQ. 3 ) WRITE (IMPRIM,230) I
               CALL LIBRSP(FGAMMA(I))
   21       CONTINUE
            WRITE (NFDATA,570) FOMEGA(1)
            WRITE (NFDATA,575) (FGAMMA(J),J=1,NNR)
         END IF
         IF ( IOPT(4) .NE. 0  .AND. IOPT(2) .EQ. 0 ) THEN
            IFLU = 1
            GO TO 15
         END IF
   23    CONTINUE
         IF ( NTHELA .EQ. 1 ) THEN
            LEPSI = NDIM1
            IF ( NAXIS .EQ. 1 )  LEPSI = 4
            WRITE (IMPRIM,240) LEPSI
            CALL LECTUT(2,THEPSI(1),LEPSI)
            WRITE (NFDATA,580) (THEPSI(J),J=1,LEPSI)
        END IF
C
C  LES DONNEES DANS LE CAS ELASTIQUE
C  ---------------------------------
      ELSE IF ( NPROV .EQ. 2 ) THEN
         IF ( IOPT(1) .NE. 0 ) THEN
            WRITE (IMPRIM,245)
            CALL LIBRDP(ERO(1))
            WRITE (NFDATA,585) ERO(1)
         END IF
         IFLU  = 0
         NDIM2 = 6
         IF ( NDIM .EQ. 3 ) NDIM2 = 21
         IF ( NAXIS .EQ. 1 ) NDIM2 = 10
         IF ( IOPT(2) .EQ. 0 )  GO TO 124
   25    CONTINUE
C
         IF ( NDIM .EQ. 2 .AND. NAXIS .EQ. 0 ) THEN
            WRITE (IMPRIM,295)
            CALL LIBENT(NOPTIO)
         ELSE
            NOPTIO = 1
         END IF
         IF ( ISO .EQ. 0 ) NOPTIO = - NOPTIO
         WRITE (NFDATA,555) NOPTIO
C
         CALL AZEROD(1,1,NDIM2,TENSEL)
         IF ( ISO .EQ. 1 ) THEN
            WRITE (IMPRIM,250)
            CALL LIBRDP(TENSEL(1))
            CALL LIBRDP(TENSEL(2))
         ELSE
            WRITE (IMPRIM,255) NDIM2
            DO 27 K=1,NDIM2
               CALL LIBRDP(TENSEL(K))
   27       CONTINUE
         END IF
         WRITE (NFDATA,590) (TENSEL(J),J=1,NDIM2)
         IF ( IFLU .EQ. 1 ) GO TO 35
  124    CONTINUE
      NCOMP = NDIM
      IF ( NAXIS .EQ. 1 ) NCOMP = 2
      IF ( IOPT(3) .NE. 0 ) THEN
         IF ( NDIM .EQ. 2 ) WRITE (IMPRIM,265) NCOMP
         IF ( NDIM .EQ. 3 ) WRITE (IMPRIM,260) NCOMP
         DO 29 K=1,NCOMP
            CALL LIBRDP(EFOMEG(K))
   29    CONTINUE
         DO 33 I=1,NNR
            IF ( NDIM .EQ. 2 ) WRITE (IMPRIM,275) NCOMP,I
            IF ( NDIM .EQ. 3 ) WRITE (IMPRIM,270) NCOMP,I
            DO 31 K=1,NCOMP
               IA = ( NCOMP * ( I - 1 ) + K - 1 ) + 1
               CALL LIBRDP(EFGAMM(IA))
   31       CONTINUE
   33    CONTINUE
         WRITE (NFDATA,595) (EFOMEG(J),J=1,NCOMP)
         WRITE (NFDATA,600) (EFGAMM(J),J=1,NCOMP*NNR)
      END IF
      IF ( IOPT(4) .NE. 0  .AND. IOPT(2) .EQ. 0 ) THEN
         IFLU = 1
         GO TO 25
      END IF
   35 CONTINUE
      IF ( NTHELA .GE. 2 ) THEN
         NDIM1 = 3
         IF ( NDIM .EQ. 3 ) NDIM1 = 6
         LEPSI = NDIM1
         IF ( NAXIS .EQ. 1 )  LEPSI = 4
         IF ( NTHELA .LT. 4 ) THEN
            WRITE (IMPRIM,280) LEPSI
            CALL LECTUT(5,EPSZER(1),2*LEPSI)
         END IF
         IF ( NTHELA .GE. 3 ) THEN
            WRITE (IMPRIM,285) LEPSI
            CALL LECTUT(5,SIGZER(1),2*LEPSI)
         END IF
         IF ( NTHELA .LT. 4 ) WRITE (NFDATA,605) (EPSZER(J),J=1,LEPSI)
         IF ( NTHELA .GE. 3 ) WRITE (NFDATA,610) (SIGZER(J),J=1,LEPSI)
      END IF
      END IF
C
C  LES DONNEES POUR COBDC2
C  -----------------------
   36 WRITE (IMPRIM,301)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 36
      IF ( ITEST ) THEN
         IEBDCL = 1
         WRITE (NFDATA,616) IEBDCL
         NOMFIC = 'BDCL.'//NOMGEN
         WRITE (NFDATA,520) NOMFIC,NIVEAU,'BDCL'
         WRITE (IMPRIM,300)
         CALL LIBENT(ICONST)
   37    WRITE (IMPRIM,305)
         CALL LIBENT(NBFR)
         IF ( NBFR .EQ. 0 ) GO TO 37
         WRITE (NFDATA,615) ICONST,NBFR
         WRITE (IMPRIM,315) NBFR
         DO 39 J=1,NBFR
            CALL LECTU2(1,NOFR(3*J-2),NOFR(3*J-1))
            CALL LIBHOL(NOFR(3*J))
   39    CONTINUE
         WRITE (NFDATA,620) (NOFR(I),I=1,3*NBFR)
C
         IECORN = 0
         NICORN = 0
         NTYP = 5
         IF ( NOMBIB .EQ. 'THER' ) NTYP = 2
         IF ( ICONST .EQ. 1 ) THEN
             WRITE (IMPRIM,310) NBFR,NTYP
             IF ( NTYP .EQ. 2 ) THEN
                CALL LECTUT(NTYP,VAL,NBFR)
                WRITE (NFDATA,625) (VAL(I),I=1,NBFR)
             ELSE IF ( NTYP .EQ. 5 ) THEN
                NBFR2 = 2 * NBFR
                CALL LECTUT(NTYP,DVAL,NBFR2)
                WRITE (NFDATA,630) (DVAL(I),I=1,NBFR)
             END IF
         ELSE IF ( ICONST .EQ. 2 ) THEN
   41        IFONC = 0
             WRITE (IMPRIM,330)
             CALL LIBMAJ(OUINON)
             CALL REPONS(OUINON,ITEST,ISORT)
             IF ( ISORT ) GO TO 41
             IF ( ITEST ) THEN
                IFONC = 1
                WRITE (NFDATA,635) IFONC
             ELSE
                WRITE (NFDATA,635) IFONC
                WRITE (IMPRIM,325) NTYP
             END IF
   43        WRITE (IMPRIM,320)
             CALL LIBMAJ(OUINON)
             CALL REPONS(OUINON,ITEST,ISORT)
             IF ( ISORT ) GO TO 43
             IF ( ITEST ) THEN
                IECORN = 1
                WRITE (NFDATA,515) IECORN,'COON'
                NOMFIC = 'COON.'//NOMGEN
                NICORN = NIVEAU + 1
                         ELSE
                WRITE (NFDATA,515) IECORN,'COON'
            END IF
          END IF
C
          IF ( IECORN .NE. 0 ) WRITE (NFDATA,520) NOMFIC,NICORN,'COOR'
          IF ( ICONST .EQ. 2  .AND. IFONC .NE. 0 )
     +         CALL COBDIN(NFDATA,NTYP,NBFR,NOFR)
      ELSE
        IEBDCL = 0
        WRITE (NFDATA,616) IEBDCL
      END IF
C
C  LES DONNEES POUR LA RESOLUTION
C  ------------------------------
      NOT1 = 1
      IF ( IOPT(1) .NE. 0 ) NOT1 = 2
      NOT2 = NOT1 + 1
      WRITE (NFDATA,645) NOT1,NOT2
      WRITE (IMPRIM,335)
      CALL LIBENT(ND)
      WRITE (NFDATA,655) ND
      NOMFIC = 'BS.'//NOMGEN
      NIBS = NIVEAU + 1
      WRITE (NFDATA,520) NOMFIC,NIBS,'B'
      WRITE (IMPRIM,345)
      CALL LIBENT(IMPRB)
      WRITE (NFDATA,650) IMPRB
C
C  FIN DES DONNEES
C  ---------------
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERTATIONAL DATA CREATION FOR TEST'         #GB
C    +      /79('*')/)                                                  #GB
C 110 FORMAT(' -- NAME OF DATA FILE TO CREATE ?')                       #GB
C 115 FORMAT(' -- FILE NAME AND LEVEL OF MESH (',A,') ?')               #GB
C 120 FORMAT(' -- GENERIC FILE NAMES ?')                                #GB
C 125 FORMAT(' -- SPACE DIMANSION ?')                                   #GB
C 130 FORMAT(' -- NUMBER OF REFERENCE NUMBERS ?')                       #GB
C 135 FORMAT(' -- LIBRARY NAME ?')                                      #GB
C 140 FORMAT(' -- ELEMENT NAME (A4,BLANK,A4) ?')                        #GB
C 144 FORMAT(' -- THIS ELEMENT IS CURVED (YES-NO) ?')                   #GB
C 145 FORMAT(' -- DO YOU USE THE POBA FILE (OYES-NO) ?',/,              #GB
C    +       ' ** BASIS POLYNOMIALS ... IN DIRECT ACCESS ')             #GB
C 155 FORMAT(' -- TREATMENT INDICATOR                   (NTHELA) ?'/    #GB
C    +       ' **  0 : CLASSICAL PROBLEM '/                             #GB
C    +       '     2 : ELASTICITY WITH THERMAL COUPLING '/              #GB
C    +       '     3 : ELASTICITY WITH THIS COUPLING AND INITIAL '      #GB
C    +       ,'STRESSES '/                                              #GB
C    +       '     4 : ELASTICITY WITH INITIAL STRESSES ')              #GB
C 160 FORMAT(' -- TREATMENT INDICATOR                   (NTHELA) ?'/    #GB
C    +       ' **  0 :CLASSICAL PROBLEM '/                              #GB
C    +       '     1 : THERMAL WITH INITIAL DEFORMATION ')              #GB
C 165 FORMAT(' -- COMPUTE THE MASS MATRIX (YES-NO) ?')                  #GB
C 170 FORMAT(' -- COMPUTE THE STIFFNESS MATRIX (YES-NO) ?')             #GB
C 175 FORMAT(' -- COMPUTE THE RHS VECTOR(S) (YES-NO) ?')                #GB
C 180 FORMAT(' -- COMPUTE THE FLUX (YES-NO) ?')                         #GB
C 185 FORMAT(' -- COMPUTE THE STRESSES (YES-NO) ?')                     #GB
C 190 FORMAT(' -- THE ELEMENTS ARE AXISYMMETRIC (YES-NO) ? ')           #GB
C 200 FORMAT(' -- HEAT CAPACITY ( MASS ) ?')                            #GB
C 205 FORMAT(' -- CONDUCTIVITY ( RIGIDITY ISOTROPIC ) ?')               #GB
C 210 FORMAT(' -- CONDUCTIVITY ( RIGIDITY NON-ISOTROPIC ) ?'/           #GB
C    +       6X,I6,' VALUES : K11 K12 ...')                             #GB
C 215 FORMAT(' -- VOLUME DATA FOR THE RHS VECTOR ?')                    #GB
C 220 FORMAT(' -- SURFACE DATA FOR THE RHS VECTOR ?')                   #GB
C 225 FORMAT(' -- COEFFICIENT OF HEAT TRANSFER ( RIGIDITY ) ON ',       #GB
C    +          'BOUNDARY NUMBER ',I6,' ? ')                            #GB
C 230 FORMAT(' -- SURFACE DATA , BOUNDARY NUMBER ',I6,'? ')             #GB
C 235 FORMAT(' -- LINE DATA , BOUNDARY NUMBER ',I6,'? ')                #GB
C 240 FORMAT(' -- THE ',I6,' COMPONENTS OF THE INITIAL DEFORMATION ?')  #GB
C 245 FORMAT(' -- VOLUME DENSITY ( MASS ) ?')                           #GB
C 250 FORMAT(' -- YOUNG AND POISSON ( RIGIDITY ISOTROPIC ) ?')          #GB
C 255 FORMAT(' -- THE ',I6,' VALUES OF THE ELASTICITY TENSOR ? '/       #GB
C    +       ' ** ( RIGIDITY NON-ISOTROPIC ) : E11 E12 ...  ')          #GB
C 260 FORMAT(' -- THE ',I6,' COMPONENTS OF THE VOLUME FORCES ?')        #GB
C 265 FORMAT(' -- THE ',I6,' COMPONENTS OF THE SURFACE FORCES ?')       #GB
C 270 FORMAT(' -- THE ',I6,' COMPONENTS OF THE SURFACE FORCES '/        #GB
C    +       '    FOR REFERENCE ',I6,' ? ')                             #GB
C 275 FORMAT(' -- THE ',I6,' COMPONENTS FOR THE LINE FORCES '/          #GB
C    +       '    FOR REFERENCE ',I6,' ? ')                             #GB
C 280 FORMAT(' -- THE ',I6,' COMPONENTS OF THE HEAT EXPANSION',         #GB
C    +       ' TENSOR ? ')                                              #GB
C 285 FORMAT(' -- THE ',I6,' COMPONENTS OF THE INITIAL STRESS TENSOR',  #GB
C    +          ' ?')                                                   #GB
C 290 FORMAT(' -- CASE ISOTRPIC (YES) OR NON-ISOTROPIC (NO) ? ')        #GB
C 295 FORMAT(' -- COMPUTE PLANE STRESSES    : 1'/                       #GB
C    +      ,'    OR      PLANE DEFORMATION : 2 ? ')                    #GB
C 300 FORMAT(' -- THE RESTRAINED VALUES ARE :'/                         #GB
C    +       '    1 ==> CONSTANTS , 2 ==> GIVEN BY FUNCTION ?')         #GB
C 301 FORMAT(' -- ARE THERE IMPOSED BOUNDARY CONDITIONS (YES-NO) ?')    #GB
C 305 FORMAT(' -- NUMBER OF BOUNDARY NUMBERS CONSIDERED ?'/             #GB
C    +       '    COUNTED AS MANY TIMES AS NECESSARY !')                #GB
C 310 FORMAT(' -- ENTER THE ',I6,'RESTRAINED VALUES OF TYPE ',I6)       #GB
C 315 FORMAT(' -- ENTER THE ',I6,' TRIPLETS NOFR(I,J) ?'/               #GB
C    +       '    NOFR(I,1) = ITH REFERENCE NUMBER'/                    #GB
C    + '    NOFR(I,2) = NUMBER OF THE VARIATIONAL UNKNOWN TO RESTRAIN'  #GB
C    +/'    NOFR(I,3) = MNEMONIC OF THE D.O.F. TO RESTRAIN')            #GB
C 320 FORMAT(' -- DO YOU USE THE COORDINATES OF NON-VERTEX POINTS',     #GB
C    +' (YES-NO) ?')                                                    #GB
C 325 FORMAT(' ** NTYP = ',I6/                                          #GB
C    +       '    SUPPLY FUNCTION VALCLR AT EXECUTION IF NTYP = 2'/     #GB
C    +       '                    VALCLD              IF NTYP = 5')     #GB
C 330 FORMAT(' -- WOULD YOU LIKE TO USE INTERPRETATION FUNCTIONS ',     #GB
C    +          '(YES-NO) ?')                                           #GB
C 335 FORMAT(' -- NUMBER OF D.O.F. PER NODE ?')                         #GB
C 345 FORMAT(' -- PRINT PARAMETER OF SOLUTION ?')                       #GB
C                                                                       #GB
C 500 FORMAT(2I6,T40,'$ NDIM   NNR')                                    #GB
C 505 FORMAT(1X,A,T40,'$ LIBRARY NAME')                                 #GB
C 510 FORMAT(2(1X,A4),I6,T40,'$ ELEMENT NAME , CURVE IF 1')             #GB
C 515 FORMAT(I6,T40,'$ 1 IF ',A,'IS USED , 0 IF NOT')                   #GB
C 520 FORMAT(1X,A,T40,'$ NFILE NAME'                                    #GB
C    +       /,I6,T40,'$     AND LEVEL OF THE D.S. ',A)                 #GB
C 525 FORMAT(1X,A,/,T40,'$ NAME OF POBA FILE')                          #GB
C 530 FORMAT(I6,T40,'$ NPROV')                                          #GB
C 535 FORMAT(I6,T40,'$ NTHELA')                                         #GB
C 540 FORMAT(4I6,T40,'$ IOPT(*)')                                       #GB
C 545 FORMAT(2I6,T40,'$ NAXIS ISOTROPIC')                               #GB
C 550 FORMAT(1X,G15.7,T50,'$ RO')                                       #GB
C 555 FORMAT(I6,T40,'$ NOPTIO')                                         #GB
C 560 FORMAT(1X,G15.7,1X,G15.7,1X,G15.7,T50,'$ CONDUC')                 #GB
C 565 FORMAT(1X,G15.7,T50,'$ GTRANS')                                   #GB
C 570 FORMAT(1X,G15.7,T50,'$ F IN OMEGA')                               #GB
C 575 FORMAT(1X,G15.7,T50,'$ F ON GAMMA')                               #GB
C 580 FORMAT(1X,G15.7,1X,G15.7,1X,G15.7,T50,'$ TENSOR THEPSI')          #GB
C 585 FORMAT(1X,D15.7,T50,'$ RO')                                       #GB
C 590 FORMAT(1X,D15.7,1X,D15.7,1X,D15.7,T50,'$ TENSOR  E(I,J)')         #GB
C 595 FORMAT(1X,D15.7,1X,D15.7,T50,'$ F IN OMEGA')                      #GB
C 600 FORMAT(1X,D15.7,1X,D15.7,T50,'$ F ON GAMMA')                      #GB
C 605 FORMAT(1X,D15.7,1X,D15.7,1X,D15.7,T50,'$ TENSOR EPSZER')          #GB
C 610 FORMAT(1X,D15.7,1X,D15.7,1X,D15.7,T50,'$ TENSOR SIGZER')          #GB
C 615 FORMAT(2I6,T40,'$ ICONST  NBFR')                                  #GB
C 616 FORMAT(I6,T40,'$ IEBDCL')                                         #GB
C 620 FORMAT(2I6,2X,A4,T40,'$ REF   D.O.F  MNEMO')                      #GB
C 625 FORMAT(1X,G15.7,T40,'$ VALUE')                                    #GB
C 630 FORMAT(1X,D15.7,T40,'$ VALUE')                                    #GB
C 635 FORMAT(I6,T40,'$ IFONC')                                          #GB
C 645 FORMAT(2I6,T40,'$ NOT1  NOT2')                                    #GB
C 650 FORMAT(I6,T40,'$ IMPREB')                                         #GB
C 655 FORMAT(I6,T40,'$ ND')                                             #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE TEST'#F
     +      /79('*')/)                                                  #F
  110 FORMAT(' -- NOM DU FICHIER A CREER ?')                            #F
  115 FORMAT(' -- NOM DU FICHIER ET NIVEAU DU MAILLAGE (',A,') ?')      #F
  120 FORMAT(' -- NOM GENERIQUE DES FICHIERS ?')                        #F
  125 FORMAT(' -- DIMENSION DE L'' ESPACE ?')                           #F
  130 FORMAT(' -- NOMBRE DE NUMEROS DE REFERENCE ?')                    #F
  135 FORMAT(' -- NOM DE LA BIBLIOTHEQUE ?')                            #F
  140 FORMAT(' -- NOM DE L'' ELEMENT (A4,BLANC,A4) ?')                  #F
  144 FORMAT(' -- CET ELEMENT EST COURBE (OUI-NON) ?')                  #F
  145 FORMAT(' -- UTILISEZ-VOUS LE FICHIER POBA (OUI-NON) ?',/,         #F
     +       ' ** POLYNOMES DE BASE ... EN ACCES DIRECT ')              #F
  155 FORMAT(' -- INDICATEUR DE TRAITEMENT               (NTHELA) ?'/   #F
     +       ' **  0 : PROBLEME CLASSIQUE '/                            #F
     +       '     2 : ELASTICITE AVEC COUPLAGE THERMIQUE '/            #F
     +       '     3 : ELASTICITE AVEC CE COUPLAGE ET DES CONTRAINTES ' #F
     +       ,'INITIALES '/                                             #F
     +       '     4 : ELASTICITE AVEC CONTRAINTES INITIALES ')         #F
  160 FORMAT(' -- INDICATEUR DE TRAITEMENT               (NTHELA) ?'/   #F
     +       ' **  0 : PROBLEME CLASSIQUE '/                            #F
     +       '     1 : THERMIQUE AVEC DEFORMATIONS INITIALES ')         #F
  165 FORMAT(' -- CALCUL DE LA MATRICE DE MASSE (OUI-NON) ?')           #F
  170 FORMAT(' -- CALCUL DE LA MATRICE DE RAIDEUR (OUI-NON) ?')         #F
  175 FORMAT(' -- CALCUL DU OU DES SECONDS MEMBRES (OUI-NON) ?')        #F
  180 FORMAT(' -- CALCUL DU FLUX (OUI-NON) ?')                          #F
  185 FORMAT(' -- CALCUL DES CONTRAINTES (OUI-NON) ?')                  #F
  190 FORMAT(' -- LES ELEMENTS SONT AXISYMETRIQUES (OUI-NON) ? ')       #F
  200 FORMAT(' -- CAPACITE CALORIFIQUE ( MASSE ) ?')                    #F
  205 FORMAT(' -- CONDUCTIVITE ( RIGIDITE ISOTROPE ) ?')                #F
  210 FORMAT(' -- CONDUCTIVITE ( RIGIDITE ANISOTROPE ) ?'/              #F
     +       6X,I6,' VALEURS : K11 K12 ...')                            #F
  215 FORMAT(' -- DONNEES VOLUMIQUES POUR LE SECOND MEMBRE ?')          #F
  220 FORMAT(' -- DONNEES SURFACIQUES POUR LE SECOND MEMBRE ?')         #F
  225 FORMAT(' -- COEFFICIENT DE TRANSFERT ( RIGIDITE ) DE LA ',        #F
     +          'FRONTIERE NUMERO ',I6,' ? ')                           #F
  230 FORMAT(' -- DONNEES SURFACIQUE , FRONTIERE NUMERO ',I6,'? ')      #F
  235 FORMAT(' -- DONNEES LINEIQUE ,   FRONTIERE NUMERO ',I6,'? ')      #F
  240 FORMAT(' -- LES ',I6,' COMPOSANTES DES DEFORMATIONS INITIALES ?') #F
  245 FORMAT(' -- DENSITE VOLUMIQUE ( MASSE ) ?')                       #F
  250 FORMAT(' -- YOUNG ET POISSON ( RIGIDITE ISOTROPE ) ?')            #F
  255 FORMAT(' -- LES ',I6,' VALEURS DU TENSEUR D''ELASTICITE ? '/      #F
     +       ' ** ( RIGIDITE ANISOTROPE ) : E11 E12 ...  ')             #F
  260 FORMAT(' -- LES ',I6,' COMPOSANTES DES EFFORTS VOLUMIQUES ?')     #F
  265 FORMAT(' -- LES ',I6,' COMPOSANTES DES EFFORTS SURFACIQUES ?')    #F
  270 FORMAT(' -- LES ',I6,' COMPOSANTES DES EFFORTS SURFACIQUES '/     #F
     +       '    POUR LA REFERENCE ',I6,' ? ')                         #F
  275 FORMAT(' -- LES ',I6,' COMPOSANTES DES EFFORTS LINEIQUES '/       #F
     +       '    POUR LA REFERENCE ',I6,' ? ')                         #F
  280 FORMAT(' -- LES ',I6,' COMPOSANTES DU TENSEUR DE DILATATION ? ')  #F
  285 FORMAT(' -- LES ',I6,' COMPOSANTES DU TENSEUR DES CONTRAINTES',   #F
     +          ' INITIALES ?')                                         #F
  290 FORMAT(' -- CAS ISOTROPE (OUI) OU ANISOTROPE (NON) ? ')           #F
  295 FORMAT(' -- CALCUL EN CONTRAINTES PLANES  : 1'/                   #F
     +       4X,'    OU    EN DEFORMATIONS PLANES : 2 ? ')              #F
  300 FORMAT(' -- LES VALEURS DE BLOCAGES SONT :'/                      #F
     +       '    1 ==> CONSTANTES , 2 ==> DONNEES PAR FONCTION ?')     #F
  301 FORMAT(' -- Y A T-IL DES BLOCAGES (OUI-NON) ?')                   #F
  305 FORMAT(' -- NOMBRE DE NUMEROS DE FRONTIERES CONSIDERES ?'/        #F
     +       '    COMPTES AUTANT DE FOIS QUE NECESSAIRES !')            #F
  310 FORMAT(' -- DONNER LES ',I6,' VALEURS DE BLOCAGES DE TYPE ',I6)   #F
  315 FORMAT(' -- DONNER LES ',I6,' TRIPLETS NOFR(I,J) ?'/              #F
     +       '    NOFR(I,1) = IEME NUMERO DE REFERENCE'/                #F
     + '    NOFR(I,2) = NUMERO DE L''INCONNUE VARIATIONNELLE A BLOQUER' #F
     +/'    NOFR(I,3) = MNEMONIQUE DU DL A BLOQUER')                    #F
  320 FORMAT(' -- UTILISEZ VOUS LES COORDONNEES DE POINTS NON SOMMETS', #F
     +' (OUI-NON) ?')                                                   #F
  325 FORMAT(' ** NTYP = ',I6/                                          #F
     +       '    FOURNIR  A L''EXECUTION VALCLR SI NTYP = 2'/          #F
     +       '                           VALCLD SI NTYP = 5')           #F
  330 FORMAT(' -- VOULEZ-VOUS UTILISER LES FONCTIONS INTERPRETEES ',    #F
     +          '(OUI-NON) ?')                                          #F
  335 FORMAT(' -- NOMBRE DE DL PAR NOEUD ?')                            #F
  345 FORMAT(' -- PARAMETRE D''IMPRESSION DE LA SOLUTION ?')            #F
                                                                        #F
  500 FORMAT(2I6,T40,'$ NDIM   NNR')                                    #F
  505 FORMAT(1X,A,T40,'$ NOM DE LA BIBLIOTHEQUE')                       #F
  510 FORMAT(2(1X,A4),I6,T40,'$ LE NOM DE L''ELEMENT , COURBE SI 1')    #F
  515 FORMAT(I6,T40,'$ 1 SI ',A,' EST UTILISE , 0 SINON')               #F
  520 FORMAT(1X,A,T40,'$ NOM DU FICHIER'                                #F
     +       /,I6,T40,'$     ET NIVEAU DE LA SD ',A)                    #F
  525 FORMAT(1X,A,/,T40,'$ NOM DU FICHIER POBA')                        #F
  530 FORMAT(I6,T40,'$ NPROV')                                          #F
  535 FORMAT(I6,T40,'$ NTHELA')                                         #F
  540 FORMAT(4I6,T40,'$ IOPT(*)')                                       #F
  545 FORMAT(2I6,T40,'$ NAXIS ISOTROPIE')                               #F
  550 FORMAT(1X,G15.7,T50,'$ RO')                                       #F
  555 FORMAT(I6,T40,'$ NOPTIO')                                         #F
  560 FORMAT(1X,G15.7,1X,G15.7,1X,G15.7,T50,'$ CONDUC')                 #F
  565 FORMAT(1X,G15.7,T50,'$ GTRANS')                                   #F
  570 FORMAT(1X,G15.7,T50,'$ F DANS OMEGA')                             #F
  575 FORMAT(1X,G15.7,T50,'$ F SUR GAMMA')                              #F
  580 FORMAT(1X,G15.7,1X,G15.7,1X,G15.7,T50,'$ TENSEUR THEPSI')         #F
  585 FORMAT(1X,D15.7,T50,'$ RO')                                       #F
  590 FORMAT(1X,D15.7,1X,D15.7,1X,D15.7,T50,'$ TENSEUR  E(I,J)')        #F
  595 FORMAT(1X,D15.7,1X,D15.7,T50,'$ F DANS OMEGA')                    #F
  600 FORMAT(1X,D15.7,1X,D15.7,T50,'$ F SUR GAMMA')                     #F
  605 FORMAT(1X,D15.7,1X,D15.7,1X,D15.7,T50,'$ TENSEUR EPSZER')         #F
  610 FORMAT(1X,D15.7,1X,D15.7,1X,D15.7,T50,'$ TENSEUR SIGZER')         #F
  615 FORMAT(2I6,T40,'$ ICONST  NBFR')                                  #F
  616 FORMAT(I6,T40,'$ IEBDCL')                                         #F
  620 FORMAT(2I6,2X,A4,T40,'$ REF   DL  MNEMO')                         #F
  625 FORMAT(1X,G15.7,T40,'$ VALEUR')                                   #F
  630 FORMAT(1X,D15.7,T40,'$ VALEUR')                                   #F
  635 FORMAT(I6,T40,'$ IFONC')                                          #F
  645 FORMAT(2I6,T40,'$ NOT1  NOT2')                                    #F
  650 FORMAT(I6,T40,'$ IMPREB')                                         #F
  655 FORMAT(I6,T40,'$ ND')                                             #F
C
      END
