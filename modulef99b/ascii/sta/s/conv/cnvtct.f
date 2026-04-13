      SUBROUTINE CNVTCT(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PREPARATION CONVERSATIONNELLE DES DONNEES DE THERCT OU ELASCT
C  ---    THERCT ELASCT THELCW
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE    INRIA 1984
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      CHARACTER*72 NOMFIC,NOMFIS,NOMSD*4,NNTAE*4,OUINON*4,KINFO*80
      LOGICAL ITEST,ISORT,ITEST1
      DIMENSION IOPT(4),M(*),NONDSD(100),NOREFD(100),RO(100),GTRANS(100)
     +          ,CONDUC(100),FOMEGA(100),FGAMMA(100),THEPSI(100)
      DOUBLE PRECISION D1(100),D2(100),ERO(100),TENSEL(1000),EFOMEG(100)
     +                 ,EFGAMM(100),EPSZER(100),SIGZER(100)
C
      WRITE (IMPRIM,100)
C
C  AFFECTATION DU FICHIE DE DONNEES
C  --------------------------------
      WRITE (IMPRIM,330)
      CALL LIBCAR(NOMFIC)
      NOMFIS = NOMFIC
      NFDATA = 37
      CALL TRUNIT(NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C  AFFECTATION DE TOUS LES FICHIERS
C  --------------------------------MAIL ------
      NOMSD = 'MAIL'
      WRITE (IMPRIM,110) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL NIVLIB(M,NOMSD,NIMAIL,1)
      WRITE (NFDATA,520) NOMFIC,NIMAIL,NOMSD
C                                  COOR ------
      NOMSD = 'COOR'
      WRITE (IMPRIM,110) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL NIVLIB(M,NOMSD,NICOOR,1)
      WRITE (NFDATA,520) NOMFIC,NICOOR,NOMSD
C                                  TAE  ------
      WRITE (IMPRIM,130)
      CALL LIBCAR(NOMFIC)
      CALL NIVLIB(M,'TAE ',NITAE,1)
      WRITE (NFDATA,520) NOMFIC,NITAE,'TAE '
    1 WRITE (IMPRIM,180)
      NTTAE = 0
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      IF ( ITEST ) THEN
         WRITE (IMPRIM,190)
         CALL LIBENT(NTTAE)
      END IF
      WRITE (NFDATA,500) NTTAE
C
C    POBA EST UTILE ?
C    ----------------
    2 WRITE (IMPRIM,120)
      NFPOBA = 0
      CALL LIBMAJ(OUINON)
      IF ( OUINON(1:1) .EQ. '?' ) THEN
         WRITE (IMPRIM,121)
         GO TO 2
      END IF
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 2
      IF ( ITEST ) THEN
         NOMFIC=KINFO('POBA')
         NFPOBA = 1
         WRITE (NFDATA,505) NFPOBA,'POBA'
         WRITE (NFDATA,510) NOMFIC
                    ELSE
         WRITE (NFDATA,505) NFPOBA,'POBA'
      END IF
C
C    PROVENANCE DU PROBLEME
C    ----------------------
      WRITE (IMPRIM,240)
      CALL LIBENT(NPROV)
      WRITE (NFDATA,515) NPROV
      NTHELA = 0
C
C    TRAITEMENT PARTICULIER
C    ----------------------
      IF ( NPROV .EQ. 5 ) GO TO  3
      IF ( NPROV .EQ. 2 ) WRITE (IMPRIM,250)
      IF ( NPROV .EQ. 1 ) WRITE (IMPRIM,255)
         CALL LIBENT(NTHELA)
3         WRITE (NFDATA,525) NTHELA
         IF ( NTHELA .NE. 0  .AND.  NTHELA .NE. 4 ) THEN
C                                  B    ------
            NOMSD = 'B   '
            WRITE (IMPRIM,110) NOMSD
            CALL LIBCAR(NOMFIC)
            CALL NIVLIB(M,NOMSD,NIB0,1)
            WRITE (NFDATA,520) NOMFIC,NIB0,NOMSD
    5       WRITE (IMPRIM,160)
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 5
            ND = 0
            IF ( .NOT. ITEST ) THEN
C                                  NDL1 ------
               ND = 1
               WRITE (NFDATA,530) ND
               NOMSD = 'NDL1'
               WRITE (IMPRIM,110) NOMSD
               CALL LIBCAR(NOMFIC)
               CALL NIVLIB(M,NOMSD,NINDL1,1)
               WRITE (NFDATA,520) NOMFIC,NINDL1,NOMSD
                               ELSE
               WRITE (NFDATA,530) ND
            END IF
         END IF
C
C    LE TABLEAU IOPT(*)
C    ------------------
      WRITE(IMPRIM,260)
      IOPT(1) = 0
    6 CONTINUE
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 6
      IF ( ITEST ) THEN
         IOPT(1) = 1
    7    WRITE (IMPRIM,265)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST1,ISORT)
         IF ( ISORT ) GO TO 7
         IF ( ITEST1 ) IOPT(1) = 2
      END IF
    8 CONTINUE
      IOPT(2) = 0
      WRITE (IMPRIM,270)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 8
      IF ( ITEST ) IOPT(2) = 1
    9 CONTINUE
      IOPT(3) = 0
      WRITE (IMPRIM,280)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 9
      IF ( ITEST ) THEN
         IOPT(3) = 1
         WRITE (IMPRIM,285)
         CALL LIBENT(NDSM)
      END IF
   10 CONTINUE
      IOPT(4) = 0
      IF ( NPROV .EQ. 5 ) GO TO 111
      IF ( NPROV .EQ. 1 ) WRITE (IMPRIM,300)
      IF ( NPROV .EQ. 2 ) WRITE (IMPRIM,310)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 10
      IF ( ITEST ) IOPT(4) = 1
111      WRITE (NFDATA,535) IOPT(1),IOPT(2),IOPT(3),IOPT(4)
C
C    COMBINAISONS LINEAIRES
C    ----------------------
      NL = 0
      NNTAE = ':RIE'
      IF ( IOPT(1) .GT. 0  .AND. IOPT(2) .GT. 0 ) THEN
   11    WRITE (IMPRIM,200)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 11
         IF ( ITEST ) THEN
            WRITE (IMPRIM,210)
            CALL LIBENT(NL)
            WRITE (IMPRIM,230)
            CALL LIBMAJ(NNTAE)
            DO 12 K=1,NL
               WRITE (IMPRIM,220) K
               CALL LIBRDP(D1(K))
               CALL LIBRDP(D2(K))
   12       CONTINUE
         END IF
      END IF
C
      WRITE (NFDATA,540) NNTAE,NL
      IF ( NL .NE. 0 ) THEN
         DO 13 J=1,NL
            WRITE (NFDATA,545) D1(J),D2(J)
   13    CONTINUE
      END IF
C
      WRITE (IMPRIM,460)
      CALL LIBENT(NDIM)
C   LES SD ET LES REFERENCES A DECRIRE
      WRITE (IMPRIM,340)
      CALL LIBENT(NDSDD)
      DO 14 I=1,NDSDD
         WRITE (IMPRIM,345) I
         CALL LIBENT(NONDSD(I))
   14 CONTINUE
      WRITE (IMPRIM,350)
      CALL LIBENT(NBREFD)
      DO 15 I=1,NBREFD
         WRITE (IMPRIM,355) I
         CALL LIBENT(NOREFD(I))
   15 CONTINUE
      WRITE (NFDATA,550) NDSDD
      WRITE (NFDATA,555) (NONDSD(I),I=1,NDSDD)
      WRITE (NFDATA,560) NBREFD
      WRITE (NFDATA,555) (NOREFD(I),I=1,NBREFD)
C
   16 NAXIS = 0
      IF ( NDIM .EQ. 2 ) THEN
         WRITE (IMPRIM,360)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 16
         NAXIS = 0
         IF ( ITEST ) NAXIS = 1
      END IF
C
   17 WRITE (IMPRIM,455)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 17
      ISO = 0
      IF ( ITEST ) ISO = 1
      WRITE (NFDATA,565) NDIM,NAXIS,ISO
C
C    LES DONNEES DANS LE CAS THERMIQUE
C    ---------------------------------
      IF ( NPROV .EQ. 1 ) THEN
         IF ( IOPT(1) .NE. 0 ) THEN
            DO 18 I=1,NDSDD
               WRITE (IMPRIM,370) NONDSD(I)
               CALL LIBRSP(RO(I))
   18       CONTINUE
            IF ( NDSDD .NE. 0 ) WRITE (NFDATA,570) (RO(J),J=1,NDSDD)
         END IF
         IFLU  = 0
         NDIM1 = 3
         IF ( NDIM .EQ. 3 ) NDIM1 = 6
         IF ( IOPT(2) .EQ. 0 ) GO TO 123
  181       CONTINUE
            CALL AZEROR(1,NDSDD,NDIM1,CONDUC)
            DO 21 I=1,NDSDD
               IF ( ISO .EQ. 1 ) THEN
                  WRITE (IMPRIM,380) NONDSD(I)
                  CALL LIBRSP(CONDUC(NDIM1*(I-1)+1))
                  NOPTIO = 1
               ELSE
                  WRITE (IMPRIM,385) NONDSD(I),NDIM1
                  DO 20 K=1,NDIM1
                     CALL LIBRSP(CONDUC(NDIM1*(I-1)+K))
   20             CONTINUE
                  NOPTIO = - 1
               END IF
   21       CONTINUE
            DO 22 I=1,NBREFD
               WRITE (IMPRIM,395) NOREFD(I)
               CALL LIBRSP(GTRANS(I))
   22       CONTINUE
            WRITE (NFDATA,630) NOPTIO
            IF ( NDSDD .NE. 0 )
     +         WRITE (NFDATA,575) (CONDUC(J),J=1,NDIM1*NDSDD)
            IF ( NBREFD .NE. 0 )
     +         WRITE (NFDATA,580) (GTRANS(J),J=1,NBREFD)
            IF ( IFLU .EQ. 1 ) GO TO 26
  123    CONTINUE
         IF ( IOPT(3) .NE. 0 ) THEN
            DO 25 NDSMT=1,NDSM
               DO 23 I=1,NDSDD
                  IF ( NDIM .EQ. 2 ) WRITE (IMPRIM,391) NDSMT,NONDSD(I)
                  IF ( NDIM .EQ. 3 ) WRITE (IMPRIM,390) NDSMT,NONDSD(I)
                  CALL LIBRSP(FOMEGA(NDSM*(I-1)+NDSMT))
   23          CONTINUE
               DO 24 I=1,NBREFD
                  IF ( NDIM .EQ. 2 ) WRITE (IMPRIM,401) NDSMT,NOREFD(I)
                  IF ( NDIM .EQ. 3 ) WRITE (IMPRIM,400) NDSMT,NOREFD(I)
                  CALL LIBRSP(FGAMMA(NDSM*(I-1)+NDSMT))
   24          CONTINUE
   25       CONTINUE
            WRITE (NFDATA,635) NDSM
            IF ( NDSDD .NE. 0 )
     +         WRITE (NFDATA,585) (FOMEGA(J),J=1,NDSM*NDSDD)
            IF ( NBREFD .NE. 0 )
     +         WRITE (NFDATA,590) (FGAMMA(J),J=1,NDSM*NBREFD)
         END IF
         IF ( IOPT(4) .NE. 0  .AND. IOPT(2) .EQ. 0 ) THEN
            IFLU = 1
            GO TO 181
         END IF
   26    CONTINUE
         IF ( NTHELA .EQ. 1 ) THEN
            LEPSI = NDIM1
            IF ( NAXIS .EQ. 1 )  LEPSI = 4
            DO 27 I=1,NDSDD
               WRITE (IMPRIM,405) LEPSI,NONDSD(I)
               CALL LECTUT(2,THEPSI(LEPSI*(I-1)+1),LEPSI)
   27       CONTINUE
           IF ( NDSDD .NE. 0 )
     +        WRITE (NFDATA,595) (THEPSI(J),J=1,LEPSI*NDSDD)
        END IF
C
C    LES DONNEES DANS LE CAS ELASTIQUE
C    ---------------------------------
      ELSE IF ( NPROV .EQ. 2 ) THEN
         IF ( IOPT(1) .NE. 0 ) THEN
            DO 28 I=1,NDSDD
               WRITE (IMPRIM,410) NONDSD(I)
               CALL LIBRDP(ERO(I))
   28       CONTINUE
            IF ( NDSDD .NE. 0 ) WRITE (NFDATA,600) (ERO(J),J=1,NDSDD)
         END IF
         IFLU  = 0
         NDIM2 = 6
         IF ( NDIM .EQ. 3 ) NDIM2 = 21
         IF ( NAXIS .EQ. 1 ) NDIM2 = 10
         IF ( IOPT(2) .EQ. 0 ) GO TO 124
  281       CONTINUE
C
            IF ( NDIM .EQ. 2 .AND. NAXIS .EQ. 0 ) THEN
               WRITE (IMPRIM,465)
               CALL LIBENT(NOPTIO)
               IF ( ISO .EQ. 0 ) NOPTIO = -NOPTIO
            ELSE
               NOPTIO = 1
               IF ( ISO .EQ. 0 ) NOPTIO = -2
            END IF
            WRITE (NFDATA,630) NOPTIO
            CALL AZEROD(1,NDSDD,NDIM2,TENSEL)
            DO 30 I=1,NDSDD
               IF ( ISO .EQ. 1 ) THEN
                  IA =  NDIM2*(I-1) + 1
                  WRITE (IMPRIM,420) NONDSD(I)
                  CALL LIBRDP(TENSEL(IA))
                  CALL LIBRDP(TENSEL(IA+1))
               ELSE
                  WRITE (IMPRIM,425) NDIM2,NONDSD(I)
                  DO 29 K=1,NDIM2
                     CALL LIBRDP(TENSEL(NDIM2*(I-1)+K))
   29             CONTINUE
               END IF
   30       CONTINUE
            IF ( NDSDD .NE. 0 )
     +         WRITE (NFDATA,605) (TENSEL(J),J=1,NDIM2*NDSDD)
            IF ( IFLU .EQ. 1 ) GO TO 34
  124    CONTINUE
         NCOMP = NDIM
         IF ( NAXIS .EQ. 1 ) NCOMP = 2
         IF ( IOPT(3) .NE. 0 ) THEN
            DO 33 NDSMT=1,NDSM
               DO 31 I=1,NDSDD
                  IF ( NDIM .EQ. 2 )
     +               WRITE (IMPRIM,431) NCOMP,NDSMT,NONDSD(I)
                  IF ( NDIM .EQ. 3 )
     +               WRITE (IMPRIM,430) NCOMP,NDSMT,NONDSD(I)
                  DO 311 K=1,NCOMP
                     IA = NDSM * ( NCOMP * ( I - 1 ) + K - 1 ) + NDSMT
                     CALL LIBRDP(EFOMEG(IA))
  311             CONTINUE
   31          CONTINUE
               DO 32 I=1,NBREFD
                  IF ( NDIM .EQ. 2 )
     +               WRITE (IMPRIM,440) NCOMP,NDSMT,NOREFD(I)
                  IF ( NDIM .EQ. 3 )
     +               WRITE (IMPRIM,435) NCOMP,NDSMT,NOREFD(I)
                  DO 321 K=1,NCOMP
                     IA = NDSM * ( NCOMP * ( I - 1 ) + K - 1 ) + NDSMT
                     CALL LIBRDP(EFGAMM(IA))
  321             CONTINUE
   32          CONTINUE
   33       CONTINUE
            WRITE (NFDATA,635) NDSM
            IF ( NDSDD .NE. 0 )
     +         WRITE (NFDATA,610) (EFOMEG(J),J=1,NCOMP*NDSM*NDSDD)
            IF ( NBREFD .NE. 0 )
     +         WRITE (NFDATA,615) (EFGAMM(J),J=1,NCOMP*NDSM*NBREFD)
         END IF
         IF ( IOPT(4) .NE. 0  .AND. IOPT(2) .EQ. 0 ) THEN
            IFLU = 1
            GO TO 281
         END IF
   34    CONTINUE
         IF ( NTHELA .GE. 2 ) THEN
            NDIM1 = 3
            IF ( NDIM .EQ. 3 ) NDIM1 = 6
            LEPSI = NDIM1
            IF ( NAXIS .EQ. 1 )  LEPSI = 4
            DO 35 I=1,NDSDD
               IF ( NTHELA .LT. 4 ) THEN
                  WRITE (IMPRIM,445) LEPSI,NONDSD(I)
                  CALL LECTUT(5,EPSZER(LEPSI*(I-1)+1),2*LEPSI)
               END IF
               IF ( NTHELA .GE. 3 ) THEN
                  WRITE (IMPRIM,450) LEPSI,NONDSD(I)
                  CALL LECTUT(5,SIGZER(LEPSI*(I-1)+1),2*LEPSI)
               END IF
   35       CONTINUE
           IF ( NDSDD .NE. 0 ) THEN
              IF ( NTHELA .LT. 4 )
     +           WRITE (NFDATA,620) (EPSZER(J),J=1,LEPSI*NDSDD)
              IF ( NTHELA .GE. 3 )
     +           WRITE (NFDATA,625) (SIGZER(J),J=1,LEPSI*NDSDD)
           END IF
         END IF
      END IF
C
      IF ( NTTAE .NE. 0 ) THEN
         CALL LITAB(NTTAE,NFDATA,'TAE ',NRET)
      END IF
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION FOR THERC         #GB
C    +T OR ELASCT ',/,79('*'),/)                                        #GB
C 110 FORMAT(' -- FILE NAME OF THE INPUT D.S. ',A,' ?')                 #GB
C 120 FORMAT(' --DO YOU USE THE POBA FILE (YES-NO-?) ?')                #GB
C 121 FORMAT(' ** BASIS POLYNOMIALS ... IN DIRECT ACCESS '/             #GB
C    +       '    CERTAIN FINITE ELEMENTS ( SEE CARD TECHNIQUES ) '/    #GB
C    +       '    USE THIS FILE ')                                      #GB
C 130 FORMAT(' -- FILE NAME OF THE OUTPUT D.S. TAE  ?')                 #GB
C 160 FORMAT(' -- THE NUMBER OF D.O.F. PER NODE IS CONSTANT (YES-NO) ?')#GB
C 180 FORMAT(' -- ARE THERE ASSOCIATED TABLES (YES-NO) ?')              #GB
C 190 FORMAT(' -- NUMBER OF TABLES TO ASSOCIATE WITH THE D.S. TAE ?')   #GB
C 200 FORMAT(' -- ARE THERE LINEAR MASS-STIFFNESS COMBINATIONS',        #GB
C    +          ' (OYES-NO) ?')                                         #GB
C 210 FORMAT(' -- NUMBER OF LINEAR MASS-STIFFNESS COMBINATIONS ?')      #GB
C 220 FORMAT(' -- COEFFICIENTS OF COMBINATION NUMBER :',I6,' ?')        #GB
C 230 FORMAT(' -- NAME (4 CHARACTERS ) OF THE TABLE OF THESE VALUES ?') #GB
C 240 FORMAT(' -- TYPE OF PROBLEM                        (NPROV) ?'/    #GB
C    +       ' ** 1 : THERMAL , 2 : ELASTIC , 5 : MAXWELL')             #GB
C 250 FORMAT(' -- TREATMENT INDICATOR                   (NTHELA) ?'/    #GB
C    +       ' **  0 : CLASSICAL PROBLEM '/                             #GB
C    +       '     2 : ELASTICITY WITH THERMAL COUPLING '/              #GB
C    +       '     3 : ELASTICITY WITH THIS COUPLING AND INITIAL '      #GB
C    +       ,'STRESSES '/                                              #GB
C    +       '     4 : ELASTICITY WITH INITIAL STRESSES ')              #GB
C 255 FORMAT(' -- TREATMENT INDICATOR                   (NTHELA) ?'/    #GB
C    +       ' **  0 : CLASSICAL PROBLEM '/                             #GB
C    +       '     1 : THERMAL WITH INITIAL DEFORMATIONS ')             #GB
C 260 FORMAT(' -- COMPUTE THE MASS MATRIX (YES-NO) ?')                  #GB
C 265 FORMAT(' -- IT MAY BE DIAGONAL (YES-NO) ?')                       #GB
C 270 FORMAT(' -- COMPUTE THE STIFFNESS MATRIX (YES-NO) ?')             #GB
C 280 FORMAT(' -- COMPUTE THE RHS VECTOR(S) (YES-NO) ?')                #GB
C 285 FORMAT(' -- NUMBER OF LOAD CASES ? ')                             #GB
C 300 FORMAT(' -- COMPUTE THE FLUX (YES-NO) ?')                         #GB
C 310 FORMAT(' -- COMPUTE THE STRESSES (OYES-NO) ?')                    #GB
C 330 FORMAT(' -- NAME OF FILE TO CREATE ?')                            #GB
C 340 FORMAT(' -- NUMBER OF MATERIALS ( SUB-DOMAINS ) TO DESCRIBE ? ')  #GB
C 345 FORMAT(' -- MATERIAL ( SUB-DOMAIN )  NUMBER ',I6,                 #GB
C    +          ' TO DESCRIBE ?')                                       #GB
C 350 FORMAT(' -- NUMBER OF REFERENCES TO DESCRIBE ? ')                 #GB
C 355 FORMAT(' -- REFERENCE NUMBER ',I6,' TO DESCRIBE ? ')              #GB
C 360 FORMAT(' -- THE ELEMENTS ARE AXISYMMETRIC (YES-NO) ? ')           #GB
C 370 FORMAT(' -- MATERIAL HEAT CAPACITY ( MASS ) ',I6,' ?')            #GB
C 380 FORMAT(' -- MATERIAL CONDUCTIVITY ( RIGIDITY ISOTROPIC ) '        #GB
C    +         ,I6,' ? ')                                               #GB
C 385 FORMAT(' -- MATERIAL CONDUCTIVITY ( RIGIDITY NON-ISOTROPIC ) ',   #GB
C    +          I6,' ? '/                                               #GB
C    +       6X,I6,' VALUES : K11 K12 ...')                             #GB
C 390 FORMAT(' -- VOLUMETRIC DATA FOR LOAD CASE ',I6,                   #GB
C    +          ' OF MATERIAL ',I6,' ? ')                               #GB
C 391 FORMAT(' -- SURFACE DATA FOR THE LOAD CASE ',I6,                  #GB
C    +          ' OF MATERIAL ',I6,' ? ')                               #GB
C 395 FORMAT(' -- HEAT TRANSFER COEFFICIENT ( RIGIDITY ) AT THE ',      #GB
C    +          'BOUNDARY NUMBER ',I6,' ? ')                            #GB
C 400 FORMAT(' -- SURFACE DATA FOR LOAD CASE ',I6,                      #GB
C    +          ' BOUNDARY NUMBER ',I6,'? ')                            #GB
C 401 FORMAT(' -- LINE DATA FOR THE LOAD CASE ',I6,                     #GB
C    +          ' BOUNDARY NUMBER ',I6,'? ')                            #GB
C 405 FORMAT(' -- THE ',I6,' COMPONENTS OF THE INITIAL DEFORMATION',    #GB
C    +          ' OF MATERIAL ',I6,' ? ')                               #GB
C 410 FORMAT(' -- VOLUME DENSITY ( MASS ) OF MATERIAL ',I6,             #GB
C    +' ? ')                                                            #GB
C 420 FORMAT(' -- YOUNG AND POISSON ( RIGIDITY ISOTROPICE ) OF ',       #GB
C    +          'MATERIAL ',I6,' ? ')                                   #GB
C 425 FORMAT(' -- THE ',I6,' VALUES OF THE ELASTICITY TENSOR ? '/       #GB
C    +       ' ** ( RIGIDITY NON-ISOTROPIC ) : E11 E12 ...  '/          #GB
C    +       '    FOR MATERIAL ',I6)                                    #GB
C 430 FORMAT(' -- THE ',I6,' COMPONENTS OF THE VOLUME FORCES '/         #GB
C    +    '    FOR LOAD CASE ',I6,' FOR MATERIAL ',I6,' ? ')            #GB
C 431 FORMAT(' -- THE ',I6,' COMPONENTS OF THE SURFACE FORCES '/        #GB
C    +    '    FOR LOAD CASE ',I6,' FOR MATERIAL ',I6,' ? ')            #GB
C 435 FORMAT(' -- THE ',I6,' COMPONENTS OF SURFACE FORCES '/            #GB
C    +    '    FOR LOAD CASE ',I6,' FOR REFERENCE ',I6,' ? ')           #GB
C 440 FORMAT(' -- THE ',I6,' COMPONENTS OF LINE FORCES '/               #GB
C    +    '    FOR LOAD CASE ',I6,' FOR THE REFERENCE ',I6,' ? ')       #GB
C 445 FORMAT(' -- THE ',I6,' COMPONENTS OF THE HEAT EXPANSION TENSOR ', #GB
C    +  '? '/'    FOR MATERIAL ',I6,/3X,' ENTER :ALF11,ALF12,... ')     #GB
C 450 FORMAT(' -- THE ',I6,' COMPONENTS OF THE INITIAL STRESS TENSOR',  #GB
C    +          /4X,' FOR MATERIAL ',I6,' ? ')                          #GB
C 455 FORMAT(' -- ISOTROPIC CASE (YES) OR NON-ISOTROPIC (NO) ? ')       #GB
C 460 FORMAT(' -- SPACE DIMENSION ? ')                                  #GB
C 465 FORMAT(' -- COMPUTE PLANE STRESS       : 1'/                      #GB
C    +       '    OR      PLANE DEFORMATIONS : 2 ? ')                   #GB
C 500 FORMAT(I6,T40,'$ NTTAE')                                          #GB
C 505 FORMAT(I6,T40,'$ 1 IF ',A,' IS USED , 0 IF NOT')                  #GB
C 510 FORMAT(1X,A,/,T40,'$ NAME OF FILE POBA')                          #GB
C 515 FORMAT(I6,T40,'$ NPROV')                                          #GB
C 520 FORMAT(1X,A,T40,'$ FILE NAME'                                     #GB
C    +       /,I6,T40,'$     EAND LEVEL OF THE D.S. ',A)                #GB
C 525 FORMAT(I6,T40,'$ NTHELA')                                         #GB
C 530 FORMAT(I6,T40,'$ ND')                                             #GB
C 535 FORMAT(4I6,T40,'$ IOPT(*)')                                       #GB
C 540 FORMAT(1X,A,I6,T40,'$ NAME OF TABLE OF B.C. AND NUMBER OF B.C.')  #GB
C 545 FORMAT(1X,D15.7,1X,D15.7,T40,'$ COEFFICIENTS OF THE B.C.')        #GB
C 550 FORMAT(I6,T40,'$ NUMBER OF SUB-DOMAINS TO DESCRIBE , LIST')       #GB
C 555 FORMAT(12I6)                                                      #GB
C 560 FORMAT(I6,T40,'$ NBER OF REFERENCES DESCRIBED , LISTE')           #GB
C 565 FORMAT(3I6,T40,'$ NDIM NAXIS ISOTROPIC')                          #GB
C 570 FORMAT(1X,G15.7,T50,'$ RO')                                       #GB
C 575 FORMAT(1X,G15.7,1X,G15.7,1X,G15.7,T50,'$ CONDUC')                 #GB
C 580 FORMAT(1X,G15.7,1X,G15.7,T50,'$ GTRANS')                          #GB
C 585 FORMAT(1X,G15.7,T50,'$ F IN OMEGA')                               #GB
C 590 FORMAT(1X,G15.7,T50,'$ F ON GAMMA')                               #GB
C 595 FORMAT(1X,G15.7,1X,G15.7,1X,G15.7,T50,'$ TENSOR THEPSI')          #GB
C 600 FORMAT(1X,D15.7,T50,'$ RO')                                       #GB
C 605 FORMAT(1X,D15.7,1X,D15.7,1X,D15.7,T50,'$ TENSOR  E(I,J)')         #GB
C 610 FORMAT(1X,D15.7,1X,D15.7,T50,'$ F IN OMEGA')                      #GB
C 615 FORMAT(1X,D15.7,1X,D15.7,T50,'$ F ON GAMMA')                      #GB
C 620 FORMAT(1X,D15.7,1X,D15.7,1X,D15.7,T50,'$ TENSOR EPSZER')          #GB
C 625 FORMAT(1X,D15.7,1X,D15.7,1X,D15.7,T50,'$ TENSOR SIGZER')          #GB
C 630 FORMAT(I6,T40,'$ NOPTIO')                                         #GB
C 635 FORMAT(I6,T40,'$ NDSM')                                           #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE THERC#F
     +T OU ELASCT ',/,79('*'),/)                                        #F
  110 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. ',A,' ?')                 #F
  120 FORMAT(' -- UTILISEZ-VOUS LE FICHIER POBA (OUI-NON-?) ?')         #F
  121 FORMAT(' ** POLYNOMES DE BASE ... EN ACCES DIRECT '/              #F
     +       '    CERTAINS ELEMENTS FINIS ( CF FICHES TECHNIQUES ) '/   #F
     +       '    UTILISENT CE FICHIER ')                               #F
  130 FORMAT(' -- NOM DU FICHIER DE LA S.D.S. TAE  ?')                  #F
  160 FORMAT(' -- LE NOMBRE DE DL PAR NOEUD EST CONSTANT (OUI-NON) ?')  #F
  180 FORMAT(' -- Y A T''IL DES TABLEAUX A ASSOCIER (OUI-NON) ?')       #F
  190 FORMAT(' -- NOMBRE DE TABLEAU A ASSOCIER A LA SD TAE ?')          #F
  200 FORMAT(' -- Y A T''IL DES COMBINAISONS LINEAIRES MASSE-RAIDEUR',  #F
     +          ' (OUI-NON) ?')                                         #F
  210 FORMAT(' -- NOMBRE DE COMBINAISONS LINEAIRES MASSE-RAIDEUR ?')    #F
  220 FORMAT(' -- COEFFICIENTS DE LA COMBINAISON NUMERO :',I6,' ?')     #F
  230 FORMAT(' -- NOM (4 CARACTERES ) DU TABLEAU DE CES VALEURS ?')     #F
  240 FORMAT(' -- PROVENANCE DU PROBLEME                  (NPROV) ?'/   #F
     +       ' ** 1 : THERMIQUE , 2 : ELASTICITE , 5 : MAXWELL')        #F
  250 FORMAT(' -- INDICATEUR DE TRAITEMENT               (NTHELA) ?'/   #F
     +       ' **  0 : PROBLEME CLASSIQUE '/                            #F
     +       '     2 : ELASTICITE AVEC COUPLAGE THERMIQUE '/            #F
     +       '     3 : ELASTICITE AVEC CE COUPLAGE ET DES CONTRAINTES ' #F
     +       ,'INITIALES '/                                             #F
     +       '     4 : ELASTICITE AVEC CONTRAINTES INITIALES ')         #F
  255 FORMAT(' -- INDICATEUR DE TRAITEMENT               (NTHELA) ?'/   #F
     +       ' **  0 : PROBLEME CLASSIQUE '/                            #F
     +       '     1 : THERMIQUE AVEC DEFORMATIONS INITIALES ')         #F
  260 FORMAT(' -- CALCUL DE LA MATRICE DE MASSE (OUI-NON) ?')           #F
  265 FORMAT(' -- ELLE PEUT ETRE DIAGONALE (OUI-NON) ?')                #F
  270 FORMAT(' -- CALCUL DE LA MATRICE DE RAIDEUR (OUI-NON) ?')         #F
  280 FORMAT(' -- CALCUL DU OU DES SECONDS MEMBRES (OUI-NON) ?')        #F
  285 FORMAT(' -- NOMBRE DE CAS DE CHARGE ? ')                          #F
  300 FORMAT(' -- CALCUL DU FLUX (OUI-NON) ?')                          #F
  310 FORMAT(' -- CALCUL DES CONTRAINTES (OUI-NON) ?')                  #F
  330 FORMAT(' -- NOM DU FICHIER A CREER ?')                            #F
  340 FORMAT(' -- NOMBRE DE MATERIAUX ( SOUS DOMAINES ) A DECRIRE ? ')  #F
  345 FORMAT(' -- NUMERO DU MATERIAU ( SOUS DOMAINE ) ',I6,             #F
     +          ' A DECRIRE ?')                                         #F
  350 FORMAT(' -- NOMBRE DE REFERENCES A DECRIRE ? ')                   #F
  355 FORMAT(' -- NUMERO DE LA REFERENCE ',I6,' A DECRIRE ? ')          #F
  360 FORMAT(' -- LES ELEMENTS SONT AXISYMETRIQUES (OUI-NON) ? ')       #F
  370 FORMAT(' -- CAPACITE CALORIFIQUE ( MASSE ) DU MATERIAU ',I6,' ?') #F
  380 FORMAT(' -- CONDUCTIVITE ( RIGIDITE ISOTROPE ) DU MATERIAU '      #F
     +         ,I6,' ? ')                                               #F
  385 FORMAT(' -- CONDUCTIVITE ( RIGIDITE ANISOTROPE ) DU ',            #F
     +          'MATERIAU ',I6,' ? '/                                   #F
     +       6X,I6,' VALEURS : K11 K12 ...')                            #F
  390 FORMAT(' -- DONNEES VOLUMIQUES POUR LE CAS DE CHARGE ',I6,        #F
     +          ' DU MATERIAU ',I6,' ? ')                               #F
  391 FORMAT(' -- DONNEES SURFACIQUES POUR LE CAS DE CHARGE ',I6,       #F
     +          ' DU MATERIAU ',I6,' ? ')                               #F
  395 FORMAT(' -- COEFFICIENT DE TRANSFERT ( RIGIDITE ) DE LA ',        #F
     +          'FRONTIERE NUMERO ',I6,' ? ')                           #F
  400 FORMAT(' -- DONNEES SURFACIQUE POUR LE CAS DE CHARGE ',I6,        #F
     +          ' FRONTIERE NUMERO ',I6,'? ')                           #F
  401 FORMAT(' -- DONNEES LINEIQUE POUR LE CAS DE CHARGE ',I6,          #F
     +          ' FRONTIERE NUMERO ',I6,'? ')                           #F
  405 FORMAT(' -- LES ',I6,' COMPOSANTES DES DEFORMATIONS INITIALES',   #F
     +          ' DU MATERIAU ',I6,' ? ')                               #F
  410 FORMAT(' -- DENSITE VOLUMIQUE ( MASSE ) DU MATERIAU ',I6,         #F
     +' ? ')                                                            #F
  420 FORMAT(' -- YOUNG ET POISSON ( RIGIDITE ISOTROPE ) DU ',          #F
     +          'MATERIAU ',I6,' ? ')                                   #F
  425 FORMAT(' -- LES ',I6,' VALEURS DU TENSEUR D''ELASTICITE ? '/      #F
     +       ' ** ( RIGIDITE ANISOTROPE ) : E11 E12 ...  '/             #F
     +       '    POUR LE MATERIAU ',I6)                                #F
  430 FORMAT(' -- LES ',I6,' COMPOSANTES DES EFFORTS VOLUMIQUES '/      #F
     +    '    DU CAS DE CHARGE ',I6,' POUR LE MATERIAU ',I6,' ? ')     #F
  431 FORMAT(' -- LES ',I6,' COMPOSANTES DES EFFORTS SURFACIQUES '/     #F
     +    '    DU CAS DE CHARGE ',I6,' POUR LE MATERIAU ',I6,' ? ')     #F
  435 FORMAT(' -- LES ',I6,' COMPOSANTES DES EFFORTS SURFACIQUES '/     #F
     +    '    DU CAS DE CHARGE ',I6,' POUR LA REFERENCE ',I6,' ? ')    #F
  440 FORMAT(' -- LES ',I6,' COMPOSANTES DES EFFORTS LINEIQUES '/       #F
     +    '    DU CAS DE CHARGE ',I6,' POUR LA REFERENCE ',I6,' ? ')    #F
  445 FORMAT(' -- LES ',I6,' COMPOSANTES DU TENSEUR DE DILATATION ? '/  #F
     +    '    POUR LE MATERIAU ',I6,/3X,' DONNER :ALF11,ALF12,... ')   #F
  450 FORMAT(' -- LES ',I6,' COMPOSANTES DU TENSEUR DES CONTRAINTES',   #F
     +          ' INITIALES '/4X,' POUR LE MATERIAU ',I6,' ? ')         #F
  455 FORMAT(' -- CAS ISOTROPE (OUI) OU ANISOTROPE (NON) ? ')           #F
  460 FORMAT(' -- DIMENSION DE L''ESPACE ? ')                           #F
  465 FORMAT(' -- CALCUL EN CONTRAINTES PLANES  : 1'/                   #F
     +       '    OU     EN DEFORMATIONS PLANES : 2 ? ')                #F
  500 FORMAT(I6,T40,'$ NTTAE')                                          #F
  505 FORMAT(I6,T40,'$ 1 SI ',A,' EST UTILISE , 0 SINON')               #F
  510 FORMAT(1X,A,/,T40,'$ NOM DU FICHIER POBA')                        #F
  515 FORMAT(I6,T40,'$ NPROV')                                          #F
  520 FORMAT(1X,A,T40,'$ NOM DU FICHIER'                                #F
     +       /,I6,T40,'$     ET NIVEAU DE LA SD ',A)                    #F
  525 FORMAT(I6,T40,'$ NTHELA')                                         #F
  530 FORMAT(I6,T40,'$ ND')                                             #F
  535 FORMAT(4I6,T40,'$ IOPT(*)')                                       #F
  540 FORMAT(1X,A,I6,T40,'$ NOM DU TABLEAU DES CL ET NOMBRE DE CL')     #F
  545 FORMAT(1X,D15.7,1X,D15.7,T40,'$ COEFFICIENTS DES CL')             #F
  550 FORMAT(I6,T40,'$ NOMBRE DE SD A DECRITS , LISTE')                 #F
  555 FORMAT(12I6)                                                      #F
  560 FORMAT(I6,T40,'$ NBRE DE REFERENCES DECRITES , LISTE')            #F
  565 FORMAT(3I6,T40,'$ NDIM NAXIS ISOTROPIE')                          #F
  570 FORMAT(1X,G15.7,T50,'$ RO')                                       #F
  575 FORMAT(1X,G15.7,1X,G15.7,1X,G15.7,T50,'$ CONDUC')                 #F
  580 FORMAT(1X,G15.7,1X,G15.7,T50,'$ GTRANS')                          #F
  585 FORMAT(1X,G15.7,T50,'$ F DANS OMEGA')                             #F
  590 FORMAT(1X,G15.7,T50,'$ F SUR GAMMA')                              #F
  595 FORMAT(1X,G15.7,1X,G15.7,1X,G15.7,T50,'$ TENSEUR THEPSI')         #F
  600 FORMAT(1X,D15.7,T50,'$ RO')                                       #F
  605 FORMAT(1X,D15.7,1X,D15.7,1X,D15.7,T50,'$ TENSEUR  E(I,J)')        #F
  610 FORMAT(1X,D15.7,1X,D15.7,T50,'$ F DANS OMEGA')                    #F
  615 FORMAT(1X,D15.7,1X,D15.7,T50,'$ F SUR GAMMA')                     #F
  620 FORMAT(1X,D15.7,1X,D15.7,1X,D15.7,T50,'$ TENSEUR EPSZER')         #F
  625 FORMAT(1X,D15.7,1X,D15.7,1X,D15.7,T50,'$ TENSEUR SIGZER')         #F
  630 FORMAT(I6,T40,'$ NOPTIO')                                         #F
  635 FORMAT(I6,T40,'$ NDSM')                                           #F
C
      END
