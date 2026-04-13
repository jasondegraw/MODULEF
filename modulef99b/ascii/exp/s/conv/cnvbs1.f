      SUBROUTINE CNVBS1(VF,N,C1,C2,NFDATA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: GARDER SUR FICHIER LA SUITE DE COORDONNEES TAU(1:N) DES POINTS
C ---  D'INTERPOLATION
C
C PARAMETRES D'ENTREE:
C -------------------
C  VF     = CARACTERISATION DE LA COORDONNEE ET DE LA FONCTION
C  N      = NOMBRE DE COORDONNEES DES POINTS D'INTERPOLATION
C  C1, C2 = EXTREMITES DES COORDONNEES
C  NFDATA = NUMERO LOGIQUE DU FICHIER
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: F. PALMA, INRIA ET UNIV. MALAGA, MAI-87.
C ....................................................................
      CHARACTER VF*2,COOR*8,OUINON*4,KK*2
      LOGICAL ITEST,ISORT
C
C INITIALISATION
      IMPRIM = IINFO('I')
      IF (VF(1:1).EQ.'X') COOR = 'ABSCISSE'
      IF (VF(1:1).EQ.'Y') COOR = 'ORDONNEE'
      WRITE(IMPRIM,1000) COOR
C CAS N=1, LECTURE D'UNE SEULE COORDONNEE
      IF (N.EQ.1) THEN
       WRITE(IMPRIM,1010) COOR,VF,VF(1:1),C1,VF(1:1),C2
    1  CONTINUE
       WRITE(IMPRIM,1020) VF,1
       CALL LIBRSP(TAU)
       IF (TAU.LT.C1.OR.TAU.GT.C2) THEN
        WRITE(IMPRIM,1030) 'TAU'//VF//'( 1)'//' = ',TAU
        GOTO 1
       ENDIF
    2  CONTINUE
       WRITE(IMPRIM,1041) VF
       CALL LIBMAJ(OUINON)
       CALL REPONS(OUINON,ITEST,ISORT)
       IF (ISORT) GOTO 2
       IF (ITEST) GOTO 1
       WRITE(NFDATA,2000) TAU,'TAU'//VF//'( 1)'
C CAS N=2, LES COORDONNEES SONT LES EXTREMITES DE L'INTERVALLE
      ELSEIF (N.EQ.2) THEN
       WRITE(IMPRIM,1050) COOR,VF,C1,VF,C2
C CAS N>2, LECTURE D'UN NUMERO D'OPTION POUR LA CONSTRUCTION DES COORDON
      ELSE
       WRITE(IMPRIM,1060) N,COOR,VF,VF,N,VF,C1,VF,N,C2
    3  CONTINUE
       WRITE(IMPRIM,1070) VF,VF,N-1
       CALL LIBENT(NOPI)
       WRITE(NFDATA,2010) NOPI,VF
C POINTS EQUIDISTANTS
       IF (NOPI.EQ.1) THEN
        WRITE(IMPRIM,1080)
        DO 4 I=1,N-1
         WRITE(IMPRIM,1090) VF,I,C1+(C2-C1)*REAL(I-1)/REAL(N-1)
    4   CONTINUE
        WRITE(IMPRIM,1090) VF,N,C2
C POINTS EN PROGRESSION GEOMETRIQUE
       ELSEIF (NOPI.EQ.2) THEN
    5   CONTINUE
        WRITE(IMPRIM,1100)
        CALL LIBRSP(RAIS)
        IF (RAIS.EQ.1..OR.RAIS.LE.0.) THEN
         WRITE(IMPRIM,1030) 'RAIS'//VF//' = ',RAIS
         WRITE(IMPRIM,1110)
         GOTO 5
        ENDIF
        WRITE(IMPRIM,1080)
        DO 6 I=1,N-1
         WRITE(IMPRIM,1090) VF,I,
     +                      C1+(C2-C1)*(RAIS**(I-1)-1.)/(RAIS**(N-1)-1.)
    6   CONTINUE
        WRITE(IMPRIM,1090) VF,N,C2
    7   CONTINUE
        WRITE(IMPRIM,1042)
        CALL LIBMAJ(OUINON)
        CALL REPONS(OUINON,ITEST,ISORT)
        IF (ISORT) GOTO 7
        IF (ITEST) GOTO 5
        WRITE(NFDATA,2000) RAIS,'RAIS'//VF
C POINTS FOURNIS A LA MAIN
       ELSEIF (NOPI.EQ.3) THEN
    8   CONTINUE
        TAUM1 = C1
        DO 9 I=2,N-1
         WRITE(IMPRIM,1020) VF,I
         CALL LIBRSP(TAU)
         WRITE(KK,'(I2)') I
         WRITE(NFDATA,2000) TAU,'TAU'//VF//'('//KK//')'
         IF (TAU.LE.TAUM1.OR.TAU.GE.C2) THEN
          DO 10 J=2,I
           BACKSPACE NFDATA
   10     CONTINUE
          WRITE(IMPRIM,1030) 'TAU'//VF//'('//KK//') = ',TAU
          WRITE(IMPRIM,1120)
          GOTO 8
         ENDIF
         TAUM1 = TAU
    9   CONTINUE
        DO 11 I=2,N-1
         BACKSPACE NFDATA
   11   CONTINUE
        WRITE(IMPRIM,1080)
        WRITE(IMPRIM,1090) VF,1,C1
        DO 12 I=2,N-1
         READ(NFDATA,'(E15.8)') TAU
         WRITE(IMPRIM,1090) VF,I,TAU
   12   CONTINUE
        WRITE(IMPRIM,1090) VF,N,C2
   13   CONTINUE
        WRITE(IMPRIM,1040)
        CALL LIBMAJ(OUINON)
        CALL REPONS(OUINON,ITEST,ISORT)
        IF (ISORT) GOTO 13
        IF (ITEST) THEN
         DO 14 I=2,N-1
          BACKSPACE NFDATA
   14    CONTINUE
         GOTO 8
        ENDIF
C ERREUR DANS NOPI
       ELSE
        BACKSPACE NFDATA
        WRITE(KK,'(I2)') NOPI
        WRITE(IMPRIM,1030) 'NOPI'//VF//' = '//KK
        GOTO 3
       ENDIF
      ENDIF
C
C1000 FORMAT(/' ** ',A,'S OF THE INTERPOLATION POINTS')                 #GB
C1010 FORMAT(' ** CONSTRUCTION OF A SINGLE ',A,'  TAU',A,'( 1)  ',      #GB
C    +     'BETWEEN:'/4X,A,'1 = ',E15.8,'  AND  ',A,'2 = ',E15.8)       #GB
C1020 FORMAT(' -- VALUE OF TAU',A,'(',I2,') ?')                         #GB
C1030 FORMAT(' %% ERROR CNVBS1; RESPONSE INCORRECT: ',A,E15.8)          #GB
C1040 FORMAT(/' -- WOULD YOU LIKE TO MODIFY THE FOLLOWING (YES-NO) ?')  #GB
C1041 FORMAT(/' -- WOULD YOU LIKE TO MODIFY THE VALUE OF TAU',A,'( 1) ' #GB
C    +       ,' (YES-NO) ?')                                            #GB
C1042 FORMAT(/' -- WOULD YOU LIKE TO MODIFY THE RATIO (YES-NO) ?')      #GB
C1050 FORMAT(' ** THERE ARE ONLY TWO ',A,'S TO CONSTRUCT;'/4X,          #GB
C    +      'THEREFORE THEY WILL BE THE EXTREMITIES OF THE INTERVAL,',  #GB
C    +     ' THUS:'/4X,'TAU',A,'( 1) = ',E15.8,' AND TAU',A,'( 2) ',    #GB
C    +       '= ',E15.8)                                                #GB
C1060 FORMAT(' ** THERE ARE ',I2,' ',A,' TO CONSTRUCT:'/4X,'TAU',A,     #GB
C    + '( 1),...,TAU',A,'(',I2,')'/4X,'WITH TAU',A,'( 1) = ',E15.8,     #GB
C    +       ' AND  TAU',A,'(',I2,') = ',E15.8)                         #GB
C1070 FORMAT(' -- OPTION FOR THE CONSTRUCTION OF  TAU',A,'( 2),...,',   #GB
C    +       'TAU',A,'(',I2,') ?'/4X,'1 = EQUIDISTANT'/                 #GB
C    +       4X,'2 = IN GEOMETRIC PROGRESSION '/                        #GB
C    +       4X,'3 = ENETERED MANUALLY')                                #GB
C1080 FORMAT(' ** THE REST CONSTRUCTED IS THE FOLLOWING:')              #GB
C1090 FORMAT(4X,'TAU',A,'(',I2,') = ',E15.8)                            #GB
C1100 FORMAT(' -- RATIO OF PROGRESSION ?')                              #GB
C1110 FORMAT(' %% THE RATIO CANNOT BE EQUAL TO 1 OR LESS OR',           #GB
C    +       ' EEQUAL TO 0')                                            #GB
C1120 FORMAT(' %% RE-ENTER THE FOLLOWING: IT IS NOT INCREASING')        #GB
C                                                                       #GB
C2000 FORMAT(E15.8,T41,'$ ',A)                                          #GB
C2010 FORMAT(I6,T41,'$ NOPI',A)                                         #GB
C
 1000 FORMAT(/' ** ',A,'S DES POINTS D''INTERPOLATION')                 #F
 1010 FORMAT(' ** CONSTRUCTION D''UNE SEULE ',A,'  TAU',A,'( 1)  ',     #F
     +       'ENTRE:'/4X,A,'1 = ',E15.8,'  ET  ',A,'2 = ',E15.8)        #F
 1020 FORMAT(' -- VALEUR DE  TAU',A,'(',I2,') ?')                       #F
 1030 FORMAT(' %% ERREUR CNVBS1; REPONSE INCORRECTE: ',A,E15.8)         #F
 1040 FORMAT(/' -- VOULEZ-VOUS MODIFIER LA SUITE (OUI-NON) ?')          #F
 1041 FORMAT(/' -- VOULEZ-VOUS MODIFIER LA VALEUR DE TAU',A,'( 1) '     #F
     +       ,' (OUI-NON) ?')                                           #F
 1042 FORMAT(/' -- VOULEZ-VOUS MODIFIER LA RAISON (OUI-NON) ?')         #F
 1050 FORMAT(' ** IL Y A SEULEMENT DEUX ',A,'S A CONSTRUIRE;'/4X,       #F
     +       'DONC ILS SERONT LES EXTREMITES DE L''INTERVALLE, C''EST-',#F
     +       'A-DIRE:'/4X,'TAU',A,'( 1) = ',E15.8,'  ET  TAU',A,'( 2) ',#F
     +       '= ',E15.8)                                                #F
 1060 FORMAT(' ** IL Y A ',I2,' ',A,'S A CONSTRUIRE:'/4X,'TAU',A,'( 1', #F
     +       '),...,TAU',A,'(',I2,')'/4X,'AVEC  TAU',A,'( 1) = ',E15.8, #F
     +       '  ET  TAU',A,'(',I2,') = ',E15.8)                         #F
 1070 FORMAT(' -- OPTION POUR LA CONSTRUCTION DE  TAU',A,'( 2),...,',   #F
     +       'TAU',A,'(',I2,') ?'/4X,'1 = EQUIDISTANTES'/               #F
     +       4X,'2 = EN PROGRESSION GEOMETRIQUE'/                       #F
     +       4X,'3 = FOURNIR A LA MAIN')                                #F
 1080 FORMAT(' ** LA SUITE CONSTRUITE EST LA SUIVANTE:')                #F
 1090 FORMAT(4X,'TAU',A,'(',I2,') = ',E15.8)                            #F
 1100 FORMAT(' -- RAISON DE LA PROGRESSION ?')                          #F
 1110 FORMAT(' %% LA RAISON NE PEUT PAS ETRE EGAL A 1 OU INFERIEURE OU',#F
     +       ' EGAL A 0')                                               #F
 1120 FORMAT(' %% REDONNER LA SUITE: ELLE N''EST PAS CROISSANTE')       #F
                                                                        #F
 2000 FORMAT(E15.8,T41,'$ ',A)                                          #F
 2010 FORMAT(I6,T41,'$ NOPI',A)                                         #F
C
      END
