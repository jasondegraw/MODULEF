      SUBROUTINE ROTAPW(M,DM)
C ********************************************************************
C BUT : CHANGER DE REPERE LA MATRICE D'ELASTICITE GENERALISEE
C       AU PIEZO
C       ECRIRE LES DONNEES MATERIAUX CORRESPONDANTES DS UN FICHIER
C ********************************************************************
      DIMENSION M(*)
      INTEGER IV1(45),IV2(45)
      CHARACTER*72 NOMFIC,OUINON*4
      DOUBLE PRECISION DM(*),D,C(9,9),TETA,PHI
      LOGICAL ITEST,ISORT
      DATA IV1/1,1,1,1,1,1,2,2,2,2,2,3,3,3,3,4,4,4,5,5,6,
     +         1,2,3,4,5,6,1,2,3,4,5,6,1,2,3,4,5,6,
     +         1,1,1,2,2,3/
      DATA IV2/1,2,3,4,5,6,2,3,4,5,6,3,4,5,6,4,5,6,5,6,6,
     +         1,1,1,1,1,1,2,2,2,2,2,2,3,3,3,3,3,3,
     +         1,2,3,2,3,3/


      IMPRIM=IINFO('I')
  10  WRITE (IMPRIM,100)
 100  FORMAT(1X,' CALCUL AVEC PERTES (OUI/NON) ? ')                     #F
C100  FORMAT(1X,' CALCUL AVEC PERTES (OUI/NON) ? ')                     #GB
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)        
      IF (ISORT) GO TO 10
      IF (ITEST) THEN
         NOTEL=101
         NB=22
      ELSE
         NOTEL=1
         NB=11
      END IF

      IAUX=0
      LAUX=NB*2
      CALL READRE(5,':AUX',IAUX,LAUX,M,NRET)

      IF (NB.EQ.11) THEN 
         WRITE(IMPRIM,200)
 200  FORMAT(1X,' ENTRER LES 11 DONNEES MATERIAUX  : ' ,/               #F
     +    1X,'  CE11,CE12,CE13,CE33,CE44,CE66  en MPa ',/               #F
     +    1X,'  e15,e31,e33   en mC / m ',/                             #F
     +    1X,'  -Es11,-Es33   en pF / m ')                              #F
C200  FORMAT(1X,' ENTRER LES 11 DONNEES MATERIAUX  : ' ,/               #GB
C    +    1X,'  CE11,CE12,CE13,CE33,CE44,CE66  en MPa ',/               #GB
C    +    1X,'  e15,e31,e33   en mC / m ',/                             #GB
C    +    1X,'  -Es11,-Es33   en pF / m ')                              #GB
      ELSE IF (NB.EQ.22) THEN 
         WRITE(IMPRIM,300)
 300  FORMAT(1X,' ENTRER LES 22 DONNEES MATERIAUX  : ' ,/               #F
     +    1X,' CE11,CE12,CE13,CE33,CE44,CE66  en MPa',/                 #F
     +    1X,' e15,e31,e33  en mC / m ',/                               #F
     +    1X,' -Es11,-Es33  en pF / m',/                                #F
     +    1X,' -CE11/Q,-CE12/Q,-CE13/Q,-CE33/Q,-CE44/Q,-CE66/Q',/       #F
     +    1X,' 0.,0.,0.,-EpsS11*TGD,-EpsS33*TGD ')                      #F
C300  FORMAT(1X,' ENTRER LES 22 DONNEES MATERIAUX  : ' ,/               #GB
C    +    1X,' CE11,CE12,CE13,CE33,CE44,CE66  en MPa',/                 #GB
C    +    1X,' e15,e31,e33  en mC / m ',/                               #GB
C    +    1X,' -Es11,-Es33  en pF / m',/                                #GB
C    +    1X,' -CE11/Q,-CE12/Q,-CE13/Q,-CE33/Q,-CE44/Q,-CE66/Q',/       #GB
C    +    1X,' 0.,0.,0.,-EpsS11*TGD,-EpsS33*TGD ')                      #GB
      END IF      

      DO 20 I=1,NB
         CALL LIBRDP(D)
         DM((IAUX-1)/2+I)=D
  20  CONTINUE

      WRITE (IMPRIM,400)
  400 FORMAT(1X,' ENTRER LES ANGLES D EULER TETA ET PHI ',/             #F
     +       1X,' POUR LA ROTATION ( ANGLES EN DEGRES) ' )              #F
C 400 FORMAT(1X,' ENTRER LES ANGLES D EULER TETA ET PHI ',/             #GB
C    +       1X,' POUR LA ROTATION ( ANGLES EN DEGRES) ' )              #GB
      CALL LIBRDP(TETA)
      CALL LIBRDP(PHI)

      WRITE (IMPRIM,500)
  500 FORMAT(1X,' ENTRER LE NOM DU FICHIER DE SORTIE')                  #F
C 500 FORMAT(1X,' ENTRER LE NOM DU FICHIER DE SORTIE')                  #GB
      CALL LIBCAR(NOMFIC)
      IADAT=0
      LDAT=45*(INT(NOTEL/100)+1)
      CALL READRE(5,':DAT',IADAT,LDAT,M,NRET)
      CALL TRUNIT(M(IADAT))
      CALL OUVRIS(M(IADAT),NOMFIC,'UNKNOWN',0)
      NFDAT=M(IADAT)

      DO 90 II=1,INT(NOTEL/100)+1
         CALL PDONVO(M(IAUX+(II-1)*NB),C,NOTEL)      
         CALL PDOCHR(C,TETA,PHI)
         DO 30 I=1,21
            WRITE(NFDAT,1000) C(IV1(I),IV2(I)),IV1(I),IV2(I)
 1000 FORMAT(1X,D15.6,T40,' $ cE(',I2,' , ',I2,')  $'  )                #F
C1000 FORMAT(1X,D15.6,T40,' $ cE(',I2,' , ',I2,')  $'  )                #GB
 30      CONTINUE
         DO 40 I=22,39
            WRITE(NFDAT,2000) C(IV1(I),IV2(I)+6),IV2(I),IV1(I) 
 2000 FORMAT(1X,D15.6,T40,' $ e(',I2,',',I2,')  $')                     #F
C2000 FORMAT(1X,D15.6,T40,' $ e(',I2,',',I2,')  $')                     #GB
 40      CONTINUE
         DO 50 I=40,45
            WRITE(NFDAT,3000) C(IV1(I)+6,IV2(I)+6),IV1(I),IV2(I) 
 3000 FORMAT(1X,D15.6,T40,' $ -EpsS(',I2,',',I2,')  $')                 #F
C3000 FORMAT(1X,D15.6,T40,' $ -EpsS(',I2,',',I2,')  $')                 #GB
 50      CONTINUE
 90   CONTINUE

      CALL TUER(':AUX',M)
      CALL TUER(':DAT',M)
      RETURN
      END              
