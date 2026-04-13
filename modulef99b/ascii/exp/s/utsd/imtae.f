      SUBROUTINE IMTAE(M,NFTAE,NITAE,IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DES TABLEAUX DE LA SD TAE , CROISSANTE AVEC IMPR
C  ---    FICHIER NFTAE ( OU MC SI 0 ) , NIVEAU NITAE
C  ...................................................................
      CHARACTER*4 NUMALP
      COMMON/IMPTAE/IMPR1
      DIMENSION M(*),NZTAE(22)
C
      IF(IMPR.EQ.0) RETURN
      IMPRIM = IINFO('I')
      IMPR1  = IMPR
C
C   ADRESSER LA SD TAE
C   ------------------
      IF(NFTAE.GE.0) GO TO 4
      WRITE (IMPRIM,100)
      STOP
    4 CONTINUE
      CALL SDREST(M,'TAE ',NFTAE,NITAE,NZTAE,22,NCTAE,ICTAE)
      IATAE0 = NZTAE(3)
      IATAE1 = NZTAE(6)
      IATAE2 = NZTAE(9)
C      IATAE3 = NZTAE(12)     OPTIM
      IATAE4 = NZTAE(15)
      IATAE5 = NZTAE(18)
      IATAE6 = NZTAE(21)
C
C  CREER LE TAB INDIC QUI INDIQUE LE TYPE DE CHAQUE TAB ASSOCIE (STANDAR
C   OU DE TYPE CONTRAINTE)
C
      LIND =M (IATAE2+2)
      CALL ADRESS(1,':IND',IAIND,LIND,M)
C
      DO 19 I=1,LIND
            M(IAIND+I-1)=0
   19 CONTINUE
C
      IF (M(IATAE2+10).NE.0)M(IAIND+M(IATAE2+10)-1)=1
      IF (M(IATAE2+11).NE.0)M(IAIND+M(IATAE2+11)-1)=1
      IF (M(IATAE2+12) .NE. 0) THEN
         NL = M(IATAE2+13)
         DO 21 I=1,NL
             M(IAIND+I-1)=1
   21    CONTINUE
      END IF
      IF (M(IATAE2+14).NE.0)M(IAIND+M(IATAE2+14)-1)=1
      IF (M(IATAE2+15).NE.0)M(IAIND+M(IATAE2+15)-1)=2
C
      IF(IMPR.LT.-4)WRITE (IMPRIM,101) (I,M(IAIND+I-1),I=1,LIND)
      IMPR1=IABS(IMPR)
C     IMPRESSION DES 4-ERS TABLEAUX
C
      CALL IMTADE(M,IMPR1,NZTAE(2))
      NTACE=M(IATAE2+2)
C
C     IMPRESSION DES TABLEAUX ASSOCIES AUX ELEMENTS
C     LES 10-ERS SEULEMENT SI IMPR1 < 10
C
      IF (IMPR1 .LE. 4 ) RETURN
      NE   = M(IATAE2)
      NCOUL = -1
      IF (M(IATAE2+9) .LT. 0) THEN
         NCOUL = 0
         LVECT = - M(IATAE2+9)
         NC    = NE/LVECT
         IREST = MOD(NE,LVECT)
         IF(IREST.NE.0) NC=NC+1
C        RECHERCHE DU TABLEAU DES COULEURS
C        ----------------------------------
         DO 7 I = 0,M(IATAE0+31)-1
          IF (M(IATAE1+I*22).EQ.ICHAR4('TA7'//NUMALP(NITAE))) THEN
             IATAE7  = M(IATAE1+I*22+1)
             NC      = M(IATAE1+I*22+2) - 1
             NCOUL   = 1
          ENDIF
 7       CONTINUE
       ELSE
         NC = NE
       END IF
       IF (IMPR .LE. 5) NC = MIN (NC,10)
       DO 1 J = 1,NC
C
C          CALCUL DE LV
C          ---------------
           IF (NCOUL .EQ. 0) THEN
                 LV = LVECT
                 NPEL = (J-1)*LV
                 IF(J .EQ. NC .AND. IREST .NE.0) LV = MIN(IREST,LV)
           ELSE IF (NCOUL .EQ. 1) THEN
                 LV   = M(IATAE7+J) - M(IATAE7+J-1)
                 NPEL = M(IATAE7+J-1)
           ELSE
                 LV   = 1
                 NPEL = J - 1
           END IF
           LV1 = LV
           IF (IMPR1 .LE. 6) THEN
               IF (NCOUL .GE. 0) THEN
                 LV1 = 1
               ELSE
                 LV1 = MIN(LV,10)
               END IF
            END IF
C           IMPRESSION DES NOS DES NOEUDS DE L ELEMENT
C           ------------------------------------------
            READ(NFTAE) LE,(M(IATAE5-1+I),I=1,LE)
            NTYE = M(IATAE5)
            NNO  = M(IATAE5+1)
                  IF(LE .EQ. 2) THEN
                    WRITE (IMPRIM,220) J,M(IATAE5)
                  ELSE
                   DO 24 II = 1,LV1
                      WRITE (IMPRIM,200) NPEL+II,NTYE,NNO,
     +                      (M(IATAE5+1+LV*(I-1)+II),I=1,NNO)
  24                CONTINUE
                  END IF
            IA1 = IATAE4-1
            DO 3 K=1,NTACE
C                IMPRESSION DES NTACE TABLEAUX ASSOCIES
                 NTY  = M(IA1+2)
                 CALL TYPMOT(NTY,NBREMO)
                 NINDI = M(IA1+3)
C
                 IF(NINDI.EQ.1) THEN
                    READ(NFTAE) LE,L1,(M(IATAE6-2+I),I=2,LE)
                 ELSE IF (NINDI .EQ. 2) THEN
                    READ(NFTAE) LE,L1,L2,(M(IATAE6-3+I),I=3,LE)
                 ELSE
                    READ(NFTAE) LE,L1,L2,L3,(M(IATAE6-4+I),I=4,LE)
                 END IF
                 NV = (LE-NINDI)/NBREMO
                 CALL ECRTAE(M(IATAE6),M(IATAE6),M(IATAE6),NV,NTY,NPEL,K
     &                       ,M(IAIND+K-1),LV)
                 IA1 = IA1+4
    3            CONTINUE
    1       CONTINUE
C
      CALL TUER(':IND',M)
C
C 200 FORMAT(/1X,78('-')/' ELEMENT : ',I6,' TYPE : ',I6,                #GB
C    &' NUMBER OF NODES  : ',I6/' THEIR NUMBERS   :',10I6,(21X,10I6))   #GB
C 220 FORMAT(/1X,78('-')/' ELEMENT : ',I6,' NDSD : ',I6)                #GB
C 100 FORMAT(' %% ERROR IMTAE : DIRECT ACCESS')                         #GB
C 101 FORMAT(6(' IND(',I2,')=',I2,3X))                                  #GB
C
  200 FORMAT(/1X,78('-')/' ELEMENT : ',I6,' TYPE : ',I6,                #F
     &' NOMBRE DE NOEUDS : ',I6/'  LEURS NUMEROS  :',((T21,6(I6,1X))))  #F
  220 FORMAT(/1X,78('-')/' ELEMENT : ',I6,' NDSD : ',I6)                #F
  100 FORMAT(' %% ERREUR IMTAE : ACCES DIRECT')                         #F
  101 FORMAT(6(' IND(',I2,')=',I2,3X))                                  #F
C
      END
