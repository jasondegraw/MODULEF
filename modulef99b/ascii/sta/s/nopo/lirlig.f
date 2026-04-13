      SUBROUTINE LIRLIG(M,NLDM,NMNOEL,NPOINT,LIGNES,INTER,LINTER,RAISON,
     +                  ICENTR,LCOU)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : LECTURE DES LIGNES DU MAILLAGE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  NLDM   : NOMBRE DE LIGNES DE MAILLAGE
C  NPOINT : NBRE DE POINTS CARACTERISTIQUES DU MAILLAGE
C  PARAMETRES RESULTATS :
C  --------------------
C  NMNOEL : NOMBRE MAXIMUM DE NOEUDS D UNE LIGNE
C  LIGNES : TABLEAU CONTENANT LA DESCRIPTION DES LIGNES :
C           NOMBRE DE NOEUDS -- LES 2 EXTREMITES -- FRONTIERE
C           NUMERO DE LA COURBE ( PROJECTION )
C  RAISON : RAISON DE LA REPARTITION DES POINTS SUR LA LIGNE
C  COORLI : TABLEAU DES COORDONNEES DES NOEUDS DES LIGNES
C  LCOU   : NOMBRE MAXIMUM DE FRONTIERES A PROJETER
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1983
C  ..................................................................
      DIMENSION M(*),LIGNES(5,*),INTER(*),RAISON(*),ICENTR(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NXX(29),IMPRE,IFILL(3)
C
C    LA BOUCLE SUR LES LIGNES
C    ------------------------
C     LECTURE ET TEST DES DONNEES DE CHAQUE LIGNE
      LCOU = 0
      IF ( LINTER .LT. NLDM ) THEN
         WRITE(IMPRIM,100)
         STOP
      END IF
      DO 1 NL=1,NLDM
         LIGNES(1,NL) = 0
         RAISON(NL)   = 1.
         INTER(NL)    = 0
         ICENTR(NL)   = 0
    1 CONTINUE
      IAINT  = NLDM + 1
      IERR   = 0
      NMNOEL = 0
      DO 10 NL=1,NLDM
         CALL LECTU5(1,NOLIG,NOELIG,NEXTR1,NEXTR2,NOREFL)
         CALL LIBENT(NFFRON)
         IF ( NFFRON .GT. 0 ) LCOU = MAX(LCOU,NOREFL)
         CALL LIBRSP(RAISOM)
         IF ( NFFRON .EQ. - 2 ) THEN
            ICENTR(NOLIG) = 0
         ELSE IF ( NFFRON .EQ. - 3 ) THEN
            CALL LIBENT(ICENTR(NOLIG))
         END IF
C
         IF( NOLIG.GT.0 .AND. NOLIG.LE.NLDM) GOTO 2
         IERR = 1
         WRITE (IMPRIM,300) NOLIG
    2    IF(NOELIG.GE.2) GOTO 3
         IERR = 1
         WRITE (IMPRIM,400) NOELIG
    3    IF(NEXTR1.GT.0 .AND. NEXTR1.LE.NPOINT .AND.
     +      NEXTR2.GT.0 .AND. NEXTR2.LE.NPOINT) GOTO 4
         IERR = 1
         WRITE (IMPRIM,500) NEXTR1,NEXTR2,NPOINT
    4    IF ( RAISOM .LE. 0 ) THEN
            IF ( NFFRON .NE. -1) THEN
               IERR = 1
               WRITE (IMPRIM,800) RAISOM
            END IF
         END IF
C
         IF ( IERR .GT. 0 ) GOTO 9
         NMNOEL = MAX(NMNOEL,NOELIG)
         LIGNES(1,NOLIG) = NOELIG
         LIGNES(2,NOLIG) = NEXTR1
         LIGNES(3,NOLIG) = NEXTR2
         LIGNES(4,NOLIG) = NOREFL
         LIGNES(5,NOLIG) = NFFRON
         RAISON(NOLIG)   = RAISOM
    9    CONTINUE
         NC=NOELIG-2
         IF(NFFRON.NE.-1 .OR. NC.LE.0) GOTO 10
         INTER(NOLIG) = IAINT
         LNEC = IAINT + NC - 1
         IF ( LINTER .LT. LNEC ) THEN
            WRITE(IMPRIM,100)
            STOP
         END IF
         CALL LECTUT(1,INTER(IAINT),NC)
         IAINT = IAINT + NC
   10 CONTINUE
      LINTER = IAINT - 1
      IF ( IERR .GT. 0 ) STOP
C
C    TOUTES LES LIGNES ONT-ELLES ETE LUES?
C    -------------------------------------
      DO 11 NL=1,NLDM
         IF( LIGNES(1,NL) .GT. 0 ) GOTO 11
         IERR = 1
         WRITE (IMPRIM,900) NL
   11 CONTINUE
      IF ( IERR .GT. 0 ) STOP
C
C 100 FORMAT(' %% ERROR LIRLIG : ARRAY M TOO SMALL')                    #GB
C 300 FORMAT(' %% ERROR LIRLIG : LINE NUMBER ERRONOUS :',I6/)           #GB
C 400 FORMAT(' %% ERROR LIRLIG : NUMBER OF NODES ON LINE :',I6,         #GB
C    +'<2'/)                                                            #GB
C 500 FORMAT(' %% ERROR LIRLIG : THE END-POINTS ',2I6,' < 0 OU > NPOINT #GB
C    + :',I6/)                                                          #GB
C 800 FORMAT(' %% ERROR LIRLIG : RATIO : ',G15.6,' < 0'/)               #GB
C 900 FORMAT(' %% ERROR LIRLIG : THE LINE',I6,'DOES NOT EXIST'/)        #GB
C
  100 FORMAT(' %% ERREUR LIRLIG : TABLEAU M TROP COURT')                #F
  300 FORMAT(' %% ERREUR LIRLIG : NUMERO DE LIGNE ERRONE :',I6/)        #F
  400 FORMAT(' %% ERREUR LIRLIG : LE NOMBRE DE NOEUDS DE LA LIGNE :',I6,#F
     +'<2'/)                                                            #F
  500 FORMAT(' %% ERREUR LIRLIG : LES EXTREMITES ',2I6,' < 0 OU > NPOINT#F
     + :',I6/)                                                          #F
  800 FORMAT(' %% ERREUR LIRLIG : RAISON : ',G15.6,' < 0'/)             #F
  900 FORMAT(' %% ERREUR LIRLIG : LA LIGNE',I6,' N''EXISTE PAS'/)       #F
C
      END
