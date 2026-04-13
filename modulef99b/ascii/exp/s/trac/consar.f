      SUBROUTINE CONSAR(NE,NP,NCOPNP,NELE,NOP5,MAIC,CRITER,TARET,LONG,
     +                  LARET,KFLAG,TYPESD)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CONSTRUIRE LES ARETES D'UN MAILLAGE PROVENANT D'UNE S.D NOPO
C  ---   OU D'UNE S.D MAIL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN  : NE,NP,NCOPNP,LONG ( NOTATIONS CANONIQUES )
C  --   NOP5   : TABLEAU NOP5 SI S.D NOPO , MAIL SI S.D MAIL
C       TYPESD : TYPE DE LA S.D A EXPLOITER
C       MAIC   : TABLEAU C DE LA S.D MAIL (TYPESD = MAIL), INUTILE SINON
C  OUT : TARET,LARET,KFLAG :
C  ---   LARET : NOMBRE D'ARETES
C      TARET(4,LARET) : 1,I : EXTREMITE 1 DE L'ARETE I
C                       2,I : EXTREMITE 2
C                       3,I : REFERENCE
C            (CAS 2D)   4,I : 0 ARETE DU CONTOUR NON REFERENCEE
C                             1 IDEM REFERENCEE
C                             2 ARETE INTERNE NON REFERENCEE
C                             3 IDEM REFERENCEE
C      KFLAG(1:NP)  : 1 LE POINT I EST SUR LE CONTOUR ( CAS 2D ) 0 SINON
C      NELE  : SI S.D MAIL : NOMBRE DE TRIANGLES ...
C  AUXILIAIRE : CRITER(LONG)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE  B.MULLER INRIA 1986
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  MODIFICATION : D LEMOINE  UTC  1992 ( MISE A JOUR POUR Q12 )
C  ...................................................................
      DIMENSION NOP5(*),MAIC(*),IFARET(2,12,2:9),NOPO(20),NELE(9)
      INTEGER CRITER(LONG,2),TARET(4,LONG),KFLAG(NP)
      CHARACTER*4 TYPESD
C     ---  IFARET : EXTREMITES DES ARETES ( SEGMENT , TRIANGLE ... )
      DATA IFARET/ 1, 2,  22*0,
     +             1, 2,  2, 3,  3, 1, 18*0,
     +             1, 2,  2, 3,  3, 4,  4, 1, 16*0,
     +             1, 2,  2, 3,  3, 1,  1, 4,  2, 4,  3, 4, 12*0,
     +             1, 2,  2, 3,  3, 1,  1, 4,  2, 5,  3, 6,  4, 5,
     +             5, 6,  6, 4, 6*0,
     +             1, 2,  2, 3,  3, 4,  4, 1,  1, 5,  2, 6,  3, 7,
     +             4, 8,  5, 6,  6, 7,  7, 8,  8, 5,
     +             24*0,
     +             1, 2,  2, 3,  20*0/
  200 FORMAT(' %% ERREUR CONSAR : TAILLE DE M INSUFFISANTE ')
  300 FORMAT(' %% ERREUR CONSAR : TYPE DE S.D. NON TRAITE : ',A4)
 1000 FORMAT(' %% WARNING CONSAR : MAILLAGE INCORRECT LES ARETES ',
     +          '    D''EXTREMITES CI DESSOUS SONT SUSPECTES',/(I9,I9))
 1001 FORMAT(' LA REFERENCE 100 EST AFFECTEES A CES ARETES ')
      IMPRIM = IINFO('I')
      NCODE = NP + 1
      IARET = 0
      IA = 1
      DO 10 I=1,7
         NELE(I) = 0
   10 CONTINUE
      DO 2 I=1,NE
C        ---   CAS D'UNE S.D NOPO   ---
         IF ( TYPESD .EQ. 'NOPO' ) THEN
            CALL CLNOIA(NCOPNP,NOP5,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
            NARET = NBAREG(NCGE)
         ELSE IF ( TYPESD .EQ. 'MAIL' ) THEN
            NTYE = NOP5( IA + 1 )
            NCGE = MAIC( NTYE )
            NELE( NCGE ) = NELE( NCGE ) + 1
            CALL CLMAIA(NCOPNP,NOP5,MAIC,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
            NARET = NBAREG(NCGE)
C
C          ETUDE DU CAS COURBE CAS OU LE NOMBRE DE POINT EST DIFFERENT
C          DU NOMBRE DE SOMMET
C
           NBSOM = NBSOME(NCGE)
           IF (NPO .GT. NBSOM) THEN
C
C          ETUDE DU CAS COURBE CAS OU LE NOMBRE DE POINT EST DIFFERENT
C          DU NOMBRE DE SOMMET
C
             CALL CONSAC(TARET,CRITER,IARET,NOPO,NPO,NCGE,NOP5,IAR
     +                   ,NCODE,LONG)
             IF ( IARET .GT. LONG ) THEN
               WRITE (IMPRIM,200)
               STOP
             END IF
             NARET = 0
           ENDIF
         ELSE
            WRITE(IMPRIM,300) TYPESD
         END IF
C        ---   LES ARETES :
         DO 1 J=1,NARET
            NS1 = IFARET(1,J,NCGE)
            NS2 = IFARET(2,J,NCGE)
            IARET = IARET + 1
            IF ( IARET .GT. LONG ) THEN
               WRITE (IMPRIM,200)
               STOP
            END IF
            NS1 = NOPO(NS1)
            NS2 = NOPO(NS2)
            IF ( IAR .EQ. 0 ) THEN
               NREFS = 0
            ELSE
               NREFS = NOP5(IAR+J-1)
            END IF
            TARET(1,IARET) = NS1
            TARET(2,IARET) = NS2
            TARET(3,IARET) = NREFS
            CRITER(IARET,1) = MIN(NS1,NS2) + NCODE * MAX(NS1,NS2)
            CRITER(IARET,2) = 1
    1    CONTINUE
    2 CONTINUE
      IARET1 = IARET
C  -------------------------------------------------------------------
C  ---              LES ARETES COMMUNES                            ---
C  -------------------------------------------------------------------
C     ---    TRIER CRITER ET ELIMINER LES DOUBLES DE TARET   ---
      DO 3 I=1,NP
         KFLAG(I) = 0
    3 CONTINUE
      IF ( IARET1 .GT. 1 ) THEN
         CALL TRIREC(CRITER,TARET,IARET1,LONG)
         JDEB = 1
    9    CONTINUE
         J = JDEB
         IF (JDEB .GT. IARET1-1) GOTO 90
           ICON = 1
           NCO1 = CRITER(J,1)
           DO 7 J1 = J+1 , IARET1
              NCO2 = CRITER(J1,1)
              IF ( NCO1 .EQ. NCO2 ) THEN
                 CRITER(J1,1) = 0
                 ICON = ICON + 1
              ELSE
                GOTO 8
              END IF
    7      CONTINUE
    8    CONTINUE
         CRITER(J,2) = CRITER(J,2)*ICON
         JDEB = JDEB + ICON
         GOTO 9
   90 CONTINUE
      END IF
      IARET = 0
      JDEB = 1
   12 CONTINUE
      J = JDEB
      IF (JDEB .GT. IARET1) GOTO 5
      IF ( CRITER(J,1) .NE. 0 ) THEN
          IARET = IARET + 1
          IF (CRITER(J,2) .EQ. 1) THEN
              JDEB = JDEB +1
              NS1   = TARET(1,J)
              NS2   = TARET(2,J)
              TARET(1,IARET) = NS1
              TARET(2,IARET) = NS2
              NREFS = TARET(3,J)
              TARET(3,IARET) = NREFS
              TARET(4,IARET) = 1
             IF (NREFS .EQ. 0)  TARET(4,IARET) = 0
          ELSE IF (CRITER(J,2) .EQ. 2) THEN
C            ELIMINATION D'UNE ARETE ENTRE DEUX POINTS
              JDEB = JDEB + 2
              NS1   = TARET(1,J)
              NS2   = TARET(2,J)
              TARET(1,IARET) = NS1
              TARET(2,IARET) = NS2
              NREFS = TARET(3,J)
              TARET(3,IARET) = NREFS
              TARET(4,IARET) = 3
              IF (NREFS .EQ. 0)  TARET(4,IARET) = 2
          ELSE IF (CRITER(J,2) .EQ. -2) THEN
              JDEB = JDEB + 2
C         IL FAUT SAUVER LES DEUX ARETES FRONTIERES
              DO 20 K = 0 ,1
               IARET = IARET + K
               NS1   = TARET(1,J+K)
               NS2   = TARET(2,J+K)
               TARET(1,IARET) = NS1
               TARET(2,IARET) = NS2
               NREFS = TARET(3,J+K)
               TARET(3,IARET) = NREFS
               TARET(4,IARET) = 1
               IF (NREFS .EQ. 0)  TARET(4,IARET) = 0
   20         CONTINUE
           ELSE IF (CRITER(J,2) .EQ. -3 .OR. CRITER(J,2) .EQ. 3) THEN
C     IL FAUT SAUVER LES ARETES NEGATIVES
                JDEB = JDEB +3
                IF (CRITER(J,2) .EQ. 3) THEN
C     LA PREMIERE ARETE EST POSITIVE
                 DO 11 K = 0 , 1
                  IARET = IARET + K
                  NS1   = TARET(1,J+K+1)
                  NS2   = TARET(2,J+K+1)
                  TARET(1,IARET) = NS1
                  TARET(2,IARET) = NS2
                  NREFS = TARET(3,J+K+1)
                  TARET(3,IARET) = NREFS
                  TARET(4,IARET) = 3
                  IF (NREFS .EQ. 0)  TARET(4,IARET) = 2
   11         CONTINUE
             ELSE IF (CRITER(J,2) .EQ. -3) THEN
C      ON SAUVE LA PREMIERE ARETE
                  NS1   = TARET(1,J)
                  NS2   = TARET(2,J)
                  TARET(1,IARET) = NS1
                  TARET(2,IARET) = NS2
                  NREFS = TARET(3,J)
                  TARET(3,IARET) = NREFS
                  TARET(4,IARET) = 3
                  IF (NREFS .EQ. 0)  TARET(4,IARET) = 2
                  IF (CRITER(J+1,2) .GT. 0) GO TO 23
C      SI LA SECONDE ARETE EST NEGATIVE, ON LA SAUVE
                  IARET = IARET + 1
                  NS1   = TARET(1,J+1)
                  NS2   = TARET(2,J+1)
                  TARET(1,IARET) = NS1
                  TARET(2,IARET) = NS2
                  NREFS = TARET(3,J+1)
                  TARET(3,IARET) = NREFS
                  TARET(4,IARET) = 3
                 IF (NREFS .EQ. 0)  TARET(4,IARET) = 2
   23             IF (CRITER(J+2,2) .GT. 0) GO TO 24
C      SI LA TROISIEME ARETE EST NEGATIVE, ON LA SAUVE
                  IARET = IARET + 1
                  NS1   = TARET(1,J+2)
                  NS2   = TARET(2,J+2)
                  TARET(1,IARET) = NS1
                  TARET(2,IARET) = NS2
                  NREFS = TARET(3,J+2)
                  TARET(3,IARET) = NREFS
                  TARET(4,IARET) = 3
                 IF (NREFS .EQ. 0)  TARET(4,IARET) = 2
   24            CONTINUE
             ENDIF
        ELSE IF (CRITER(J,2) .EQ. -4) THEN
C          IL FAUT GARDER 2 ARETES SUR LES 4
                  JDEB = JDEB + 4
                  NS1   = TARET(1,J)
                  NS2   = TARET(2,J)
                  TARET(1,IARET) = NS1
                  TARET(2,IARET) = NS2
                  NREFS = TARET(3,J)
                  TARET(3,IARET) = NREFS
                  TARET(4,IARET) = 3
                 IF (NREFS .EQ. 0)  TARET(4,IARET) = 2
C-----------
C     RECHERCHE DE LA DEUXIEME ARETE
C
                  K = 0
   15             K = K + 1
                  NS3 = TARET(1,J+K)
                  NS4 = TARET(2,J+K)
C-----------
C     CETTE ARETE EST-ELLE IDENTIQUE A LA PREMIERE ?
C     SI OUI PRENDRE LA SUIVANTE
C
                  IF (MIN(NS1,NS2).EQ.MIN(NS3,NS4) .AND.
     +                MAX(NS1,NS2).EQ.MAX(NS3,NS4)) GO TO 15
                  IARET = IARET + 1
                  TARET(1,IARET) = NS3
                  TARET(2,IARET) = NS4
                  NREFS = TARET(3,J+K)
                  TARET(3,IARET) = NREFS
                  TARET(4,IARET) = 3
                 IF (NREFS .EQ. 0)  TARET(4,IARET) = 2
        ELSE IF (CRITER(J,2) .EQ. -6) THEN
C-----------
C          IL FAUT GARDER 3 ARETES SUR LES 6
C
                  JDEB = JDEB + 6
                  NS1   = TARET(1,J)
                  NS2   = TARET(2,J)
                  TARET(1,IARET) = NS1
                  TARET(2,IARET) = NS2
                  NREFS = TARET(3,J)
                  TARET(3,IARET) = NREFS
                  TARET(4,IARET) = 3
                 IF (NREFS .EQ. 0)  TARET(4,IARET) = 2
C-----------
C     RECHERCHE DES ARETES SUIVANTES
C
                  K = 0
   16             K = K + 1
                  NS3 = TARET(1,J+K)
                  NS4 = TARET(2,J+K)
C-----------
C     CETTE ARETE EST-ELLE IDENTIQUE A LA PREMIERE ?
C     SI OUI PRENDRE LA SUIVANTE
C
                  IF (MIN(NS1,NS2).EQ.MIN(NS3,NS4) .AND.
     +                MAX(NS1,NS2).EQ.MAX(NS3,NS4)) GO TO 16
                  IARET = IARET + 1
                  TARET(1,IARET) = NS3
                  TARET(2,IARET) = NS4
                  NREFS = TARET(3,J+K)
                  TARET(3,IARET) = NREFS
                  TARET(4,IARET) = 3
                 IF (NREFS .EQ. 0)  TARET(4,IARET) = 2
                  K = 1
   17             K = K + 1
                  NS5 = TARET(1,J+K)
                  NS6 = TARET(2,J+K)
C-----------
C     CETTE ARETE EST-ELLE IDENTIQUE AUX 2 PREMIERES ?
C     SI OUI PRENDRE LA SUIVANTE
C
                  IF (MIN(NS5,NS6).EQ.MIN(NS1,NS2) .AND.
     +                MAX(NS5,NS6).EQ.MAX(NS1,NS2)) GO TO 17
                  IF (MIN(NS5,NS6).EQ.MIN(NS3,NS4) .AND.
     +                MAX(NS5,NS6).EQ.MAX(NS3,NS4)) GO TO 17
                  IARET = IARET + 1
                  TARET(1,IARET) = NS5
                  TARET(2,IARET) = NS6
                  NREFS = TARET(3,J+K)
                  TARET(3,IARET) = NREFS
                  TARET(4,IARET) = 3
                 IF (NREFS .EQ. 0)  TARET(4,IARET) = 2
        ELSE
                  WRITE(IMPRIM,1000) (TARET(1,J+(IER-1)) ,
     +                TARET(2,J+(IER-1)),  IER = 1 ,ABS(CRITER(J,2)))
                  WRITE(IMPRIM,1001)
C               ON CONSERVE TOUTES LES ARETES
                  JDEB = JDEB + ABS(CRITER(J,2))
                  DO 25 IER = 1 ,ABS(CRITER(J,2))
                    TARET(1,IARET) = TARET(1,J+IER-1)
                    TARET(2,IARET) = TARET(2,J+IER-1)
                    TARET(4,IARET) = 3
                    TARET(3,IARET) = 100
                    IARET = IARET + 1
   25             CONTINUE
                  IARET = IARET - 1
         ENDIF
        ENDIF
        GOTO 12
    5 CONTINUE
      LARET = IARET
C       ---   POINTER LES POINTS FRONTIERES :
      DO 6 I=1,LARET
         IF ( TARET(4,I) .EQ. 0  .OR.  TARET(4,I) .EQ. 1 ) THEN
            NS1 = TARET(1,I)
            NS2 = TARET(2,I)
            KFLAG(NS1) = 1
            KFLAG(NS2) = 1
         END IF
    6 CONTINUE
      END
