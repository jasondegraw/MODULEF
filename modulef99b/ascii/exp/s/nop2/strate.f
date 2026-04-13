        SUBROUTINE STRATE(PT,POIDS,NSIMP,NVOIS,INI,
     +     IARITH,BETA,NE,NP,NPDATA,NEMAX,NPMAX,SORTIE,
     +     ILIST,TETE,IBLOC,LINK,NA,TABAR,NP2,CODEAR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CREATION DES POINTS INTERNES
C  ---   DE L'ELEMENT  INI A L'ELEMENT NE
C        IARITH : PROGRESSION (1 = ARITH, 0 = GEOM )
C        BETA   :  PROPAGATION  ( 1 = NEUTRE, > 1 GROSSIER, < 1  FIN )
C        OUT : SORTIE ET ILIST ( CF TETHB2  )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. G. INRIA 1991
C  ...................................................................
      REAL PT(2,NPMAX),POIDS(NPMAX)
      INTEGER NSIMP(3,NEMAX),NVOIS(3,NEMAX)
      INTEGER NA, NP2, TABAR(2,NA),CODEAR(NP2)
C
      INTEGER MB(3),FLAG(3),NBAR(3),IPOID(3)
      INTEGER TETE(0:IBLOC,0:IBLOC),LINK(NPMAX),PERMU(2,3),NUM(2)
      REAL WEIGHT(3),COTE(2,3),A(2,3),C(3)
      CHARACTER*6 SORTIE
      INTEGER PEAUAS
      EXTERNAL PEAUAS
      DATA PERMU / 2,3,  1,3,  1,2/
  100 FORMAT(A)
C
C      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('IMPRIMANTE')
      SORTIE = 'RIEN  '
C
    1 CONTINUE
C     ---   FIN DE BOUCLE                ---
      IF ( INI .GT. NE ) THEN
         SORTIE = 'FIN   '
         RETURN
      END IF
C     ---   ELEMENT DETRUIT              ---
      IF ( NSIMP(1,INI) .LE. 0 ) THEN
         INI = INI + 1
         GO TO 1
      END IF
C
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     ++++++++++++              ELEMENT INI               ++++++++++++
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DO 2 J=1,3
         FLAG(J) = 1
         MB(J)  = NSIMP(J,INI)
         WEIGHT(J) = POIDS(MB(J))
    2 CONTINUE
C     ------------------------------------------------------------
C     ------   GENERER UNE VAGUE DE POINTS SUR LES ARETES   ------
C     ------------------------------------------------------------
      NPINIT = NP
C     ------   EVALUATION DES ARETES :
      DO 4 J=1,3
         DO 3 K=1,2
    3       A(K,J)=PT(K,MB(J))
    4 CONTINUE
      COTE(1,1) =  A(1,3) - A(1,2)
      COTE(2,1) =  A(2,3) - A(2,2)
      COTE(1,2) =  A(1,3) - A(1,1)
      COTE(2,2) =  A(2,3) - A(2,1)
      COTE(1,3) =  A(1,2) - A(1,1)
      COTE(2,3) =  A(2,2) - A(2,1)
      C(1) = COTE(1,1)**2 + COTE(2,1)**2
      C(2) = COTE(1,2)**2 + COTE(2,2)**2
      C(3) = COTE(1,3)**2 + COTE(2,3)**2
      DO 5 J=1,3
         C(J) = SQRT( C(J) )
    5 CONTINUE
C
      IGR = 0
      IF ( C(1) .GE. C(2)  .AND. C(1) .GE. C(3) ) THEN
         IGR = 1
      ELSE IF ( C(2) .GE. C(1)  .AND. C(2) .GE. C(3) ) THEN
         IGR = 2
      ELSE IF ( C(3) .GE. C(1)  .AND. C(3) .GE. C(2) ) THEN
         IGR = 3
      END IF
C     ------   TROUVER NB :
      IF ( IARITH .EQ. 1 ) THEN
C        ------------------------
C        ------    ARITHMETIQUE :
C        ------------------------
         DO 6 I = 1,3
            H0 = WEIGHT(PERMU(1,I))
            HN = WEIGHT(PERMU(2,I))
            IF ( C(I) .GE. H0 + HN ) THEN
               XVN  = -1. + ( 2. * C(I) ) / ( H0 + HN )
               NBAR(I)   = MAX(NINT(XVN),1)
            ELSE
               NBAR(I) = 0
            END IF
    6    CONTINUE
C
         IF ( NBAR(1) .EQ. NBAR(2)  .AND. NBAR(2) .EQ. NBAR(3) ) THEN
            NB = NBAR(1)
            IF ( NB .EQ. 0 ) GO TO 20
            ISO = 0
         ELSE
            NB1 = MAX(NBAR(1),NBAR(2),NBAR(3))
            NB2 = MIN(NBAR(1),NBAR(2),NBAR(3))
            INT1 = NB1 * ( NB1 - 1 ) / 2
            INT2 = NB1 * NB2
            IF ( INT1 .LE. INT2 ) THEN
               ISO = 0
               NB  = NB1
               NBAR(1) = NB
               NBAR(2) = NB
               NBAR(3) = NB
               GO TO 70
            END IF
            IF ( NB2 .EQ. NBAR(1) ) THEN
               IGR = 1
               NBAR(2) = NB1
               NBAR(3) = NB1
               ISO = 1
            ELSE IF ( NB2 .EQ. NBAR(2) ) THEN
               IGR = 1
               NBAR(1) = NB1
               NBAR(3) = NB1
               ISO = 2
            ELSE IF ( NB2 .EQ. NBAR(3) ) THEN
               IGR = 1
               NBAR(1) = NB1
               NBAR(2) = NB1
               ISO = 3
            END IF
         END IF
   70    CONTINUE
C        -----------------------------
C        ------    POINTS DES ARETES :
C        -----------------------------
C        A) ARETES FRONTIERES
         DO 7 I=1,3
            IVOIS = NVOIS(I,INI)
            ISOM  = NSIMP(1,IVOIS)
            IF ( ISOM .LE. 0 ) THEN
               FLAG(I) = 0
            ELSE
C
C     CAS ARETE INTERNE
C
               NUM(1) = NSIMP(PERMU(1,I),INI)
               NUM(2) = NSIMP(PERMU(2,I),INI)
               IF ( NUM(1)+NUM(2) .LE. NP2 ) THEN
                  IF( PEAUAS(TABAR,NA,CODEAR,NP2,NUM) .NE. 0 ) FLAG(I)=0
               END IF
            END IF 
            IPOID(I) = 1
            IF ( BETA .EQ. 1. ) IPOID(I) = 0
    7    CONTINUE
C        B) ADRESSAGE DANS PT ET DISPONIBLE:
            IA4 = NPMAX
            IF ( FLAG(1) .NE. 0 ) THEN
               IA1 = NP + 1
               NP = NP + NBAR(1)
            ELSE
               IA1 = IA4 - 2 * NBAR(1)
               IA4 = IA1 - 1
               IPOID(1) = 0
            END IF
            IF ( FLAG(2) .NE. 0 ) THEN
               IA2 = NP + 1
               NP = NP + NBAR(2)
            ELSE
               IA2 = IA4 - 2 * NBAR(2)
               IA4 = IA2 - 1
               IPOID(2) = 0
            END IF
            IF ( FLAG(3) .NE. 0 ) THEN
               IA3 = NP + 1
               NP = NP + NBAR(3)
            ELSE
               IA3 = IA4 - 2 * NBAR(3)
               IA4 = IA3 - 1
               IPOID(3) = 0
            END IF
            IDISPO = IA4 - 1
            IF ( IDISPO .LE. NP ) THEN
               WRITE (IMPRIM,100) ' %% STRATE : PLUS DE PLACE (1)'
               RETURN
            END IF
C        C) CALCUL :
         IF ( IGR .EQ. 1 ) THEN
            IS = 1
            CALL ARITHM(PT(1,IA1),PT,MB(2),MB(3),WEIGHT(2),WEIGHT(3),
     +           NBAR(1),IS,COTE(1,1),C(1),IPOID(1),BETA,POIDS(IA1))
            CALL ARITHM(PT(1,IA2),PT,MB(1),MB(3),WEIGHT(1),WEIGHT(3),
     +           NBAR(2),IS,COTE(1,2),C(2),IPOID(2),BETA,POIDS(IA2))
            CALL ARITHM(PT(1,IA3),PT,MB(1),MB(2),WEIGHT(1),WEIGHT(2),
     +           NBAR(3),IS,COTE(1,3),C(3),IPOID(3),BETA,POIDS(IA3))
         ELSE IF ( IGR .EQ. 2 ) THEN
            IS = 1
            CALL ARITHM(PT(1,IA1),PT,MB(2),MB(3),WEIGHT(2),WEIGHT(3),
     +           NBAR(1),IS,COTE(1,1),C(1),IPOID(1),BETA,POIDS(IA1))
            IS = -1
            CALL ARITHM(PT(1,IA2),PT,MB(3),MB(1),WEIGHT(3),WEIGHT(1),
     +           NBAR(2),IS,COTE(1,2),C(2),IPOID(2),BETA,POIDS(IA2))
            CALL ARITHM(PT(1,IA3),PT,MB(2),MB(1),WEIGHT(2),WEIGHT(1),
     +           NBAR(3),IS,COTE(1,3),C(3),IPOID(3),BETA,POIDS(IA3))
         ELSE
            IS = -1
            CALL ARITHM(PT(1,IA1),PT,MB(3),MB(2),WEIGHT(3),WEIGHT(2),
     +           NBAR(1),IS,COTE(1,1),C(1),IPOID(1),BETA,POIDS(IA1))
            CALL ARITHM(PT(1,IA2),PT,MB(3),MB(1),WEIGHT(3),WEIGHT(1),
     +           NBAR(2),IS,COTE(1,2),C(2),IPOID(2),BETA,POIDS(IA2))
            IS = 1
            CALL ARITHM(PT(1,IA3),PT,MB(1),MB(2),WEIGHT(1),WEIGHT(2),
     +           NBAR(3),IS,COTE(1,3),C(3),IPOID(3),BETA,POIDS(IA3))
         END IF
      ELSE
C        ------------------------
C        ------    GEOMETRIQUE :
C        ------------------------
         DO 8 I = 1,3
            H0 = WEIGHT(PERMU(1,I))
            HN = WEIGHT(PERMU(2,I))
            IF ( C(I) .GE. H0 + HN ) THEN
               IF (ABS((H0 - HN) / (C(I) + H0)) .LE. 1.E-03 ) THEN
                  XVN = C(I) / H0   - 1
               ELSE
                  XVN  = ( LOG(HN) - LOG(H0) ) / ( LOG( C(I) + HN )
     +                 - LOG( C(I) + H0 ) )  - 2
               END IF
               NBAR(I)   = MAX(NINT(XVN),1)
            ELSE
               NBAR(I) = 0
            END IF
    8    CONTINUE
C
         IF ( NBAR(1) .EQ. NBAR(2)  .AND. NBAR(2) .EQ. NBAR(3) ) THEN
            NB = NBAR(1)
            IF ( NB .EQ. 0 ) GO TO 20
            ISO = 0
         ELSE
            NB1 = MAX(NBAR(1),NBAR(2),NBAR(3))
            NB2 = MIN(NBAR(1),NBAR(2),NBAR(3))
            INT1 = NB1 * ( NB1 - 1 ) / 2
            INT2 = NB1 * NB2
            IF ( INT1 .LE. INT2 ) THEN
               ISO = 0
               NB  = NB1
               NBAR(1) = NB
               NBAR(2) = NB
               NBAR(3) = NB
               GO TO 80
            END IF
            IF ( NB2 .EQ. NBAR(1) ) THEN
               IGR = 1
               NBAR(2) = NB1
               NBAR(3) = NB1
               ISO = 1
            ELSE IF ( NB2 .EQ. NBAR(2) ) THEN
               IGR = 1
               NBAR(1) = NB1
               NBAR(3) = NB1
               ISO = 2
            ELSE IF ( NB2 .EQ. NBAR(3) ) THEN
               IGR = 1
               NBAR(1) = NB1
               NBAR(2) = NB1
               ISO = 3
            END IF
         END IF
   80    CONTINUE
C        -----------------------------
C        ------    POINTS DES ARETES :
C        -----------------------------
C        A) ARETES FRONTIERES
         DO 9 I=1,3
            IVOIS = NVOIS(I,INI)
            ISOM  = NSIMP(1,IVOIS)
            IF ( ISOM .LE. 0 ) THEN
               FLAG(I) = 0
            ELSE
C
C     CAS ARETE INTERNE
C
               NUM(1) = NSIMP(PERMU(1,I),INI)
               NUM(2) = NSIMP(PERMU(2,I),INI)
               IF ( NUM(1)+ NUM(2) .LE. NP2 ) THEN
                  IF( PEAUAS(TABAR,NA,CODEAR,NP2,NUM) .NE. 0 ) FLAG(I)=0
               END IF
            END IF 
            IPOID(I) = 1
            IF ( BETA .EQ. 1. ) IPOID(I) = 0
    9    CONTINUE
C        B) ADRESSAGE DANS PT ET DISPONIBLE:
            IA4 = NPMAX
            IF ( FLAG(1) .NE. 0 ) THEN
               IA1 = NP + 1
               NP = NP + NBAR(1)
            ELSE
               IA1 = IA4 - 2 * NBAR(1)
               IA4 = IA1 - 1
               IPOID(1) = 0
            END IF
            IF ( FLAG(2) .NE. 0 ) THEN
               IA2 = NP + 1
               NP = NP + NBAR(2)
            ELSE
               IA2 = IA4 - 2 * NBAR(2)
               IA4 = IA2 - 1
               IPOID(2) = 0
            END IF
            IF ( FLAG(3) .NE. 0 ) THEN
               IA3 = NP + 1
               NP = NP + NBAR(3)
            ELSE
               IA3 = IA4 - 2 * NBAR(3)
               IA4 = IA3 - 1
               IPOID(3) = 0
            END IF
            IDISPO = IA4 - 1
            IF ( IDISPO .LE. NP ) THEN
               WRITE (IMPRIM,100) ' %% STRATE : PLUS DE PLACE (2)'
               RETURN
            END IF
C        C) CALCUL :
         IF ( IGR .EQ. 1 ) THEN
            IS = 1
            CALL GEOMET(PT(1,IA1),PT,MB(2),MB(3),WEIGHT(2),WEIGHT(3),
     +           NBAR(1),IS,COTE(1,1),C(1),IPOID(1),BETA,POIDS(IA1))
            CALL GEOMET(PT(1,IA2),PT,MB(1),MB(3),WEIGHT(1),WEIGHT(3),
     +           NBAR(2),IS,COTE(1,2),C(2),IPOID(2),BETA,POIDS(IA2))
            CALL GEOMET(PT(1,IA3),PT,MB(1),MB(2),WEIGHT(1),WEIGHT(2),
     +           NBAR(3),IS,COTE(1,3),C(3),IPOID(3),BETA,POIDS(IA3))
         ELSE IF ( IGR .EQ. 2 ) THEN
            IS = 1
            CALL GEOMET(PT(1,IA1),PT,MB(2),MB(3),WEIGHT(2),WEIGHT(3),
     +           NBAR(1),IS,COTE(1,1),C(1),IPOID(1),BETA,POIDS(IA1))
            IS = -1
            CALL GEOMET(PT(1,IA2),PT,MB(3),MB(1),WEIGHT(3),WEIGHT(1),
     +           NBAR(2),IS,COTE(1,2),C(2),IPOID(2),BETA,POIDS(IA2))
            CALL GEOMET(PT(1,IA3),PT,MB(2),MB(1),WEIGHT(2),WEIGHT(1),
     +           NBAR(3),IS,COTE(1,3),C(3),IPOID(3),BETA,POIDS(IA3))
         ELSE
            IS = -1
            CALL GEOMET(PT(1,IA1),PT,MB(3),MB(2),WEIGHT(3),WEIGHT(2),
     +           NBAR(1),IS,COTE(1,1),C(1),IPOID(1),BETA,POIDS(IA1))
            CALL GEOMET(PT(1,IA2),PT,MB(3),MB(1),WEIGHT(3),WEIGHT(1),
     +           NBAR(2),IS,COTE(1,2),C(2),IPOID(2),BETA,POIDS(IA2))
            IS = 1
            CALL GEOMET(PT(1,IA3),PT,MB(1),MB(2),WEIGHT(1),WEIGHT(2),
     +           NBAR(3),IS,COTE(1,3),C(3),IPOID(3),BETA,POIDS(IA3))
         END IF
      END IF
C     ------------------------------------------------------------
C     ------   GENERER LES POINTS INTERNES CORRESPONDANT    ------
C     ------------------------------------------------------------
      NUMERO = NP + 1
C      NUMBER = NUMERO
      IPOID(1) = 1
      IF ( BETA .EQ. 1. ) IPOID(1) = 0
      IF ( ISO .EQ. 0 ) THEN
         IF ( IGR .EQ. 1 ) THEN
            CALL CALCON(NB,PT(1,IA1),PT(1,IA2),PT(1,IA3),PT,NUMERO,
     +               MB(1),MB(2),MB(3),IPOID(1),BETA,POIDS)
         ELSE IF ( IGR .EQ. 2 ) THEN
            CALL CALCON(NB,PT(1,IA2),PT(1,IA3),PT(1,IA1),PT,NUMERO,
     +               MB(1),MB(2),MB(3),IPOID(1),BETA,POIDS)
         ELSE
            CALL CALCON(NB,PT(1,IA3),PT(1,IA1),PT(1,IA2),PT,NUMERO,
     +               MB(1),MB(2),MB(3),IPOID(1),BETA,POIDS)
         END IF
      ELSE
         CALL CALCOM(NB1,NB2,PT(1,IA1),PT(1,IA2),PT(1,IA3),ISO,
     +               PT(1,MB(1)),PT(1,MB(2)),PT(1,MB(3)),PT,NUMERO,
     +               MB(1),MB(2),MB(3),IPOID(1),BETA,POIDS)
      END IF
C     -----------------------------------------------------------
C     ------             REFUS EVENTUEL                     -----
C     -----------------------------------------------------------
      NP = NUMERO - 1
      ILIST  = 0
      LIBRE  = NPINIT + 1
      DO 10 I=NPINIT+1,NP
         CALL MJSCON(PT,POIDS,I,NPDATA,TETE,IBLOC,IBLOC,LINK,
     +               SORTIE,LIBRE)
         IF ( SORTIE .EQ. 'INSERT' ) THEN
            ILIST = ILIST + 1
            IF ( LIBRE .GE. NPMAX ) THEN
               WRITE (IMPRIM,100) ' %% STRATE : PLUS DE PLACE (3)'
               SORTIE = 'RIEN  '
               GO TO 20
            END IF
            PT(1,LIBRE) = PT(1,I)
            PT(2,LIBRE) = PT(2,I)
            POIDS(LIBRE) = POIDS(I)
            LIBRE = LIBRE + 1
         END IF
   10 CONTINUE
C     ------------------------------------------------------------
C     ------   FIN DU TRAITEMENT DE L'ELEMENT               ------
C     ------------------------------------------------------------
      IF ( ILIST .NE. 0 ) THEN
         SORTIE = 'INSERT'
         NP = LIBRE - 1
         RETURN
      END IF
      NP = NPINIT
C
   20 CONTINUE
      INI = INI + 1
      GO TO 1
      END
