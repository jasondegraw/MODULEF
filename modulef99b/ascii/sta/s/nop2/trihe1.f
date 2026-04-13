      SUBROUTINE TRIHE1(M,XM,NEMAX,NPMAX,PT,SIMP,CENTRE,RAYON,VOIS,
     +           NEWNUM,CORINI,COOR,IOPT,FRONT,LFRO,NE,NP,NPDATA)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : TRAITEMENT POUR LA FRONTIERE
C   ---
C   IN  : MAILLAGE DE LA BOITE
C   OUT : IOPT = 3 MAILLAGE DE LA BOITE
C         IOPT = 2 MAILLAGE DE L'ENVELOPPE
C         IOPT = 1 OU 0 MAILLAGE "FRONTALIER" ( SANS POINTS INTERNES )
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),XM(*),CENTRE(2,NEMAX),RAYON(NEMAX),COEF(2,2)
      INTEGER   PRECIS,SIMP(3,NEMAX),VOIS(3,NEMAX),FRONT(2,LFRO)
      DIMENSION PT(2,NPMAX),CORINI(2,*),COOR(2,*),NEWNUM(3*NEMAX)
      INTEGER NFACE(2,3)
      COMMON/BOITEV/XMIN,XMAX,YMIN,YMAX,COEF
      DATA NFACE /3,2, 1,3, 2,1/
  100 FORMAT(' DEBUT TRAITEMENT FRONTIERE')                             #F
  101 FORMAT(' %% NOMBRE D''ARETES REELLES PERDUES            : ',I8)   #F
  102 FORMAT(' ** TRIHE1 : TRAITEMENT POUR L''ARETE MANQUANTE : ',2I8)  #F
  103 FORMAT(' %% NOMBRE D''ARETES ENCORE PERDUES             : ',I8)   #F
  104 FORMAT(' FIN TRAITEMENT FRONTIERE')                               #F
C 100 FORMAT(' BOUNDARY TREATMENT')                                     #GB
C 101 FORMAT(' %% NUMBER OF INITIAL MISSING EDGES    : ',I8)            #GB
C 102 FORMAT(' ** TRIHE1 : TREATMENT OF MISSING EDGE : ',2I8)           #GB
C 103 FORMAT(' NUMBER OF PRESENT MISSING EDGES       : ',I8)            #GB
C 104 FORMAT(' END OF BOUNDARY TREATMENT')                              #GB
C     -----------------------------------------------------------
C     ------              ENVELOPPE OU BOITE               ------
C     -----------------------------------------------------------
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
C
    1 CONTINUE
      IF ( IOPT .EQ. 2 ) THEN
C        ---   MAILLAGE "POINTS" PUR  ==> ENVELOPPE :
         NBELIM = 4
         DO 2 I=1,NE
            DO 2 J=1,3
               IS = SIMP(J,I)
               IF ( IS .LE. NBELIM ) THEN
                  SIMP(1,I) = - 1
               END IF
               IF ( IS .GT. NPDATA+NBELIM
     +        .AND. IS .LE. NPDATA+NBELIM+8) THEN
                   SIMP(1,I) = -1
               END IF
    2    CONTINUE
         CALL TASS2B(SIMP,VOIS,NE,CENTRE,RAYON)
         DO 3 I=1,NPDATA
            DO 3 J=1,2
               COOR(J,I) = CORINI(J,I)
    3    CONTINUE
         NP = NPDATA
         DO 4 I=1,NE
            DO 4 J=1,3
               SIMP(J,I) = SIMP(J,I) - 4
    4    CONTINUE
         RETURN
      END IF
      IF ( IOPT .EQ. 3 ) THEN
C        ---   MAILLAGE "POINTS" AVEC BOITE ( IOPT = 3 ) ==> BOITE :
         NBELIM = 4
         COOR(1,1) = XMIN
         COOR(2,1) = YMIN
         COOR(1,2) = XMAX
         COOR(2,2) = YMIN
         COOR(1,3) = XMAX
         COOR(2,3) = YMAX
         COOR(1,4) = XMIN
         COOR(2,4) = YMAX
         DO 5 I=1,NPDATA
            DO 5 J=1,2
               COOR(J,I+4) = CORINI(J,I)
    5    CONTINUE
         IF ( NP .GT. NPDATA+NBELIM ) THEN
            DO 6 I=NBELIM+NPDATA+1,NP
               DO 6 J=1,2
                  COOR(J,I) = ( PT(J,I) - COEF(2,J) ) / COEF(1,J)
    6       CONTINUE
         END IF
         RETURN
      END IF
C     -----------------------------------------------------------
C     ------              RECHERCHE FRONTIERE              ------
C     -----------------------------------------------------------
C     ( DECALAGE DE 4 )
      IF ( IMPRE .GE. 4 ) WRITE (IMPRIM,100)
cc      DO 7 I=1,LFRO
cc         FRONT(1,I) = FRONT(1,I) + 4
cc         FRONT(2,I) = FRONT(2,I) + 4
cc    7 CONTINUE
C
C        LES ARETES SPECIFIEES        ( CODAGE )
C        ---------------------
      CALL READRE(1,':TRR',ITRIR,LFRO,M,IRET)
C      IAR1 = IARET
      ITR1 = ITRIR
      NCODE = NP + 1
      DO 8 I=1,LFRO
         IA1 = FRONT(1,I)
         IA2 = FRONT(2,I)
         M( ITR1     ) = MIN(IA1,IA2) + NCODE * MAX(IA1,IA2)
         ITR1 = ITR1 + 1
    8 CONTINUE
C
C        TRI ET COMPRESSION EVENTUELLE DES ARETES SPECIFIEES
C        ---------------------------------------------------
C        ---   TRI              :
         CALL TRIRE5(M(ITRIR),FRONT,LFRO)
C        ---   COMPRESSION      :
         I = 1
         DO 9 J=1,LFRO
            NCOI = M( ITRIR + I - 1 )
            NCOJ = M( ITRIR + J - 1 )
            IF ( NCOI .EQ. NCOJ ) THEN
               GO TO 9
            ELSE
               I = I + 1
               M( ITRIR + I - 1 ) = NCOJ
               FRONT(1,I) = FRONT(1,J)
               FRONT(2,I) = FRONT(2,J)
            END IF
    9    CONTINUE
         LONGR = I
         CALL READRE(1,':TRR',ITRIR,LONGR,M,IRET)
C
C     LES ARETES CONSTRUITES ( TABLEAU :ARC )
C     ----------------------
   20 CONTINUE
      CALL READRE(1,':ARC',IAREC,6*NE,M,IRET)
      CALL READRE(1,':TRG',ITRIC,3*NE,M,IRET)
      ITR1 = ITRIC
      IAR1 = IAREC
      DO 10 J=1,NE
         M( IAR1     ) = J
         M( IAR1 + 1 ) = 3
         M( ITR1     ) = MIN( SIMP(1,J),SIMP(2,J) ) + NCODE *
     &             MAX( SIMP(1,J),SIMP(2,J) )
         M( IAR1 + 2 ) = J
         M( IAR1 + 3 ) = 1
         M( ITR1 + 1 ) = MIN( SIMP(2,J),SIMP(3,J) ) + NCODE *
     &             MAX( SIMP(2,J),SIMP(3,J) )
         M( IAR1 + 4 ) = J
         M( IAR1 + 5 ) = 2
         M( ITR1 + 2 ) = MIN( SIMP(3,J),SIMP(1,J) ) + NCODE *
     &             MAX( SIMP(3,J),SIMP(1,J) )
         IAR1 = IAR1 + 6
         ITR1 = ITR1 + 3
   10 CONTINUE
C
C     TRI ET COMPRESSION DES ARETES GENEREES
C     --------------------------------------
      LONG = 3 * NE
C     ---   TRI              :
      CALL TRIRE5(M(ITRIC),M(IAREC),LONG)
C     ---   COMPRESSION      :
      I = 1
      DO 11 J=1,LONG
         NCOI = M( ITRIC + I - 1 )
         NCOJ = M( ITRIC + J - 1 )
         IF ( NCOI .EQ. NCOJ ) THEN
            GO TO 11
         ELSE
            I = I + 1
            M( ITRIC + I - 1 ) = NCOJ
            IADN = IAREC + 2 * ( I - 1 )
            IADS = IAREC + 2 * ( J - 1 )
            M( IADN     ) = M( IADS     )
            M( IADN + 1 ) = M( IADS + 1 )
         END IF
   11 CONTINUE
      LONGC = I
      CALL READRE(1,':ARC',IAREC,2*LONGC,M,IRET)
      CALL READRE(1,':TRG',ITRIC,LONGC,M,IRET)
C
C     COMPARAISON DES 2 PAQUETS D'ARETES
C     ----------------------------------
C     ( SELON ITRIR ET ITRIC ) ( LONGR ET LONGC )
C     (       IARET ET IAREC )
      CALL READRE(1,':KAR',KFR,LONGR,M,IRET)
      DO 12 J=1,LONGR
         M( KFR + J - 1 ) = 0
   12 CONTINUE
      NUMC = 1
      DO 14 J=1,LONGR
   13    CONTINUE
C        ---   CODAGE ARETES CONSTRUITES :
         NCODEC = M( ITRIC + NUMC - 1 )
C        ---   CODAGE ARETES REELLES :
         NCODER = M( ITRIR + J - 1 )
         IF ( NCODEC .GT. NCODER ) THEN
C
         ELSE IF ( NCODEC .LT. NCODER ) THEN
            NUMC = NUMC + 1
            GO TO 13
         ELSE
C           ARETE REELLE ET CONSTRUITE COINCIDENT ICI :
            M( KFR + J - 1 ) = 1
            NUMC = NUMC + 1
         END IF
   14 CONTINUE
C
C     LISTE DES ARETES REELLES PERDUES
C     --------------------------------
      ICONT = 0
      DO 15 J=1,LONGR
         IF ( M( KFR + J - 1 ) .EQ. 0 ) THEN
            ICONT = ICONT + 1
            M( KFR + ICONT - 1 ) = J
         END IF
   15 CONTINUE
C
C     FORCAGE DES ARETES REELLES PERDUES
C     ----------------------------------
      NEW = NE
      IF ( ICONT .EQ. 0 ) THEN
C         IRETOU = 0
C        -------------------------------------------
C        ---   MARQUAGE POUR RETROUVER L'EXTERIEUR :
C        -------------------------------------------
         DO 16 I=1,NE
            NEWNUM(I) = 0
   16    CONTINUE
         NUMC = 1
         DO 121 J=1,LONGR
  122       CONTINUE
C           ---   CODAGE ARETES CONSTRUITES :
            NCODEC = M( ITRIC + NUMC - 1 )
C           ---   CODAGE ARETES REELLES :
            NCODER = M( ITRIR + J - 1 )
            IF ( NCODEC .GT. NCODER ) THEN
C
            ELSE IF ( NCODEC .LT. NCODER ) THEN
               NUMC = NUMC + 1
               GO TO 122
            ELSE
C              ARETE REELLE ET CONSTRUITE COINCIDENT ICI :
               IEL = M( IAREC + 2 * ( NUMC - 1 )     )
               IAR = M( IAREC + 2 * ( NUMC - 1 ) + 1 )
               IVOY = IAR
               IELVOI = ABS( VOIS(IVOY,IEL) )
               IF1 = SIMP(NFACE(1,IAR),IEL)
               IF2 = SIMP(NFACE(2,IAR),IEL)
               IF ( IELVOI .NE. 0 ) THEN
                  VOIS(IVOY,IEL) = - IELVOI
                  NEWNUM(IEL) = J
CC                  IVOI = 0
                  IF ( IF1 .GT. IF2 ) THEN
                     ITAM = IF1
                     IF1 = IF2
                     IF2 = ITAM
                  END IF
                  DO 123 K=1,3
                     IK1 = SIMP(NFACE(1,K),IELVOI)
                     IK2 = SIMP(NFACE(2,K),IELVOI)
                     IF ( IK1 .GT. IK2 ) THEN
                        ITAM = IK1
                        IK1 = IK2
                        IK2 = ITAM
                     END IF
                     IF ( IF1 .EQ. IK1  .AND. IF2 .EQ. IK2 ) THEN
                         VOIS(K,IELVOI) = - IEL
                         NEWNUM(IELVOI) = J
                         GO TO 124
                     END IF
  123             CONTINUE
                  PRINT *,' %% TETHB1 : ERREUR 1 '
  124             CONTINUE
               END IF
               NUMC = NUMC + 1
            END IF
  121    CONTINUE
C        -----------------------------------------------------------
C        ------              SUPPRESSION DE L'EXTERIEUR            :
C        -----------------------------------------------------------
         CALL RCHFR2(VOIS,SIMP,CENTRE,RAYON,NE,NEWNUM,NEWNUM(NEMAX),
     +               FRONT,IER)
         IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,104)
         CALL TUER(':TRR',M)
         CALL TUER(':TRG',M)
         CALL TUER(':ARC',M)
         CALL TUER(':KAR',M)
         RETURN
      ELSE
C         IRETOU = 1
         WRITE (IMPRIM,101) ICONT
         DO 131 J=1,ICONT
            JJ = M( KFR + J - 1 )
            IA1 = FRONT(1,JJ)
            IA2 = FRONT(2,JJ)
            WRITE (IMPRIM,102) IA1,IA2
            CALL FORARE(VOIS,SIMP,PT,CENTRE,RAYON,NE,NP,NEWNUM,
     +                  IA1,IA2,IER)
            IF ( IER .EQ. 0 ) THEN
               M( KFR + J - 1 ) = 0
            END IF
  131    CONTINUE
      END IF
C
      IREST = 0
      DO 141  J=1,ICONT
         IF ( M( KFR + J - 1 ) .NE. 0 ) THEN
            IREST = IREST + 1
            M( KFR + IREST - 1 ) = M( KFR + J - 1 )
         END IF
  141    CONTINUE
      NE = NEW
      WRITE (IMPRIM,103) IREST
      IF ( IREST .EQ. 0 ) GO TO 20
      IOPT = 3
      GO TO 1
      END
