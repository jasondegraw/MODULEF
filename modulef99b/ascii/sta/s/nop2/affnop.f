      SUBROUTINE AFFNOP(M,NFNOPE,NINOPE,NFNOPS,NINOPS,NQUAD,LSAT,NSAT,
     +                  NBFRON,NNFRON,FONINT,FFRONT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : AFFINER LE MAILLAGE AUTOUR DE CERTAINS SOMMETS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   IN  :
C   --
C   M      : LE SUPER TABLEAU
C   NF(NI)NOPE : FICHIER ET NIVEAU DE LA S.D.E. NOPO
C   NF(NI)NOPS : FICHIER ET NIVEAU DE LA S.D.S. NOPO
C   NQUAD  : QUADRANGLE DANS LES TRIANGLES (1) OU NON (0)
C   LSAT   : NOMBRE DE SOMMETS CONCERNES
C   NSAT(.): NUMERO DE CES SOMMETS
C   NBFRON : NOMBRE DE FRONTIERES COURBES
C   NNFRON : TABLEAU DES FRONTIERES COURBES
C   FONINT :  = .TRUE. ON UTILISE LES FONCTIONS INTERPRETREES
C               .FALSE.               FONCTIONS UTILISATEURS
C   FFRONT : FONCTION UTILISATEURS SI NECESSAIRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL. GEORGE (1983)
C ......................................................................
      EXTERNAL FFRONT
      CHARACTER*4 CHAR4
      LOGICAL FONINT
      DIMENSION M(*),NZNOPO(19),NSAT(*),NPOS(4),NNFRON(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,N1020(1020)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,
     +              IMPLEC,INILEC,IFILL
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NZNOPO(1),NENOPO)
  110 FORMAT(' %% ERREUR AFFNOP : NDIM =',I6,' AU LIEU DE 2 ')
  120 FORMAT(1X,78('&')/' MODULE AFFNOP :',20A4/1X,78('&')/)
  130 FORMAT(' %% ERREUR AFFNOP : NCOPNP =',I6,' AU LIEU DE 1 ')
  140 FORMAT(' %% ERREUR AFFNOP : LONGUEUR DE M INSUFFISANTE ')
  145 FORMAT(' ** WARNING AFFNOP : ON NE FAIT RIEN CAR NCGE = ',I6)
  160 FORMAT(1X,78('&')/' FIN DU MODULE AFFNOP '/1X,78('&')/)
  170 FORMAT(' NOMBRE DE SOMMETS AUTOUR DESQUELS ON AFFINE  (LSAT) :',
     +I6,/' NUMERO DE SES SOMMETS     (NSAT(I)) :',5I6,(/,T30,5I6))
  180 FORMAT(' ON PEUT GENERE DES QUADRANGLES DANS LES TRIANGLES')
  190 FORMAT(' ON NE GENERE PAS DE QUADRANGLES DANS LES TRIANGLES')
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,120) NTITRE
      IF ( IMPRE .GT. 1 ) THEN
         WRITE(IMPRIM,170) LSAT,(NSAT(I),I=1,LSAT)
         IF ( NQUAD .EQ. 0 ) THEN
            WRITE(IMPRIM,190)
         ELSE
            WRITE(IMPRIM,180)
         END IF
      END IF
C     ---   RESTAURATION DE LA S.D.E. NOPO EN M.C.   ---
      CALL SDREST(M,'NOPO',NFNOPE,NINOPE,NZNOPO,19,NCNOPO,IANOPO)
C     ---   INFORMATIONS DE NOP2   ---
      NDIM   = M(IANOP2)
      IF ( NDIM .NE. 2 ) THEN
          WRITE(IMPRIM,110) NDIM
          STOP
      END IF
      NCOPNP = M(IANOP2 + 3)
      IF ( NCOPNP .EQ. 0 ) THEN
          WRITE(IMPRIM,130) NCOPNP
          STOP
      END IF
      NE     = M(IANOP2 + 4)
      NSEG   = M(IANOP2 + 6)
      NTRI   = M(IANOP2 + 7)
      NQUA   = M(IANOP2 + 8)
      NOE    = M(IANOP2 + 14)
C
C    ADRESSAGE                                   TABLEAU NON3  ------
C    ---------            ( POUR CLNOPO )
      CALL READRE(1,'NON3',IANONO,20,M,NRET)
C                                                TABLEAU POI3  ------
      CALL READRE(1,'POI3',IAPOIN,20,M,NRET)
C                                                TABLEAU CO3O  ------
      LCOO   = 20 * NDIM
      CALL READRE(2,'CO3O',IACOO,LCOO,M,NRET)
C                                                TABLEAU REF3  ------
      LREF   = 26
      CALL READRE(1,'REF3',IAREF,LREF,M,NRET)
C                       ( POUR CARET3 )          TABLEAU ARE3  ------
      CALL MAXTAM(M,IARET,LONG)
      LONG  = LONG - 30
      IF ( LONG .LE. 0 ) THEN
          WRITE (IMPRIM,140)
          STOP
      END IF
      LARET = LONG / 10
      NAMAJ = 0
      CALL READRE(1,'ARE3',IARET,LARET,M,NRET)
C                                                TABLEAU POIN  ------
      IPOINT = IARET + LARET
      LPOINT = 2 * LONG / 10
      CALL READRE(1,'POIN',IPOINT,LPOINT,M,NRET)
      LPOINT = LONG / 10
      IANUM = IPOINT + LPOINT
C                                                TABLEAU POIT  ------
      IAPOI1 = IPOINT + 2 * LPOINT
      NEMAJ  = LONG / 10
      CALL READRE(1,'POIT',IAPOI1,NEMAJ,M,NRET)
C                                                TABLEAU NO5S  ------
      IA5S   = IAPOI1 + NEMAJ
      LONG5  = LONG - 6 * LONG / 10
      CALL READRE(1,'NO5S',IA5S,LONG5,M,NRET)
C                                                TABLEAU NO4S  ------
      IA4S   = IA5S + LONG5
      LONG4  = 2 * LONG / 10
      CALL READRE(2,'NO4S',IA4S,LONG4,M,NRET)
C     ------   INITIALISATIONS   ------
      IA5E    = IANOP5
      NTRIS   = NTRI
      NQUAS   = NQUA
      NSEGS   = NSEG
      DO 1 J=1,LPOINT
         M( IPOINT + J - 1 ) = 0
         M( IANUM + J - 1 )  = 0
    1 CONTINUE
C     ---   PREMIER NUMERO DISPONIBLE ( - 1 ) POUR LES NOUVEAUX ELEMENTS
      NENEW   = NE
      NOENEW  = NOE
C     ------   BOUCLE SUR LES ELEMENTS   ------
      DO 18 I=1,NE
C        ---   TABLEAU NOP5   ---
         IA5OLD = IA5E
         CALL CLNOPO(M,M,IANOP2,IANOP4,IA5E,NCGE,NDSDE,NNO,M(IANONO),
     +               NPO,M(IAPOIN),M(IACOO),M(IAREF))
         CALL SELEPO(NPO,M(IAPOIN),LSAT,NSAT,NBRE,NPOS)
C        TEST APPROCHE DES LONGUEURS
         IF ( LARET .LE. 2*NAMAJ ) THEN
            WRITE (IMPRIM,140)
            STOP
         END IF
         IF ( NEMAJ .LE. I/2 ) THEN
            WRITE (IMPRIM,140)
            STOP
         END IF
         IF ( LONG4 .LE. 2 * NOENEW ) THEN
            WRITE (IMPRIM,140)
            STOP
         END IF
C       REMPLIR LE POINTEUR  -----
         M(IAPOI1 + 2*I - 2 ) = IA5OLD
         M(IAPOI1 + 2*I - 1 ) = IA5E - IA5OLD
         IF ( NBRE .EQ. 0 ) GO TO 18
C
C       ELEMENT A DECOUPER       TABLEAU DES ARETES  -----
C       ------------------
         CALL CARET3(NCGE,NPOS,M(IAPOIN),M(IARET),NAMAJ,M(IPOINT))
         IA5EE  = IA5OLD
         IDOUB = 1
         IF ( NCGE .EQ. 2 ) THEN
            IF ( NBRE .EQ. 1 ) THEN
    8          CONTINUE
               CALL SEGMUN(M,I,M(IAPOI1),
     +              M(IANUM),NPOS,M(IACOO),M(IA4S),M(IA5EE),M(IA5S),
     +              IA5S,NENEW,NOE,NOENEW,NSEGS,IDOUB,
     +              NBFRON,NNFRON,FONINT,FFRONT)
               IF ( IDOUB .EQ. 0 ) GO TO 18
               IA5EE = M( IAPOI1 +2*I - 2 )
               GO TO 8
            ELSE
               CALL SEGMDE(M,I,M(IAPOI1),
     +              M(IANUM),NPOS,M(IACOO),M(IA4S),M(IA5EE),M(IA5S),
     +              IA5S,NENEW,NOE,NOENEW,NSEGS,
     +              NBFRON,NNFRON,FONINT,FFRONT)
            END IF
         ELSE IF ( NCGE .EQ. 3 ) THEN
            IF ( NBRE .EQ. 1 ) THEN
C              ------   TRIANGLE ( UN SEUL SOMMET )  ------
    9          CONTINUE
               CALL TRIAUN(M,NQUAD,M(IARET),I,M(IAPOI1),M(IPOINT),
     +              M(IANUM),NPOS,M(IACOO),M(IA4S),M(IA5EE),M(IA5S),
     +              IA5S,NENEW,NOE,NOENEW,NTRIS,NQUAS,IDOUB,NAMAJ,
     +              NBFRON,NNFRON,FONINT,FFRONT)
               IF ( IDOUB .EQ. 0 ) GO TO 18
               IA5EE = M( IAPOI1 + 2*I - 2 )
               GO TO 9
            ELSE
C              ------   TRIANGLE ( DEUX OU TROIS SOMMETS )  ------
               CALL TRIADE(M,NQUAD,M(IARET),I,M(IAPOI1),M(IPOINT),
     +              M(IANUM),NPOS,M(IACOO),M(IA4S),M(IA5EE),M(IA5S),
     +              IA5S,NENEW,NOE,NOENEW,NTRIS,NQUAS,NAMAJ,NBFRON,
     +              NNFRON,FONINT,FFRONT)
            END IF
         ELSE IF ( NCGE .EQ. 4 ) THEN
            GO TO (12,13,14,14),NBRE
C              ------  QUADRANGLE ( UN SEUL SOMMET )  -----
   12       CONTINUE
            CALL QUADUN(M,M(IARET),I,M(IAPOI1),M(IPOINT),M(IANUM),
     +               NPOS,M(IACOO),M(IA4S),M(IA5EE),M(IA5S),IA5S,
     +               NENEW,NOE,NOENEW,NQUAS,IDOUB,NAMAJ,NBFRON,
     +               NNFRON,FONINT,FFRONT)
            IF ( IDOUB .EQ. 0 ) GO TO 18
            IA5EE = M( IAPOI1 + 2*I - 2 )
            GO TO 12
C              ------ QUADRANGLE ( DEUX SOMMETS CONSECUTIFS )  --------
   13       CONTINUE
            IF ( MIN(1,NPOS(1)) - MIN(1,NPOS(3)) .EQ. 0 ) GO TO 14
            CALL QUADDE(M,M(IARET),I,M(IAPOI1),M(IPOINT),M(IANUM),
     +               NPOS,M(IACOO),M(IA4S),M(IA5EE),M(IA5S),IA5S,
     +               NENEW,NOE,NOENEW,NTRIS,NQUAS,NAMAJ,NBFRON,
     +               NNFRON,FONINT,FFRONT)
            GO TO 18
C              --- QUADRANGLE ( DEUX OU TROIS OU QUATRE SOMMETS )  -----
   14       CONTINUE
            CALL QUADTR(M,M(IARET),I,M(IAPOI1),M(IPOINT),M(IANUM),
     +               NPOS,M(IACOO),M(IA4S),M(IA5EE),M(IA5S),IA5S,
     +               NENEW,NOE,NOENEW,NQUAS,NAMAJ,NBFRON,
     +               NNFRON,FONINT,FFRONT)
         ELSE
            WRITE (IMPRIM,145) NCGE
         END IF
   18 CONTINUE
C
      NES = NTRIS + NQUAS + NSEGS
C
      CALL TUER('NON3',M)
      CALL TUER('CO3O',M)
      CALL TUER('REF3',M)
      CALL TUER('POIN',M)
      CALL TUER('ARE3',M)
      CALL TUER('POI3',M)
C                                                TABLEAU POI1  ------
      LPOI1 = 2 * NES
      CALL READRE(1,'POIT',IAPOI1,LPOI1,M,NRET)
C                                                TABLEAU NOP4  ------
      L4S  = NDIM * NOENEW
      IA4SAV = IA4S
      IA4S = 0
      CALL READRE(2,'NO4T',IA4S,L4S,M,NRET)
C
      CALL TRTATA(M(IANOP4),M(IA4S),LNOP4)
      LREST = L4S - LNOP4
      IA4S  = IA4S + LNOP4
      L4SAUV = LNOP4
      CALL TRTATA(M(IA4SAV),M(IA4S),LREST)
      CALL TUER('NO4S',M)
C     ------   LA SD DE SORTIE   ------
      CALL COPISD(M,'NOPO',3,NINOPE,NCNO1,ICNO1,NINOPS,NCNO2,ICNO2)
      CALL INICSD(M,'NOPO',NINOPS,NZNOPO,19,NCNO2,ICNO2)
C
      IANOP3 = 0
      LNOP3  = 0
      CALL TUER(CHAR4(NNOP3),M)
      IAN4 = IA4S - L4SAUV
      LNOP4  = L4S
      CALL READRE(2,CHAR4(NNOP4),IANOP4,LNOP4,M,NRET)
      CALL TRTATA(M(IAN4),M(IANOP4),LNOP4)
      CALL TUER('NO4T',M)
      M(IANOP2+4 ) = NES
      M(IANOP2+6)  = NSEGS
      M(IANOP2+7 ) = NTRIS
      M(IANOP2+8 ) = NQUAS
      M(IANOP2+14) = NOENEW
      M(IANOP2+21) = M(IANOP2+14)
      M(IANOP2+3)  = NCOPNP
C                                                TABLEAU NOP5  ------
      L5S = 0
      IA5SAV = IA5S
      DO 20 J=1,NES
         IA5E = M(IAPOI1 + 2*J - 2 )
         L5   = M(IAPOI1 + 2*J - 1 )
         CALL COMNO5(M(IA5E),1,M(IA5S),L5)
         IA5S = IA5S + L5
         L5S  = L5S  + L5
   20 CONTINUE
      CALL TUER('POIT',M)
      IANOP5 = IA5SAV
      LNOP5  = L5S
      M(IANOP2+25) = LNOP5
      CALL READRE(1,CHAR4(NNOP5),IANOP5,LNOP5,M,NRET)
      CALL TRTATA(M(IA5SAV),M(IANOP5),LNOP5)
      CALL TUER('NO5S',M)
      M(IANOP2+23) = LPGDN(M(IA5SAV),NES,NCOPNP)
C     ------   SAUVEGARDE    ------
      CALL SDSAUV(M,'NOPO',NFNOPS,NINOPS,NZNOPO,19,NCNO2,ICNO2 ,
     +              NMENOP)
      IF ( IMPRE .EQ. 0 ) RETURN
      WRITE (IMPRIM,160)
      END
