      SUBROUTINE ADPNOP(M,ISEG,ISET2,ISEQ2,ISETE,ISEPE,ISEHE,NOESOM,
     +                  NFNOPE,NINOPE,NFNOPS,NINOPS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : AJOUTER DES NOEUDS SUR LES ARETES , FACES ,... DES ELEMENTS
C   ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   IN  :
C   --
C   M      : LE SUPER TABLEAU
C   ISEG   : NOMBRE DE NOEUDS SUR CHAQUE SEGMENT ( EXTREMITES EXCLUES )
C   ISET   : -  NOEUDS INTERNES A CHAQUE FACE TRIANGULAIRE
C           (FACE D' UN TETRAEDRE OU D' UN PENTAEDRE , OU TRIANGLE)
C   ISEQ   : -  NOEUDS INTERNES A CHAQUE FACE RECTANGULAIRE
C           (FACE D' UN PENTAEDRE OU D' UN HEXAEDRE , OU  QUADRANGLE)
C   ISETE  : -  NOEUDS INTERNES A CHAQUE TETRAEDRE
C   ISEPE  : -  NOEUDS INTERNES A CHAQUE PENTAEDRE
C   ISEHE  : -  NOEUDS INTERNES A CHAQUE HEXAEDRE
C   NOESOM : LES SOMMETS SONT DES NOEUDS (1) OU NON (0)
C   NF(NI)NOPE : FICHIER ET NIVEAU DE LA S.D.E. NOPO
C   NF(NI)NOPS : FICHIER ET NIVEAU DE LA S.D.S. NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. PISTRE   PL. GEORGE (1983)
C ......................................................................
      CHARACTER*4 CHAR4,NOT3,NOT5,NPOIN1,NPOIN2,NARET,NFACE
      CHARACTER*80 KINFO,K
      DIMENSION M(*),NZNOPO(19),NONO(20),NOPOI(8),COOR(24),NREF(26),
     +          LOCARE(24),LOCFAC(60)
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NZNOPO(1),NENOPO)
C
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
      IF ( IMPRE .NE. 0 ) THEN
         K = KINFO('TITRE')
         WRITE (IMPRIM,120) K
      END IF
C
C    VERIFICATIONS
C    -------------
      IBAR = 0
      ISET  = ISET2
      ISEQ  = ISEQ2
      IF(ISEG.LE.0.AND.ISETE.LE.0.AND.ISEPE.LE.0.AND.ISEHE.LE.0.AND
     +    .ISET.LE.0.AND.ISEQ.LE.0) GO TO 1
      IF(ISEG.LT.0.OR.ISETE.LT.0.OR.ISEPE.LT.0.OR.ISEHE.LT.0.OR
     +    .ISET.LT.0.OR.ISEQ.LT.0) GO TO 1
      GO TO 2
C    TOUTES LES DONNEES SONT NULLES OU L' UNE DES VALEURS EST
C    NEGATIVE => STOP  --------------------------------------
    1 WRITE (IMPRIM,130) ISEG,ISET,ISEQ,ISETE,ISEPE,ISEHE
      STOP
    2 CONTINUE
C
C    RESTAURATION DE LA S.D.E. NOPO EN M.C.
C    --------------------------------------
      IF ( NINOPE .NE. NINOPS ) CALL TUERSD(M,'NOPO',NINOPS,0)
      CALL SDREST(M,'NOPO',NFNOPE,NINOPE,NZNOPO,19,
     +            NCNOPO,IANOPO)
C
C    INFORMATIONS DE NOP2
C    --------------------
C      NDIM   = M(IANOP2)
C      NCOPNP = M(IANOP2 + 3)
      NE     = M(IANOP2 + 4)
      NEPO   = M(IANOP2 + 5)
      NSEG   = M(IANOP2 + 6)
      NTRI   = M(IANOP2 + 7)
      NQUA   = M(IANOP2 + 8)
      NTET   = M(IANOP2 + 9)
      NPENT  = M(IANOP2 + 10)
      NHEX   = M(IANOP2 + 11)
C      NB2D   = NTRI + NQUA
      NB3D   = NTET + NPENT + NHEX
      NSUP   = M(IANOP2 + 12)
      NOE    = M(IANOP2 + 14)
      ISEGN  = M(IANOP2 + 15)
      ISETN  = M(IANOP2 + 16)
      ISEQN  = M(IANOP2 + 17)
      ISETEN = M(IANOP2 + 18)
      ISEPEN = M(IANOP2 + 19)
      ISEHEN = M(IANOP2 + 20)
      NP     = M(IANOP2 + 21)
      NBEGM  = M(IANOP2 + 24)
      NLNOP5 = M(IANOP2 + 25)
C
      IF ( IMPRE .GT. 1 ) THEN
         IF (NB3D .EQ. 0) THEN
            WRITE(IMPRIM,180) ISEG,ISET,ISEQ
                            ELSE
            WRITE(IMPRIM,210) ISEG,ISET,ISEQ,ISETE,ISEPE,ISEHE
         END IF
         IF ( NOESOM .EQ. 0 ) THEN
            WRITE(IMPRIM,200) NOESOM
                              ELSE
            WRITE(IMPRIM,190) NOESOM
         END IF
      END IF
C    TESTS DE VALIDITE
      IF ( (ISEG*ISEGN + ISET*ISETN + ISEQ*ISEQN + ISETE*ISETEN +
     +     ISEPE*ISEPEN + ISEHE*ISEHEN).NE. 0) THEN
         WRITE(IMPRIM,130) ISEG,ISET,ISEQ,ISETE,ISEPE,ISEHE
         STOP
      END IF
C
      IF ( NSEG .EQ. NE .AND. ISEG .NE. 0 ) IBAR = 1
      IF ( NTRI + NTET + NPENT .EQ. 0 ) ISET = 0
      IF ( NQUA + NPENT + NHEX .EQ. 0 ) ISEQ = 0
C    VERIFICATION : PAS DE SUPER-ELEMENT
      IF (NSUP .NE. 0) THEN
         WRITE (IMPRIM,140) NSUP
         STOP
      END IF
C
C    ADRESSAGE                          TABLEAUX NOP3 ET NOP5  ------
C    ---------
      NOT3   = 'N3SS'
      IA3S   = 0
      IF ( LNOP3 .NE. 0 ) CALL READRE(1,NOT3,IA3S,LNOP3,M,NRET)
      NOT5   = 'N5SS'
      IA5S   = 0
      LNOT5  = NLNOP5 + NHEX  * ( 12*ISEG + 6*ISEQ + ISEHE )
     +                + NTET  * (  6*ISEG + 4*ISET + ISETE )
     +                + NPENT * (  9*ISEG + 2*ISET + 3*ISEQ + ISEPE )
     +                + NSEG  * ISEG + NTRI * ( 3*ISEG + ISET )
     +                + NQUA  * ( 4*ISEG + ISEQ ) + 8*NHEX + 6*NPENT
     +                + 4*NTET + 4*NQUA + 3*NTRI + 2*NSEG + NEPO + NE
      CALL READRE(1,NOT5,IA5S,LNOT5,M,NRET)
      LPOIN   = NP
      NBARE = 0
      IF(ISEG.NE.0 .AND. IBAR .NE. 1) THEN
C                                                TABLEAU POI1  -----
        IAPOI1  = 0
        NPOIN1  = 'POI1'
        CALL READRE(1,NPOIN1,IAPOI1,LPOIN,M,NRET)
C                                                TABLEAU ARE3  -----
        NARET = 'ARE3'
        CALL MAXTAM(M,IARET,LARET)
        CALL READRE(1,NARET,IARET,LARET,M,NRET)
C
C     TABLEAU DE TOUTES LES ARETES
C     ----------------------------
        NBARE = LARET / 2
        CALL CARET2(M,IANOP2,IANOP4,IANOP5,M(IARET),NBARE,M(IAPOI1))
        LARET = 2 * NBARE
        CALL READRE(1,NARET,IARET,LARET,M,NRET)
      END IF
C
C    TABLEAU DE TOUTES LES FACES
C    ---------------------------                 TABLEAU FAC3  ------
      NBFTRI = 0
      NBFQUA = 0
      IF ((NB3D .GT.0) .AND. (ISET .GT. 0.OR. ISEQ.GT.0 )) THEN
         IAPOI2  = 0
         NPOIN2  = 'POI2'
         CALL READRE(1,NPOIN2,IAPOI2,LPOIN,M,NRET)
         ITEST = ISEQ - 4 * ( ISEQ / 4 )
         IF ( ITEST .NE. 0  .AND.  ISEQ .NE. 1 ) GO TO 19
         ITEST = ISET - 3 * ( ISET / 3 )
         IF ( ITEST .NE. 0  .AND.  ISET .NE. 1 ) GO TO 19
         NFACE = 'FAC3'
         CALL MAXTAM(M,IAFAC,LFACE)
         CALL READRE(1,NFACE,IAFAC,LFACE,M,NRET)
         IOPT = 0
         CALL CFACE3(M,IANOP2,IANOP4,IANOP5,IOPT,M(IAFAC),LFACE,
     +               NBFAC,NBFTRI,NBFQUA,NBFFRO,M(IAPOI2))
         CALL READRE(1,NFACE,IAFAC,LFACE,M,NRET)
      END IF
C
C    MODIFICATION DE NOP3 ET NOP5
C    ----------------------------
C
C    INITIALISATIONS
C    ---------------
      IA3E    = IANOP3
      IDEC3   = 1
      IDEC3S  = 0
      IA5E   =IANOP5
      IDEC5   = 0
      IDEC5S  = 0
C
C    PREMIER NUMERO DISPONIBLE ( - 1 )
C    ---------------------------------
      NOEARE  = NOE * NOESOM
      NOEFA3  = NOEARE + NBARE  * ISEG
      NOEFA4  = NOEFA3 + NBFTRI * ISET
      NOEINT  = NOEFA4 + NBFQUA * ISEQ
C
C    CALCULES POUR LA S.D NOPO D ENTREE NOESOM=>NOLSOM
C    -------------------------------------------------
      NCGE    = M(IANOP5)
      NNO     = M(IANOP5+3)
C     NNOV :    NOMBRE DE NOEUDS DANS L'HYPOTHESE SOMMETS=NOEUDS
      NNOV    = NBSOME(NCGE) + ISEGN*NBARET(NCGE)
      GO TO (3,3,4,5,6,7,8) , NCGE
    4 NNOV    = NNOV + ISETN
      GO TO 3
    5 NNOV    = NNOV + ISEQN
      GO TO 3
    6 NNOV    = NNOV + 4*ISETN + ISETEN
      GO TO 3
    7 NNOV    = NNOV + 2*ISETN + 3*ISEQN +ISEPEN
      GO TO 3
    8 NNOV    = NNOV + 6*ISEQN + ISEHEN
    3 IF (NNOV .EQ. NNO) THEN
         NOLSOM = 1
      ELSE
         NOLSOM = 0
      END IF
C
C    BOUCLE SUR LES ELEMENTS
C    -----------------------
      IA5SAV = IA5S
      DO 18 I=1,NE
         IA5E = IA5E + IDEC5
         IA5S = IA5S + IDEC5S
         IDEC5S = 0
C
C       TABLEAU NOP3
C       ------------
         IF ( NBEGM .EQ. 0 ) GO TO 9
         IF ( IDEC3 .GT. NBEGM ) GO TO 9
         IF ( M(IA3E+IDEC3-1) .NE. IA5E ) GO TO 9
         M( IA3S+IDEC3-1 ) = IDEC3S + M( IA3E+IDEC3-1 )
         IDEC3   = IDEC3 + 1
         IDEC3S = 0
    9    CONTINUE
C
C       TABLEAU NOP5
C       ------------
         IA5OLD = IA5E
         CALL CLNOPO(M,M,IANOP2,IANOP4,IA5E,NCGE,NDSDE,NNO,NONO,
     +               NPO,NOPOI,COOR,NREF)
         CALL LISTEN(NCGE,NONO,LOCARE,LOCFAC)
         IDEC5  = IA5E - IA5OLD
         IA5E   = IA5OLD
         NSOM   = NBSOME(NCGE)
C
C       LES 4 + NSOM ( OU 4 ) PREMIERS MOTS SELON NOESOM ET NOLSOM
C       ----------------------------------------------------------
         IF ( NOESOM .EQ. 0 .OR. NOLSOM .EQ. 0 ) THEN
            LONG = 4
         ELSE
            LONG = 4 + NSOM
         END IF
         CALL TRTATA(M(IA5E),M(IA5S),LONG)
         IDEC5S = IDEC5S + LONG
         IF ( NOLSOM .EQ. 1) THEN
            IN = NSOM
         ELSE
            IN = 0
         END IF
C
C       NOMBRE DE NOEUDS NOUVEAUX DANS L ELEMENT
C       ----------------------------------------
         NEWARE = NBARET(NCGE) * ISEG
         NEWFAC = 0
         NEWINT = 0
         NOLARE = NBARET(NCGE) * ISEGN
         NOLFAC = 0
         NOLINT = 0
         GO TO (15,16,10,11,12,13,14),NCGE
   16    NEWINT = ISEG
         NOLINT = ISEGN
         NEWARE = 0
         NOLARE = 0
         GO TO 15
   10    NEWINT = ISET
         NOLINT = ISETN
         GO TO 15
   11    NEWINT = ISEQ
         NOLINT = ISEQN
         GO TO 15
   12    NEWFAC = 4*ISET
         NEWINT = ISETE
         NOLFAC = 4*ISETN
         NOLINT = ISETEN
         GO TO 15
   13    NEWFAC = 2*ISET + 3*ISEQ
         NEWINT = ISEPE
         NOLFAC = 2*ISETN + 3*ISEQN
         NOLINT = ISEPEN
         GO TO 15
   14    NEWFAC = 6*ISEQ
         NEWINT = ISEHE
         NOLFAC = 6*ISEQN
         NOLINT = ISEHEN
   15    CONTINUE
C
C       MODIFIER LA VALEUR DE NNO
C       -------------------------
         NNONEW = NOESOM * NNO  + NEWARE + NEWFAC + NEWINT
         IA5SD  = IA5S + 3
         M( IA5SD ) = NNONEW
         IDEC3S  = IDEC3S + 1
C
C       NUMEROTATION DES NOEUDS DES ARETES
C       ----------------------------------
         IF(NEWARE.NE.0) THEN
            IA5SD = IA5S + IDEC5S
            CALL NUMLIG(ISEG,M(IA5SD),NCGE,M(IARET),M(IAPOI1),
     +                  LOCARE,NOEARE)
            IDEC5S = IDEC5S + NEWARE
         ELSE IF(NOLARE.NE.0) THEN
            IA5SD  = IA5S + IDEC5S
            CALL TRTATA(NONO(IN+1),M(IA5SD),NOLARE)
            IDEC5S = IDEC5S + NOLARE
            IN     = NOLARE
         END IF
C
C       NUMEROTATION DES NOEUDS DES FACES
C       ---------------------------------
         IF ( NEWFAC .NE. 0 ) THEN
            IA5SD = IA5S + IDEC5S
            CALL NUMFAC(ISET,ISEQ,M(IA5SD),NCGE,M(IAFAC),M(IAPOI2),
     +                  LOCFAC,NOEFA3,NOEFA4)
            IDEC5S = IDEC5S + NEWFAC
         ELSE IF(NOLFAC.NE.0) THEN
            IA5SD = IA5S + IDEC5S
            CALL TRTATA(NONO(1+IN),M(IA5SD),NOLFAC)
            IDEC5S = IDEC5S + NOLFAC
            IN     = IN + NOLFAC
         END IF
C
C       NUMEROTATION DES NOEUDS INTERNES
C       --------------------------------
         IF ( NEWINT .NE. 0 ) THEN
            IA5SD = IA5S + IDEC5S
            CALL NUMINT(NEWINT,M(IA5SD),NOEINT)
            IDEC5S = IDEC5S + NEWINT
         ELSE IF( NOLINT.NE. 0) THEN
            IA5SD = IA5S + IDEC5S
            CALL TRTATA(NONO(IN+1),M(IA5SD),NOLINT)
            IDEC5S = IDEC5S + NOLINT
C            IN     = IN + NOLINT
         END IF
C
C       LES POINTS
C       ----------
         IA5SD = IA5S + IDEC5S
         M(IA5SD ) = NPO
         IA5SD = IA5S + IDEC5S + 1
         CALL TRTATA(NOPOI,M(IA5SD),NPO)
         IDEC5S   = IDEC5S + NPO + 1
         IDEC3S   = IDEC3S + NPO + 1
C
C       ON TESTE SI ON EST AU BOUT DU TABLEAU NOP5
C       ------------------------------------------
         NNO4     = NNO + 4 + (1-M(IANOP2+3)) * (NPO+1)
         IF ( NNO4 .EQ. IDEC5 ) GO TO 18
C
C       ON RECOPIE LE RESTE DU TABLEAU NOP5
C       -----------------------------------
         IA5SD = IA5S + IDEC5S
         IA5D  = IA5E + NNO4
         LREST = IDEC5 - NNO4
            CALL TRTATA(M(IA5D),M(IA5SD),LREST)
         IDEC5S = IDEC5S  + LREST
   18 CONTINUE
C
      CALL TUER(NARET,M)
      CALL TUER(NPOIN1,M)
      CALL TUER(NPOIN2,M)
      IF ( NB3D .GT. 0 ) CALL TUER(NFACE,M)
      IF ( NINOPE .EQ. NINOPS ) THEN
         CALL TUER(CHAR4(NNOP5),M)
         CALL TUER(CHAR4(NNOP3),M)
      END IF
      IDEC5S = IA5S + IDEC5S - IA5SAV
      IA5S = IA5SAV
      IF(IDEC5S .NE. LNOT5)
     +   CALL READRE(1,NOT5,IA5S,IDEC5S,M,NSNOT5)
C
C    LA SD DE SORTIE
C    ---------------
      CALL COPISD(M,'NOPO',5,NINOPE,NCNO1,ICNO1,NINOPS,NCNO2,ICNO2)
      CALL INICSD(M,'NOPO',NINOPS,NZNOPO,19,NCNO2,ICNO2)
C
C    TABLEAU NOP2  3 ET 5
C    --------------------
      CALL RENOMM(NOT5,CHAR4(NNOP5),IA5S,IDEC5S,M)
      IF ( NBEGM .NE. 0 )
     +   CALL RENOMM(NOT3,CHAR4(NNOP3),IA3S,LNOP3,M)
      IANOP3 = IA3S
      IANOP5 = IA5S
      LNOP5  = IDEC5S
      M(IANOP2+14) = NOEINT
      M(IANOP2+15) = MAX0(ISEG,ISEGN)
      M(IANOP2+16) = MAX0(ISET,ISETN)
      M(IANOP2+17) = MAX0(ISEQ,ISEQN)
      M(IANOP2+18) = MAX0(ISETE,ISETEN)
      M(IANOP2+19) = MAX0(ISEPE,ISEPEN)
      M(IANOP2+20) = MAX0(ISEHE,ISEHEN)
      M(IANOP2+25) = IDEC5S
      NCOPNP   = 0
      M(IANOP2+23) = LPGDN(M(IA5S),NE,NCOPNP)
      M(IANOP2+3)  = 0
C
C    SAUVEGARDE ET IMPRESSION DE LA S.D.S. NOPO
C    ------------------------------------------
      CALL SDSAUV(M,'NOPO',NFNOPS,NINOPS,NZNOPO,19,NCNOPS,ICNO2 ,
     +              NMENOP)
      IF ( IMPRE .EQ. 0 ) RETURN
      IF ( IMPRE .GT. 1 ) THEN
         CALL IMNOPO(M,0,NINOPS,IMPRE)
      END IF
      WRITE (IMPRIM,160)
      RETURN
C
   19 WRITE(IMPRIM,170) ISET,ISEQ
      STOP
C
C 120 FORMAT(/1X,78('&')/' MODULE ADPNOP : ',A/1X,78('&')/)             #GB
C 130 FORMAT(/,' %% ERROR ADPNOP : DATA ERRONOUS :',/,                  #GB
C    +        12X,' ISEG  :',I6,' ISET  :',I6,' ISEQ  :',I6,/,          #GB
C    +        12X,' ISETE :',I6,' ISEPE :',I6,' ISEHE :',I6)            #GB
C 140 FORMAT(/,' %% ERROR ADPNOP : THERE ARE ',I6,' SUPER ELEMENT(S)')  #GB
C 160 FORMAT(1X,78('&')/' END OF MODULE ADPNOP '/1X,78('&')/)           #GB
C 170 FORMAT(1X,' %% ERROR ADPNOP : DATA ERRONOUS:',/,                  #GB
C    +        12X,' ISET :',I6,' ISEQ  :',I6,/,                         #GB
C    +        12X,' AT 1 OR MULTIPLE OF 3 OR 4 ')                       #GB
C 180 FORMAT(' NUMBER OF NODES PER SEGMENT (EXTREMITIES EXCLUDED)',     #GB
C    +' (ISEG) :',I6,/,                                                 #GB
C    +       ' NUMBER OF INTERNAL NODES PER TRIANGLE             ',     #GB
C    +' (ISET) :',I6,/,                                                 #GB
C    +        ' NOUMBER OF INTERNAL NODES PER QUADRANGLE         ',     #GB
C    +'  (ISEQ) :',I6)                                                  #GB
C 190 FORMAT(' THE VERTICES AND NODES COINCIDE                          #GB
C    +(NOESOM) :',I6)                                                   #GB
C 200 FORMAT(' THE VERTICES AND NODES DO NOT COINCIDE                   #GB
C    +(NOESOM) :',I6)                                                   #GB
C 210 FORMAT(' NUMBER OF NODES ON EACH SEGMENT '                        #GB
C    +,'(EXTREMITIES EXCLUDED)           (ISEG) :',I6,/,                #GB
C    + ' NUMBER OF NODES ON EACH TRIANGULAR FACE',                      #GB
C    + '           (ISET) :',I6,/,'NUMBER OF NODES ON EACH  '           #GB
C    +,'QUADRANGULAR FACE            (ISEQ) :',I6,/,                    #GB
C    + ' NUMBER OF INTERNAL NODES IN EACH TETRAEDRE',                   #GB
C    + '            (ISETE) :',I6,/,' NUMBER OF INTERNAL '              #GB
C    +,' NODES IN EACH PENTAEDRE              (ISEPE) :',I6,/,          #GB
C    + ' NUMBER OF INTERNAL NODES IN EACH HEXAEDRE',                    #GB
C    + '           (ISEHE) :',I6/)                                      #GB
C 220 FORMAT(/,' %% ERROR ADPNOP : NODES AND VERTICES DO NOT COINCIDE   #GB
C    + (NCOPNP) :',I6)                                                  #GB
C
  120 FORMAT(1X,78('&')/' MODULE ADPNOP : ',A/1X,78('&')/)              #F
  130 FORMAT(/,' %% ERREUR ADPNOP : DONNEES ERRONEES :',/,              #F
     +        12X,' ISEG  :',I6,' ISET  :',I6,' ISEQ  :',I6,/,          #F
     +        12X,' ISETE :',I6,' ISEPE :',I6,' ISEHE :',I6)            #F
  140 FORMAT(/,' %% ERREUR ADPNOP : IL Y A',I6,' SUPER(S) ELEMENT(S)')  #F
  160 FORMAT(1X,78('&')/' FIN DU MODULE ADPNOP '/1X,78('&')/)           #F
  170 FORMAT(1X,' %% ERREUR ADPNOP : DONNEES ERRONEES:',/,              #F
     +        12X,' ISET :',I6,' ISEQ  :',I6,/,                         #F
     +        12X,' AU LIEU DE 1 OU MULTIPLE DE 3 OU 4 ')               #F
  180 FORMAT(' NOMBRE DE NOEUDS SUR CHAQUE SEGMENT ( EXTREMITES EXCLUES #F
     +) (ISEG) :',I6,/,' NOMBRE DE NOEUDS INTERNES A CHAQUE TRIANGLE    #F
     +            (ISET) :',I6,/,' NOMBRE DE NOEUDS INTERNES A CHAQUE QU#F
     +ADRANGLE              (ISEQ) :',I6)                               #F
  190 FORMAT(' LES SOMMETS SONT DES NOEUDS                              #F
     +(NOESOM) :',I6)                                                   #F
  200 FORMAT(' LES SOMMETS NE SONT PAS DES NOEUDS                       #F
     +(NOESOM) :',I6)                                                   #F
  210 FORMAT(' NOMBRE DE NOEUDS SUR CHAQUE SEGMENT ( EXTREMITES EXCLUES #F
     +) (ISEG) :',I6,/,' NOMBRE DE NOEUDS SUR CHAQUE FACE TRIANGULAIRE  #F
     +            (ISET) :',I6,/,' NOMBRE DE NOEUDS SUR CHAQUE FACE QUAD#F
     +RANGULAIRE            (ISEQ) :',I6,/,' NOMBRE DE NOEUDS INTERNES A#F
     + CHAQUE TETRAEDRE              (ISETE) :',I6,/,' NOMBRE DE NOEUDS #F
     +INTERNES A CHAQUE PENTAEDRE              (ISEPE) :',I6,/,' NOMBRE #F
     +DE NOEUDS INTERNES A CHAQUE HEXAEDRE               (ISEHE) :',I6) #F
  220 FORMAT(/,' %% ERREUR ADPNOP : NOEUDS ET SOMMETS NE COINCIDENT PAS #F
     + (NCOPNP) :',I6)                                                  #F
C
      END
