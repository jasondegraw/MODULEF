      SUBROUTINE QUACOO(M,XM,IMAX,JMAX,IOPT,COORLI,NREFS,NREFA,NDSDE,
     +                  NFNOPO,NINOPO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : MAILLER UN  'QUADRILATERE' COURBE .
C   ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   IN :
C   --
C   M,XM      : LE SUPER TABLEAU
C   IMAX,JMAX : NOMBRE DE POINTS DES COTES 'HORIZONTAUX','VERTICAUX'
C   IOPT      : 1 POUR GENERER DES QUADRILATERES
C               0 POUR GENERER DES TRIANGLES
C              -1 TRIANGLES ET TRAITEMENT DES COINS
C              -2 (-3) TRIANGLES , DECOUPAGE ORIENTE + COINS TRAITES
C              -4 (-5) TRIANGLES , DECOUPAGE ORIENTE
C   COORLI    : COORDONNEES DES POINTS DU CONTOUR
C   NREFS     : LEUR REFERENCE
C   NREFA     : LA REFERENCE DES ARETES ASSOCIEES
C   NDSDE     : NUMERO DU SOUS-DOMAINE
C   NF(NI)NOPO: FICHIER ET NIVEAU DE LA S.D.S. NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PL GEORGE . F HECHT .  INRIA 1983
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),XM(*),MCNOPO(19),COORLI(*),NREFA(*),NREFS(*),
     +          LNO5Q(17),LNO5T(28)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /ALNOPO/ NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                       NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                       NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
      EQUIVALENCE (NENOPO,MCNOPO(1))
C
C    IMPRESSION DU TITRE ET DES PARAMETRES D'ENTREE
C    ----------------------------------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,104) NTITRE
      IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,105) NFNOPO,NINOPO,IMAX,JMAX,
     +                    IOPT,NDSDE
      CALL TUERSD(M,'NOPO',NINOPO,1)
C    INITIALISATIONS  -----
      NSF     = 2 * (IMAX+JMAX-2)
      NEF     = 2 * (IMAX+JMAX-4)
      IF ( IMAX .EQ. 2  .OR.  JMAX .EQ. 2 ) NEF = MAX(IMAX,JMAX) - 1
      NS      =      IMAX*JMAX
      NQUA    =     (IMAX-1)*(JMAX-1)
      IF ( IOPT .LE. 0 ) THEN
         NTRI = 2*NQUA
         NQUA = 0
         NEF  = 2*NEF
      ELSE
         NTRI = 0
      END IF
      NE   = NTRI + NQUA
C
C    ADRESSAGES DIVERS ET VARIES
C    ---------------------------                          XPOI  -----
      IAXPOI = 0
      LXPOI  = NS
      NXPOI  = ICHAR4('XPOI')
      CALL READRE(2,CHAR4(NXPOI),IAXPOI,LXPOI,M,IRET)
C                                                         YPOI  -----
      IAYPOI = 0
      NYPOI  = ICHAR4('YPOI')
      CALL READRE(2,CHAR4(NYPOI),IAYPOI,LXPOI,M,IRET)
C
C    IMPRESSIONS D ENTREE
C    --------------------
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,103) IMAX,JMAX
      IF ( IMPRE .GT. 2 ) CALL IMPCO(COORLI,NSF)
C                                                         NO4S  -----
      IA4S   = 0
      LONG4  = 2 * IMAX * JMAX
      NOM4   = ICHAR4('NO4S')
      CALL READRE(2,CHAR4(NOM4),IA4S,LONG4,M,IRET)
C
C    TRAITEMENT  ( CHANGER L ORDRE )
C    -------------------------------
      DO 33 I=1,NSF
         IF ( I-1 ) 24,24,25
   24    J = 1
C         K = 1
         GO TO 32
   25    IF ( I-IMAX ) 26,26,27
   26    J = (I-1)*JMAX + 1
C         K = JMAX + 2*I - 3
         GO TO 32
   27    IF ( I-IMAX-JMAX+1 ) 28,28,29
   28    J = (IMAX-1)*JMAX + I - IMAX + 1
C         K = JMAX + IMAX - 3 + I
         GO TO 32
   29    IF ( I - 2*IMAX - JMAX + 2 ) 30,31,31
   30    MM  = 2*IMAX + JMAX - 2 - I
         J  = (MM+1)*JMAX
C         K  = JMAX + 2*MM
         GO TO 32
   31    J  = NSF - I + 2
C         K  = J
   32    XM( IA4S + 2*J-2 ) = COORLI(2*I - 1 )
         XM( IA4S + 2*J-1 ) = COORLI(2*I )
   33 CONTINUE
C
C    LES COORDONNEES DE TOUS LES POINTS
C    ----------------------------------
      DO 34 J=1,NSF
         XM( IAXPOI + J - 1 ) = COORLI( 2*J - 1 )
         XM( IAYPOI + J - 1 ) = COORLI( 2*J )
   34 CONTINUE
      CALL COCARR(IMAX,JMAX,M(IA4S),M(IAXPOI),M(IAYPOI))
      CALL TUER(CHAR4(NXPOI),M)
      CALL TUER(CHAR4(NYPOI),M)
C
C    IOPT=1  SI ON VEUT UNIQUEMENT DES QUADRILATERES  ( < 0 SINON )
C    --------------------------------------------------------------
C                                                         NO5S  -----
      IA5S   = 0
      LQT    = 17
      IF ( IOPT .NE. 1 ) LQT = 28
      LONG5  = LQT * (IMAX-1) * (JMAX-1)
      NOM5   = ICHAR4('NO5S')
      CALL READRE(1,CHAR4(NOM5),IA5S,LONG5,M,IRET)
C
      IASAUV = IA5S
      DO 20 IK =1, IMAX-1
         DO 20 JK = 1,JMAX-1
            NUM1 = JMAX * ( IK - 1 ) + JK
C          NUMERO DES POINTS ET REFERENCES       -----
            CALL CONSN5(NUM1,NDSDE,IMAX,JMAX,LNO5Q,NREFS,NREFA,L5)
            IF ( IOPT .EQ. 1 ) THEN
C             COMPRESSER LNO5Q ET REMPLIR NOP5   -----
               CALL COMNO5(LNO5Q,1,M(IA5S),L5)
               IA5S = IA5S + L5
            ELSE
C             CHOIX DE LA DIAGONALE POUR COUPER  -----
               IAOPT = IABS( IOPT )
               CALL TRIANQ(NUM1,IMAX,JMAX,M(IA4S),IAOPT,ICOUP)
C             COUPER 1 QUADRANGLE EN 2 TRIANGLES -----
               CALL N5QN5T(LNO5Q,LNO5T,ICOUP)
C             COMPRESSER LNO5T ET REMPLIR NOP5   -----
               CALL COMNO5(LNO5T(1),1,M(IA5S),L5)
               IA5S = IA5S + L5
               CALL COMNO5(LNO5T(15),1,M(IA5S),L5)
               IA5S = IA5S + L5
            END IF
   20    CONTINUE
         L5S = IA5S - IASAUV
         CALL READRE(1,CHAR4(NOM5),IASAUV,L5S,M,IRET)
C
C    LA S.D.S. NOPO
C    --------------
      CALL INICSD(M,'NOPO',NINOPO,MCNOPO,19,NNOPO,IANOPO)
C
C    ADRESSAGE ET CHARGEMENT DE NOP0
C    -------------------------------
      LNOP0 = MAX0(LNOP0,32)
      CALL READRE(1,CHAR4(NNOP0),IANOP0,LNOP0,M,N)
      NTNOPO = 0
      CALL INTAB0('NOPO',NINOPO,NTNOPO,M(IANOP0))
C
C    ADRESSAGES  ET REMPLISSAGE PARTIEL DE NOP2
C    ------------------------------------------
      LNOP2 = MAX0(LNOP2,27)
      CALL READRE(1,CHAR4(NNOP2),IANOP2,LNOP2,M,N)
      DO 1 J=1,27
         M( IANOP2 + J - 1 ) = 0
    1 CONTINUE
      M( IANOP2     ) = 2
      NDSR = 0
      DO 2 J=1,NSF
         NDSR = MAX(NDSR,NREFS(J),NREFA(J))
    2 CONTINUE
      M( IANOP2 + 1 ) = NDSR
      M( IANOP2 + 2 ) = NDSDE
      NCOPNP   = 1
      M( IANOP2 + 3 ) = NCOPNP
      M( IANOP2 + 4 ) = NE
      M( IANOP2 + 7 ) = NTRI
      M( IANOP2 + 8 ) = NQUA
      M( IANOP2 + 13) = NEF
      M( IANOP2 + 14) = NS
      M( IANOP2 + 21) = NS
      M( IANOP2 + 22) = 2
      M( IANOP2 + 23) = LPGDN(M(IASAUV),NE,NCOPNP)
      M( IANOP2 + 25) = L5S
      M( IANOP2 + 26) = 1
C
C    ADRESSAGE DE NOP3
C    -----------------
      LNOP3 = 0
C
C    NOP4
C    ----
      LNOP4  = LONG4
      IANOP4 = IA4S
      CALL RENOMM(CHAR4(NOM4),CHAR4(NNOP4),IA4S,LNOP4,M)
C
C    NOP5
C    ----
      LNOP5  = L5S
      IANOP5 = IASAUV
      CALL RENOMM(CHAR4(NOM5),CHAR4(NNOP5),IASAUV,LNOP5,M)
C
C    SAUVEGARDE
C    ----------
      CALL SDSAUV(M,'NOPO',NFNOPO,NINOPO,MCNOPO,19,NNOPO,IANOPO,
     +                     NMENOP)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,106)
C
C 100 FORMAT(1X,78('%')/' LENGTH AVAILABLE FOR ARRAY (',A4,') =',       #GB
C    +       I6,' NECESSARY LENGTH =',I6/1X,78('%'))                    #GB
C 101 FORMAT(' %%  RESTART QUACOO WITH THE VALUES BELOW')               #GB
C 103 FORMAT(' NUMBER OF VERTICES ON THE HORIZONTAL SIDES (IMAX) :',I6/ #GB
C    +       ' NUMBER OF VERTICES ON THE VERTICAL SIDES   (JMAX) :',I6) #GB
C 104 FORMAT(/1X,78('&')/' MODULE QUACOO : ',20A4/1X,78('&')/)          #GB
C 105 FORMAT(' D.S. NOPO              (NFNOPO ET NINOPO) : ',2I6/       #GB
C    +       ' NUMBER OF POINTS ON SIDES 1 AND 3  (IMAX) : ',I6/        #GB
C    +       ' NUMBER OF POINTS ON SIDES 2 AND 4  (JMAX) : ',I6/        #GB
C    +       ' GENERATING OPTION FOR THE ELEMENTS (IOPT) : ',I6/        #GB
C    +       ' SUB-DOMAIN NUMBER                 (NDSDE) : ',I6)        #GB
C 106 FORMAT(/1X,78('&')/' END OF MODULE QUACOO '/1X,78('&')/)          #GB
C
  100 FORMAT(1X,78('%')/' LONGUEUR DISPONIBLE DU TABLEAU(',A4,') =',    #F
     +       I6,' LONGUEUR NECESSAIRE =',I6/1X,78('%'))                 #F
  101 FORMAT(' %%  RELANCER QUACOO AVEC LES VALEURS  CI DESSUS')        #F
  103 FORMAT(' NOMBRE DE SOMMETS SUR LES COTES HORIZONTAUX (IMAX) :',I6/#F
     +       ' NOMBRE DE SOMMETS SUR LES COTES VERTICAUX   (JMAX) :',I6)#F
  104 FORMAT(1X,78('&')/' MODULE QUACOO : ',20A4/1X,78('&')/)           #F
  105 FORMAT(' S.D.S. NOPO           (NFNOPO ET NINOPO) : ',2I6/        #F
     +       ' NOMBRE DE POINTS DU COTE 1 ET 3   (IMAX) : ',I6/         #F
     +       ' NOMBRE DE POINTS DU COTE 2 ET 4   (JMAX) : ',I6/         #F
     +       ' OPTION DE GENERATION DES ELEMENTS (IOPT) : ',I6/         #F
     +       ' NUMERO DE SOUS DOMAINE           (NDSDE) : ',I6)         #F
  106 FORMAT(1X,78('&')/' FIN DU MODULE QUACOO '/1X,78('&')/)           #F
C
      END
