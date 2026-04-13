      SUBROUTINE DOELE2(M,XM,NFMAIL,NMTMAX,ICO1,NPROJ,NTDC,LTDC,
     +   NTSC,LTSC,NTFC,LTFC,NIMAIL,NMAI,IAMAI,FONINT,FFRONT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  DOELE2 : CREATION DES TABLEAUX MAIL ET COOR DE LA SD MAIL ET COOR
C  ------   LA SD NOPO EXISTE ( NOPOEX > 0 )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C   M,XM   : LE SUPER TABLEAU
C   NFMAIL : NUMERO DE FICHIER SI STOCKAGE DE LA SD MAIL
C   NMTMAX : NOMBRE DE MOTS MAX POUR STOCKER LES COEFFICIENTS DES
C            TABLEAUX ASSOCIES A UN ELEMENT
C   ICO1   : OPTION DE CALCUL DES COORDONNEES DES POINTS (CF COMACO)
C   NPROJ  : 1 SI PROJECTION DEMANDEE , 0 SINON
C   NTDC   : TABLEAUX DES NUMEROS DES SOUS DOMAINES COURBES
C   LTDC   : LONGUEUR DE NTDC
C   NTSC   : .................... DE REFERENCES DES SURFACES COURBES
C   LTSC   : LONGUEUR DE NTSC
C   NTFC   : ...................................... LIGNES COURBES
C   LTFC   : LONGUEUR DE NTFC
C   NIMAIL : NIVEAU DE LA SD MAIL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : DANIELE LEROY IRIA 39 63 55 59
C  ...................................................................
      CHARACTER*4 CHAR4,NELD,NELD2,NELC,NELC2
      LOGICAL FONINT
      EXTERNAL FFRONT
      DIMENSION M(*),XM(*),MCMAIL(67),NO(9),CX(9),CY(9),CZ(9),
     +          CB(9),CXX(9),CYY(9),CZZ(9),NTDC(*),NTSC(*),NTFC(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTX(28),LONREE,IMPRE,IFILL(3)
      COMMON/ALMAIL/NEMAIL,
     +       NMAI0,IAMAI0,LMAI0,NMAI1,IAMAI1,LMAI1,NMAI2,IAMAI2,LMAI2,
     +       NMAI3,IAMAI3,LMAI3,NMAI4,IAMAI4,LMAI4,NMAI5,IAMAI5,LMAI5,
     +       NMAI6,IAMAI6,LMAI6,NMAI7,IAMAI7,LMAI7,NMAI8,IAMAI8,LMAI8,
     +       NMAI9,IAMAI9,LMAI9,NMAIA,IAMAIA,LMAIA,NMAIB,IAMAIB,LMAIB,
     +       NMAIC,IAMAIC,LMAIC,NMAID,IAMAID,LMAID,NMAIE,IAMAIE,LMAIE,
     +       NMAIF,IAMAIF,LMAIF,NMAIG,IAMAIG,LMAIG,NMAIH,IAMAIH,LMAIH,
     +       NMAII,IAMAII,LMAII,NMAIJ,IAMAIJ,LMAIJ,NMAIK,IAMAIK,LMAIK,
     +       NMAIL,IAMAIL,LMAIL
      COMMON/ALCOOR/NECOOR,
     +       NCOO0,IACOO0,LCOO0,NCOO1,IACOO1,LCOO1,NCOO2,IACOO2,LCOO2,
     +       NCOO3,IACOO3,LCOO3,NCOO4,IACOO4,LCOO4
      COMMON/ALNOPO/NENOPO,
     +       NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,NNOP2,IANOP2,LNOP2,
     +       NNOP3,IANOP3,LNOP3,NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      COMMON/DOELE/NNSTO,IANSTO,LNSTO,NCST0,IACST0,LCST0,NCST1,
     +       IACST1,LCST1,NNST2,IANST2,LNST2,NCST2,IACST2,LCST2
      EQUIVALENCE(MCMAIL(1),NEMAIL)
 5000 FORMAT(' ICRET = ',I6,' ICREQ = ',I6,' IACOOR = ',I6)
 5010 FORMAT(/,' %% ERREUR DOELE2 : L''ELEMENT NUMERO ',I6,' DE CODE',
     +  ' GEOMETRIQUE ',I6,/,20X,' DE NOM ',2A,' EST D''UN TYPE NON',
     +  ' DEFINI')
 5090 FORMAT(/,' %% ERREUR DOELE2 : SUPER-TABLEAU M TROP PETIT '/)
 5110 FORMAT(/,' %% ERREUR DOELE2 : LA PROJECTION N''EST PROGRAMMEE',
     +         ' QUE POUR LES ELEMENTS TRIDIM')
 5120 FORMAT(/' %% ERREUR DOELE2 : NDIM = 1 , PROJECTION IMPOSSIBLE')
 5015 FORMAT(/' %% ERREUR DOELE2 : ELEMENT ',I6,' : CODE GEOMETRIQUE',I6
     +       ,' , NOM ',3A4,' DE ',I6,' NOEUDS' /'   NUMERO DE TYPE '
     +       ,I6,' IL DOIT AVOIR  ',I6,' NOEUDS'/
     +        '   VOIR FICHE TECHNIQUE DE L''ELEMENT '/
     +        '   REVOIR LE MAILLAGE ET-OU LES TYPES D''ELEMENTS')
C
      IMPR1  = ABS(IMPRE)
      NTYELM = M(IAMAI2+2)
      NE     = M(IAMAI3)
      NOPFI  = M(IAMAI2+11)
      NCOPNP = M(IAMAI2+7)
      NDIM   = M(IAMAI2)
      NDIM1  = M(IANOP2)
      NP     = M(IAMAI3+2)
      NOE    = M(IAMAI3+1)
      NCOPN1 = M(IANOP2+3)
C
      NPOMAX = 0
      DO 1 I=1,NTYELM
         NPOMAX = MAX( NPOMAX , M(IAMAIE+I-1) )
    1 CONTINUE
C
      LCOOR = NDIM * NP
      IF ( ICO1 .EQ. 2 ) THEN
         NSEG  = M(IANOP2+6)
         NTRI  = M(IANOP2+7)
         NQUA  = M(IANOP2+8)
         NTET  = M(IANOP2+9)
         NPENT = M(IANOP2+10)
         NHEX  = M(IANOP2+11)
         LCOOR = NDIM*(NP+(NPOMAX-2)*NSEG+(NPOMAX-3)*NTRI+(NPOMAX-4)*
     +           NQUA+(NPOMAX-4)*NTET+(NPOMAX-6)*NPENT+(NPOMAX-8)*NHEX)
      ELSE IF ( ICO1 .EQ. 3 ) THEN
              LCOOR = NDIM * NOE
      END IF
C
      NCOOR  = ICHAR4('COOR')
      IACOOR = 0
      CALL READRE(2,CHAR4(NCOOR),IACOOR,LCOOR,M,NRET)
C
C    RESERVATION DE TABLEAUX DANS LE CAS, EXISTENCE DE NOPO ET ICO1
C    ----------------------------------------------------------------
      IF ( ICO1   .LE. 1 ) GO TO 2
C      NVAL = M(IANOP2+13)
C      IF ( LTDC .GT. 0 ) NVAL=NE
       NVAL=NE
      IANSTO = 0
      LNSTO  = NVAL * NPOMAX * 2
      NNSTO  = ICHAR4(':NST')
      LONG   = 2 * LNSTO
      CALL READRE(1,CHAR4(NNSTO),IANSTO,LONG,M,NRET)
      IANST2 = IANSTO + LNSTO
      IACST0 = 0
      LCST0  = LNSTO * NDIM * 0.5
      NCST0  = ICHAR4(':CS0')
      LONG   =  3 * LCST0
      CALL READRE(2,CHAR4(NCST0),IACST0,LONG,M,NRET)
      IACST1 = IACST0 + LCST0
      IACST2 = IACST1 + LCST0
      M(IANSTO) = 0
      M(IANST2) = 0
C
    2 IF ( ICO1 .EQ. 1  .OR.  ICO1 .EQ. 2 ) THEN
          NDI = MIN(NDIM,NDIM1)
          NCS = NDIM - NDIM1
          DO 4 I=1,NP
             DO 3 K=1,NDI
                XM(IACOOR+NDIM*(I-1)+K-1) = XM(IANOP4+NDIM1*(I-1)+K-1)
    3        CONTINUE
             IF ( NCS .GT. 0 ) XM(IACOOR+NDIM*(I-1)+NDIM-1) = 0.
    4     CONTINUE
      END IF
C
C    ON ADRESSE UN TABLEAU NMAIL   ( MAXTAM PUIS AJUSTAGE )
C
      CALL MAXTAM(M,IAMAIL,LMAIL)
      CALL READRE(7,CHAR4(NMAIL),IAMAIL,LMAIL,M,NRET)
      LMAILS = LMAIL
      IMAILS = IAMAIL
C
      NMMAEL = 0
      IF ( ICO1 .EQ. 2 ) NPOINT = NP
C
C CALCUL DE L ADRESSE DES COORDONNEES DU 1-ER SOMMET DE L ELEMENT DE
C REFERENCE . LES POINTS SONT RANGES DANS L ORDRE :
C     SOMMETS , POINTS DES ARETES , POINTS INTERNES
C
      ICRET = 0
      ICREQ = 0
      ICRTE = 0
      ICREP = 0
      ICREH = 0
      DO 5 I=1,NTYELM
         ICXXX = IAMAIJ + M( IAMAIH - 1 + I )
         ICXXX = M(ICXXX) + IAMAIK
         NCGE = M(IAMAIC+I-1)
         IF ( NCGE .EQ. 3 ) THEN
C           TRIANGLE
            ICRET = ICXXX
         ELSE IF ( NCGE .EQ. 4 ) THEN
C                QUADRANGLE
                 ICREQ = ICXXX
         ELSE IF ( NCGE .EQ. 5 ) THEN
C                TETRAEDRE
                 ICRTE = ICXXX
         ELSE IF ( NCGE .EQ. 6 ) THEN
C                PENTAEDRE
                 ICREP = ICXXX
         ELSE IF ( NCGE .EQ. 7 ) THEN
C                HEXAEDRE
                 ICREH = ICXXX
         END IF
    5 CONTINUE
      IF (IMPRE .LE. -5  ) WRITE (IMPRIM,5000) ICRET,ICREQ,IACOOR
C
C    ******************************************************************
C    BOUCLE SUR LES ELEMENTS
C    ******************************************************************
C    IA5  : ADRESSE COURANTE DANS LE TABLEAU NOP5
C    IAM  : ADRESSE COURANTE DANS LE TABLEAU MAIL
C
      IA5 = IANOP5
C
      IF (NOPFI .NE. 0) THEN
C
C    OUVERTURE D'UN FICHIER TAMPON
C
         CALL TRUNIT (NFDATA)
         CALL OUVRIS(NFDATA,' ','SCRATCH,UNFORMATTED',0)
         REWIND(NFDATA)
      ENDIF
      IAM = IMAILS - 1
      DO 52 I=1,NE
         IF(IMPR1.LE.8.AND.I.GT.10) IMPR1=MIN(7,IMPR1)
         IF(NOPFI.NE.0 .AND. NFMAIL.NE.0) IAM = IMAILS - 1
         IAM1 = IAM
C       DONNEES FOURNIES PAR NOPO
         NCGE  = M(IA5     )
         NMAE  = M(IA5 + 1 )
         NDSDE = M(IA5 + 2 )
         NDS   = MAX(NDSDE,1)
         NNO   = M(IA5 + 3 )
         M(IAM + 1 ) = I
         M(IAM + 3 ) = NMAE
         M(IAM + 4 ) = NDSDE
         M(IAM + 6 ) = NNO
         IAM  = IAM + 7
         IA5  = IA5 + 4
C       LES NOEUDS DE L ELEMENT COURANT
         CALL TRTATA(M(IA5),M(IAM),NNO)
         IAMN = IAM
         IAM  = IAM + NNO
         IA5P = IA5
         IA5  = IA5 + NNO
C
C    NSEL : NOMBRE DE SOMMETS DE L ELEMENT
C    -------------------------------------
         NSEL = NBSOME(NCGE)
C
C  RECHERCHE DU NUMERO DU TYPE DE L ELEMENT EN FONCTION DE LA GEOMETRIE
C  , DU FAIT QU IL EST FRONTALIER OU NON ET QUE LES VALEURS
C  DES NUMEROS DE REFERENCE INDIQUENT QUE L ELEMENT EST COURBE
C  --------------------------------------------------------------------
         IF ( LTDC .NE. 0 ) THEN
            DO 7 L=1,LTDC
               IF ( NDS .EQ. NTDC(L) ) GO TO 14
    7       CONTINUE
         END IF
C      ADRESSE DE INING OU NPO SELON NCOPNP
         IA5N = IA5
         IF ( NCOPN1 .LT. 1 ) THEN
            NPO  = M(IA5)
            IA5N = IA5N + NPO + 1
            IA5  = IA5 + 1
            IA5P = IA5
         END IF
         IF ( NCGE .LE. 2  .OR.  NCGE .GE. 10 ) GO TO 8
         IF ( LTFC .EQ. 0  .AND.  LTSC .EQ. 0 ) GO TO 8
         IF ( NMAE .NE. 0 ) GO TO 10
    8    NCGE1 = MIN(NCGE,8)
         NELD  = CHAR4(M(IAMAI3+4*NCGE1+(NDS-1)*32))
         NELD2 = CHAR4(M(IAMAI3+4*NCGE1+1+(NDS-1)*32))
         DO 9 L=1,NTYELM
            IF ( NELD  .EQ. CHAR4(M(IAMAIB+4*(L-1)+1)) .AND.
     +           NELD2 .EQ. CHAR4(M(IAMAIB+4*L-2))   ) GO TO 16
    9    CONTINUE
         WRITE (IMPRIM,5010) I,NCGE,NELD,NELD2
         STOP
C
C       TEST SI L ELEMENT EST DROIT OU COURBE
C       -------------------------------------
   10    CONTINUE
         NMAEB = NMAE - NSEL - 1
         IF ( NMAEB .EQ. 0 ) GO TO 8
         DO 13 L=1,NMAEB
            IF ( LTFC .NE. 0 ) THEN
               DO 11 K=1,LTFC
                  IF ( (M(IA5N + L ) - NTFC(K))  .EQ.  0 ) GO TO 14
   11          CONTINUE
            END IF
            IF ( LTSC .NE. 0 ) THEN
               DO 12 K=1,LTSC
                  IF ( (M(IA5N + L ) - NTSC(K))  .EQ.  0 ) GO TO 14
   12          CONTINUE
            END IF
   13    CONTINUE
         GO TO 8
C       L'ELEMENT EST COURBE
   14    NELC  = CHAR4(M(IAMAI3+2+4*NCGE+(NDS-1)*32))
         NELC2 = CHAR4(M(IAMAI3+3+4*NCGE+(NDS-1)*32))
         DO 15 L=1,NTYELM
            IF ( NELC  .EQ. CHAR4(M(IAMAIB+4*(L-1)+1))  .AND.
     +           NELC2 .EQ. CHAR4(M(IAMAIB+4*L-2)) )  GO TO 16
   15    CONTINUE
         WRITE (IMPRIM,5010) I,NCGE,NELC,NELC2
         STOP
C
C       ICTEL : TYPE DE L ELEMENT
C       -------------------------
   16    ICTEL = L
         NNO1  = M(IAMAID+L-1)
         IF ( NNO .NE. NNO1 ) THEN
            NBIBL = M(IAMAIB+L-1)
            NOM1  = M(IAMAIB+L)
            NOM2  = M(IAMAIB+L+1)
            WRITE (IMPRIM,5015) I,NCGE,NBIBL,NOM1,NOM2,NNO,L,NNO1
            STOP
         END IF
         M(IAM1 + 2 ) = ICTEL
         NTALIR = M(IAMAIF-1+ICTEL)
         M(IAM1 + 5 ) = NTALIR
         IF ( NMAE .EQ. 0 ) M(IAM1 + 5 ) = NTALIR - 1
         NTALIR = NTALIR - 1
C
C       LES POINTS DE L ELEMENT COURANT SI DIFFERENT DES NOEUDS
C       -------------------------------------------------------
         IF ( NCOPNP .EQ. 1 ) THEN
            NPO = NNO
                              ELSE
C           NCOPNP = 0
            NPO = M(IAMAIE+ICTEL-1)
            M(IAM ) = NPO
            IAM = IAM + 1
            CALL TRTATA(M(IA5),M(IAM),NSEL)
            IAMN = IAM
            IA5  = IA5 + NSEL
C
C       ADJONCTION DES POINTS NON SOMMETS
C       ---------------------------------
C       CAS ICO1 = 2
            IF ( ICO1 .EQ. 1 ) GO TO 29
            NL = NSEL + 1
            IF ( NL .GT. NPO ) GO TO 29
            DO 17 J=NL,NPO
               NPOINT = NPOINT + 1
               M(IAM + J - 1 ) = NPOINT
   17       CONTINUE
         END IF
C
C       CALCUL DES COORDONNEES DES POINTS NON SOMMETS
C       ---------------------------------------------
         IF ( ICO1 .EQ. 1  .OR.  NCOPN1 .EQ. 1 ) GO TO 29
         IF ( ICO1 .EQ. 2 ) GO TO 19
C       ICO1=3   COORDONNEES DES POINTS DANS NOUVELLE NUMEROTATION
         IA5  = IA5 + NSEL
         DO 18 J=1,NSEL
            NUP = M(IA5P + J - 1 )
            NUN = M(IAMN + J - 1 )
            NCS = NDIM - NDIM1
            NDI = MIN(NDIM,NDIM1)
            DO 18 K=1,NDI
               XM(IACOOR+NDIM*(NUN-1)+K-1)=XM(IANOP4+NDIM1*(NUP-1)+K-1)
               IF ( NCS .GT. 0 ) XM(IACOOR+NDIM*(NUN-1)+NDIM-1) = 0.
   18    CONTINUE
C       NL1 POINTS NE SONT PAS SOMMETS
C       ------------------------------
   19    NL1 = NPO - NSEL
         IF ( NL1 .LE. 0 ) GO TO 29
C
         IF ( NDIM .EQ. 2 ) THEN
            DO 20 J=1,NSEL
               NL    = M(IAMN + J - 1 )
               NO(J) = NL
               CX(J) = XM(IACOOR-2+2*NL)
               CY(J) = XM(IACOOR-1+2*NL)
   20       CONTINUE
            NSEL1     = NSEL + 1
            NO(NSEL1) = M(IAMN + 1 )
            CX(NSEL1) = CX(1)
            CY(NSEL1) = CY(1)
                           ELSE
            DO 21 J=1,NSEL
               NL    = M(IAMN + J - 1 )
               NO(J) = NL
               CX(J) = XM(IACOOR-3+3*NL)
               CY(J) = XM(IACOOR-2+3*NL)
               CZ(J) = XM(IACOOR-1+3*NL)
   21       CONTINUE
            NSEL1     = NSEL + 1
            NO(NSEL1) = M(IAMN + 1 )
            CX(NSEL1) = CX(1)
            CY(NSEL1) = CY(1)
            CZ(NSEL1) = CZ(1)
         END IF
C
         IF ( NDIM .EQ. 2 ) THEN
            IF ( NCGE .EQ. 3 ) THEN
C              NDIM = 2   TRIANGLE DROIT
               DO 22 J=4,NPO
                  X1 = XM(ICRET+(J-1)*2)
                  Y1 = XM(ICRET+(J-1)*2+1)
                  X = (CX(2)-CX(1))*X1+(CX(3)-CX(1))*Y1+CX(1)
                  Y = (CY(2)-CY(1))*X1+(CY(3)-CY(1))*Y1+CY(1)
C                 NUMERO DU POINT
                  INO = M(IAMN + J - 1 )
                  IAC=IACOOR+2*(INO-1)
                  XM(IAC)=X
                  XM(IAC+1)=Y
   22          CONTINUE
                               ELSE
C              NDIM = 2   QUADRANGLE DROIT
               DO 23 J=5,NPO
                  X1=XM(ICREQ+(J-1)*2)
                  Y1=XM(ICREQ+(J-1)*2+1)
                  X=CX(1)*(1.D0-X1)*(1.D0-Y1)+CX(2)*X1*(1.D0-Y1)+
     +              CX(3)*X1*Y1+CX(4)*(1.D0-X1)*Y1
                  Y=CY(1)*(1.D0-X1)*(1.D0-Y1)+CY(2)*X1*(1.D0-Y1)+
     +              CY(3)*X1*Y1+CY(4)*(1.D0-X1)*Y1
                  INO = M(IAMN + J  - 1 )
                  IAC=IACOOR+2*(INO-1)
                  XM(IAC)=X
                  XM(IAC+1)=Y
   23          CONTINUE
            END IF
                              ELSE
            IF ( NCGE .EQ. 3 ) THEN
C              NDIM = 3    TRIANGLE DROIT
               DO 24 J=4,NPO
                  X1=XM(ICRET+(J-1)*3)
                  Y1=XM(ICRET+(J-1)*3+1)
                  X=(CX(2)-CX(1))*X1+(CX(3)-CX(1))*Y1+CX(1)
                  Y=(CY(2)-CY(1))*X1+(CY(3)-CY(1))*Y1+CY(1)
                  Z=(CZ(2)-CZ(1))*X1+(CZ(3)-CZ(1))*Y1+CZ(1)
C                 NUMERO DU POINT
                  INO = M(IAMN + J  - 1 )
                  IAC=IACOOR+3*(INO-1)
                  XM(IAC)=X
                  XM(IAC+1)=Y
                  XM(IAC+2)=Z
   24          CONTINUE
            ELSE IF ( NCGE .EQ. 4 ) THEN
C              NDIM = 3     QUADRANGLE DROIT
               DO 25 J=5,NPO
                  X1=XM(ICREQ+(J-1)*3)
                  Y1=XM(ICREQ+(J-1)*3+1)
                  X=CX(1)*(1.D0-X1)*(1.D0-Y1)+CX(2)*X1*(1.D0-Y1)+
     +              CX(3)*X1*Y1+CX(4)*(1.D0-X1)*Y1
                  Y=CY(1)*(1.D0-X1)*(1.D0-Y1)+CY(2)*X1*(1.D0-Y1)+
     +              CY(3)*X1*Y1+CY(4)*(1.D0-X1)*Y1
                  Z=CZ(1)*(1.D0-X1)*(1.D0-Y1)+CZ(2)*X1*(1.D0-Y1)+
     +              CZ(3)*X1*Y1+CZ(4)*(1.D0-X1)*Y1
                  INO = M(IAMN + J  - 1 )
                  IAC=IACOOR+3*(INO-1)
                  XM(IAC)=X
                  XM(IAC+1)=Y
                  XM(IAC+2)=Z
   25          CONTINUE
            ELSE IF ( NCGE .EQ. 5 ) THEN
C              NDIM = 3    TETRAEDRE
               DO 26 J=5,NPO
                  X1=XM(ICRTE+(J-1)*3)
                  Y1=XM(ICRTE+(J-1)*3+1)
                  Z1=XM(ICRTE+(J-1)*3+2)
                  X=CX(1)*(1-X1-Y1-Z1)+CX(2)*X1+CX(3)*Y1+CX(4)*Z1
                  Y=CY(1)*(1.-X1-Y1-Z1)+CY(2)*X1+CY(3)*Y1+CY(4)*Z1
                  Z=CZ(1)*(1.-X1-Y1-Z1)+CZ(2)*X1+CZ(3)*Y1+CZ(4)*Z1
                  INO = M(IAMN + J  - 1 )
                  IAC=IACOOR+3*(INO-1)
                  XM(IAC)=X
                  XM(IAC+1)=Y
                  XM(IAC+2)=Z
   26          CONTINUE
            ELSE IF ( NCGE .EQ. 6 ) THEN
C              NDIM = 3    PENTAEDRE
               DO 27 J=7,NPO
                  X1=XM(ICREP+(J-1)*3)
                  Y1=XM(ICREP+(J-1)*3+1)
                  Z1=XM(ICREP+(J-1)*3+2)
                  X=CX(1)*(1.-Z1)*(1.-X1-Y1)+CX(2)*(X1)*(1.-Z1)
     +             +CX(3)*Y1*(1.-Z1)+CX(4)*Z1*(1.-X1-Y1)+CX(5)*Z1*X1
     +             +CX(6)*Y1*Z1
                  Y=CY(1)*(1.-Z1)*(1.-X1-Y1)+CY(2)*(X1)*(1.-Z1)
     +             +CY(3)*Y1*(1.-Z1)+CY(4)*Z1*(1.-X1-Y1)+CY(5)*Z1*X1
     +             +CY(6)*Y1*Z1
                  Z=CZ(1)*(1.-Z1)*(1.-X1-Y1)+CZ(2)*(X1)*(1.-Z1)
     +             +CZ(3)*Y1*(1.-Z1)+CZ(4)*Z1*(1.-X1-Y1)+CZ(5)*Z1*X1
     +             +CZ(6)*Y1*Z1
                  INO = M(IAMN + J  - 1 )
                  IAC=IACOOR+3*(INO-1)
                  XM(IAC)=X
                  XM(IAC+1)=Y
                  XM(IAC+2)=Z
   27          CONTINUE
            ELSE IF ( NCGE .EQ. 7 ) THEN
C              NDIM = 3    HEXAEDRE
               DO 28 J=9,NPO
                  X1=XM(ICREH+(J-1)*3)
                  Y1=XM(ICREH+(J-1)*3+1)
                  Z1=XM(ICREH+(J-1)*3+2)
                  X=CX(1)*(1.-X1)*(1.-Y1)*(1.-Z1)+CX(2)*(X1)*(1.-Z1)*
     +              (1.-Y1)+CX(3)*Y1*X1*(1.-Z1)+CX(4)*(1.-Z1)*Y1*(1.-X1)
     +              +CX(5)*Z1*(1.-X1)*(1.-Y1)+CX(6)*Z1*X1*(1.-Y1)
     +              +CX(7)*X1*Y1*Z1+CX(8)*Y1*Z1*(1.-X1)
                  Y=CY(1)*(1.-X1)*(1.-Y1)*(1.-Z1)+CY(2)*(X1)*(1.-Z1)*
     +              (1.-Y1)+CY(3)*Y1*X1*(1.-Z1)+CY(4)*(1.-Z1)*Y1*(1.-X1)
     +              +CY(5)*Z1*(1.-X1)*(1.-Y1)+CY(6)*Z1*X1*(1.-Y1)
     +              +CY(7)*X1*Y1*Z1+CY(8)*Y1*Z1*(1.-X1)
                  Z=CZ(1)*(1.-X1)*(1.-Y1)*(1.-Z1)+CZ(2)*(X1)*(1.-Z1)*
     +              (1.-Y1)+CZ(3)*Y1*X1*(1.-Z1)+CZ(4)*(1.-Z1)*Y1*(1.-X1)
     +              +CZ(5)*Z1*(1.-X1)*(1.-Y1)+CZ(6)*Z1*X1*(1.-Y1)
     +              +CZ(7)*X1*Y1*Z1+CZ(8)*Y1*Z1*(1.-X1)
                  INO = M(IAMN + J  - 1 )
                  IAC = IACOOR + 3*(INO-1)
                  XM(IAC)   = X
                  XM(IAC+1) = Y
                  XM(IAC+2) = Z
   28          CONTINUE
            END IF
         END IF
   29    CONTINUE
         IF ( NCOPNP .EQ. 0 ) IAM = IAM + NPO
C
C    LECTURE DES TABLEAUX ASSOCIES A L ELEMENT DANS LES 2 CAS
C    ---------------------------------------------------------
         IF ( NTALIR .GT. 0 ) THEN
            IMM=M(IAMAII-1+ICTEL)+IAMAIJ
C           IMM POINTE SUR LE 1-ER MOT DU 1-ER TABLEAU
            DO 33 J=1,NTALIR
               NTTE=M(IMM)
               NITE=M(IMM+1)
               LL=1
               DO 32 JJ=1,NITE
                  LL=LL*M(IMM+1+JJ)
   32          CONTINUE
               CALL LECTAB(M,M,M,M,NTTE,1,IAM,LL,JN)
               IAM = IAM + LL
               IMM=IMM+2+NITE
   33       CONTINUE
         END IF
C      CONTROLE PREVENTIF ET APPROCHE DE DEPASSEMENT
         LMAIL = IAM - IAM1 + 1
         IF ( LMAIL .GT. LMAILS ) THEN
            WRITE (IMPRIM,5090)
            STOP
         END IF
         IF ( NMAE   .EQ. 0 ) GO TO 34
         INING = M(IA5)
         CALL TRTATA(M(IA5),M(IAM),NMAE)
         IA5 = IA5 + NMAE
C
         GO TO 35
   34    IF(NDIM.EQ.2) GO TO 50
   35    IF ( NPROJ .EQ. 0  .OR. INING .EQ. 3 ) GO TO 50
         NL = NSEL + 1
         IF(NPO.LT.NL) GO TO 50
C
         IF ( NDIM .EQ. 1 ) THEN
            WRITE (IMPRIM,5120)
            STOP
         END IF
         IF ( NDIM .EQ. 3 ) GO TO 44
C
C    PROJECTION SUR ARETE COURBE
C    --------------------------
C    NDIM=2
         IF ( LTFC .EQ. 0 ) GO TO 50
         IF ( NSEL .EQ. 3 ) THEN
C           TRIANGLE
            DO 39 J=NL,NPO
               CB(2)=XM(ICRET+2*(J-1))
               CB(3)=XM(ICRET+2*(J-1)+1)
               CB(1)=1.D0-CB(2)-CB(3)
               DO 36 JJ=1,3
                  IF ( CB(JJ) .GT. 1.E-4 ) GO TO 36
C                 LE POINT EST SUR L ARETE IC
                  IC=JJ+1
   36          CONTINUE
               IF ( IC .EQ. 4 ) IC=1
               IFR = M(IA5N + IC )
               DO 37 ITE=1,LTFC
                  IF(IFR.EQ.NTFC(ITE)) GO TO 38
   37          CONTINUE
               GO TO 39
   38          IAC=IACOOR+2*(M(IAMN+ J - 1 )-1)
               CALL PROJEC(M,X,Y,CX(IC),CY(IC),CX(IC+1),CY(IC+1),
     +                     XM(IAC),XM(IAC+1),IFR,IC,I,FONINT,FFRONT)
               XM(IAC)=X
               XM(IAC+1)=Y
   39       CONTINUE
         ELSE IF ( NSEL .EQ. 4 ) THEN
C
C          QUADRANGLE
C          ----------
            DO 43 J=NL,NPO
C              ELEMENT DE REFERENCE
               X=XM(ICREQ+2*(J-1))
               Y=XM(ICREQ+2*(J-1) +1)
C              VALEURS DES FONCTIONS CARACTERISTIQUES DES COTES
               CB(1)=Y
               CB(2)=(1.D0-X)
               CB(3)=(1.D0-Y)
               CB(4)=X
               DO 40 JJ=1,4
                  IF ( CB(JJ) .GT. 1.E-4 ) GO TO 40
C                 LE POINT EST SUR L ARETE IC
                  IC=JJ
   40          CONTINUE
               IFR = M(IA5N + IC )
               DO 41 ITE=1,LTFC
                  IF ( IFR .EQ. NTFC(ITE) ) GO TO 42
   41          CONTINUE
               GO TO 43
   42          IAC=IACOOR
               IAC=IAC+2*(M(IAMN+ J - 1 )-1)
               CALL PROJEC(M,X,Y,CX(IC),CY(IC),CX(IC+1),CY(IC+1),
     +                     XM(IAC),XM(IAC+1),IFR,IC,I,FONINT,FFRONT)
               XM(IAC)=X
               XM(IAC+1)=Y
   43       CONTINUE
         END IF
         GO TO 50
C
C    PROJECTION NDIM=3 SUR SURFACE ,SOUS DOMAINE OU LIGNE COURBE
C    ------------------------------------------------------------
   44    IF ( NCGE .GT. 4  .AND.  NMAE .EQ. 0 ) GO TO 50
         GO TO (50,50,45,45,48,48,48,50),NCGE
C
   45    IF ( LTDC .EQ. 0  .AND.  NMAE .EQ. 0 ) GO TO 50
         DO 46 ISDC=1,LTDC
            IF ( NTDC(ISDC) .EQ. NDSDE ) GO TO 47
   46    CONTINUE
         IF ( NMAE .EQ. 0 ) GO TO 50
   47    NSDC = NDSDE
         IF ( NSEL .EQ. 3 ) THEN
C
C           TRIANGLE
C           --------
            CALL DOPR3T(M,M,I,NCGE,NDSDE,INING,NMAE,NSEL,NPO,NSDC,
     +                  NTFC,LTFC,CX,CY,CZ,ICRET,IACOOR,IAMN-1,IA5N,IAM)
         ELSE IF ( NSEL .EQ. 4 ) THEN
C
C           QUADRANGLE
C           ----------
            CALL DOPR3Q(M,M,I,NCGE,NDSDE,INING,NMAE,NSEL,NPO,NSDC,
     +                  NTFC,LTFC,CX,CY,CZ,ICREQ,IACOOR,IAMN-1,IA5N,IAM)
         END IF
         GO TO 50
   48    IF ( NCGE .EQ. 5 ) THEN
C
C           TETRAEDRE
C           ---------
            CALL DOPR3R(M,M,I,NCGE,NDSDE,INING,NMAE,NSEL,NPO,NTSC,LTSC,
     +                  NTFC,LTFC,CX,CY,CZ,ICRTE,IACOOR,IAMN-1,IA5N,IAM)
         ELSE IF ( NCGE .EQ. 6 ) THEN
C
C           PENTAEDRE
C           ---------
            CALL DOPR3P(M,M,I,NCGE,NDSDE,INING,NMAE,NSEL,NPO,NTSC,LTSC,
     +                  NTFC,LTFC,CX,CY,CZ,ICREP,IACOOR,IAMN-1,IA5N,IAM)
         ELSE IF ( NCGE .EQ. 7 ) THEN
C
C           HEXAEDRE
C           --------
            CALL DOPR3H(M,M,I,NCGE,NDSDE,INING,NMAE,NSEL,NPO,NTSC,LTSC,
     +                  NTFC,LTFC,CX,CY,CZ,ICREH,IACOOR,IAMN-1,IA5N,IAM)
         END IF
C
   50    CONTINUE
         IAM = IAM + NMAE
         N   = IAM - IAM1 + 1
         NMMAEL = MAX(NMMAEL,N)
         IAM = IAM - 1
         IF ( NOPFI .EQ. 0 ) GO TO 52
         WRITE(NFDATA) N,(M(IAM1+II),II=1,N)
   52 CONTINUE
C
C    POINTS NON ENCORE PROJETE
C    -------------------------
      IF ( ICO1 .LE. 1 ) GO TO 53
      CALL DOCOMP(M,M(IACST0),M(IACST1),M(IACST2),M(IANSTO),M(IANST2))
C
      CALL TUER(':NST',M)
      CALL TUER(':CS0',M)
C
C    AJUSTAGE DU NOMBRE DE MOTS DE MAIL
C    ----------------------------------
   53 LMAIL = IAM - IMAILS + 1
      IF ( NOPFI .EQ. 1 ) THEN
         LMAIL  = NMMAEL
         NEMAIL = NEMAIL + NE
                          ELSE
         M(IAMAI2+9)  = NMMAEL
         M(IAMAI2+10) = LMAIL
         IF ( ICO1 .EQ. 2 ) M(IAMAI3+2) = NPOINT
         IF ( ICO1 .EQ. 3 ) M(IAMAI3+2) = NOE
         IAMAI = 0
      END IF
      IAMAIL = IMAILS
      CALL READRE(7,CHAR4(NMAIL),IAMAIL,LMAIL,M,NRET)
      CALL SDSAUV(M,'MAIL',NFMAIL,NIMAIL,MCMAIL,67,NMAI,IAMAI,
     +                  NMELMA)
      IF (NOPFI .NE. 0) THEN
        REWIND(NFDATA)
        DO 54 J =  1 ,NE
          READ(NFDATA) LE ,(M(IAMAIL +I - 1) ,I = 1 ,LE)
          WRITE(NFMAIL) LE ,(M(IAMAIL +I - 1) ,I = 1 ,LE)
   54   CONTINUE
        CLOSE(NFDATA)
      ENDIF
      END
