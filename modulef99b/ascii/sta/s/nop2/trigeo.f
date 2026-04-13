      SUBROUTINE TRIGEO(M,XM,COORD,NREFS,NREFA,NTRMAX,NSMAX,NSD,
     +                  NDSDE,COMPR,NFNOPO,NINOPO)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MODULE DE TRIANGULATION AUTOMATIQUE A PARTIR DE LA DONNEE DES
C  ---   SOMMETS FRONTALIERS . POUR LES DOMAINES NON SIMPLEMENT CONNEXES
C        UNE COUPURE S' AVERE NECESSAIRE.
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M,XM   : LE SUPER TABLEAU
C  COORD  : TABLEAU DES COORDONNEES DES SOMMETS DU CONTOUR
C  NREFS  : LEUR REFERENCE
C  NREFA  : LES REFERENCES DES ARETES DU CONTOUR
C  NTRMAX : NOMBRE MAXIMUM DE TRIANGLES GENERES.
C  NSMAX  :   ''      ''      SOMMETS     ''
C  NSD    : NOMBRE DE SOMMETS DE DEPART.
C  NDSDE  : NUMERO DU SOUS-DOMAINE
C  COMPR  : VRAI SI AU MOINS 2 SOMMETS DE DEPART SONT IDENTIQUES
C           CE QUI CONDUIT A COMPRIMER LE TABLEAU COORD
C           FAUX SINON
C  NF(NI)NOPO : FICHIER ET NIVEAU DE LA S.D.S. NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : A. PERRONNET PL. GEORGE
C  ...................................................................
      CHARACTER*4 CHAR4
      LOGICAL COMPR
      DIMENSION M(*),XM(*),COORD(*),NREFS(*),NREFA(*),MCNOPO(19)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /ALNOPO / NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                        NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                        NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      COMMON/TRAVA1/NTITRE(20),NDAN(8),LONREE,IMPRE,IFIL(3)
      EQUIVALENCE (NENOPO,MCNOPO(1))
  100 FORMAT(1X,78('&')/' MODULE TRIGEO : ',20A4/1X,78('&')/)
  101 FORMAT(' NOMBRE DE SOMMETS DE DEPART           (NSD) : ',I6/
     +' IL EXISTE AU MOINS UN COUPLE DE SOMMETS IDENTIQUES : ',L2/
     +' S.D.S. NOPO                     (NFNOPO ET NINOPO) : ',2I6/
     +' NUMERO DE SOUS DOMAINE                     (NDSDE) : ',I6)
  200 FORMAT(/' TABLEAU DES COORDONNEES DES SOMMETS INITIAUX '/)
  300 FORMAT(/,' TABLEAU DES NUMEROS DES FRONTIERES DES SOMMETS INITIAUX
     + : '// 5(1X,'NREFS(',I3,') =',I3))
  400 FORMAT(/,' TABLEAU DES NUMEROS DES FRONTIERES DES ARETES INITIALES
     + : '// 5(1X,'NREFA(',I3,') =',I3))
  500 FORMAT(1X,78('&')/' FIN DU MODULE TRIGEO  '/1X,78('&')/)
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) NTITRE
      IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,101) NSD,COMPR,NFNOPO,NINOPO,
     +                    NDSDE
      CALL TUERSD(M,'NOPO',NINOPO,1)
C
C   ADRESSAGES
C   ----------                                      NPRE  -----
      LTAB = 2 * NSMAX
      IANPRE = 0
      NNPRE  = ICHAR4('NPRE')
      CALL READRE(1,CHAR4(NNPRE),IANPRE,LTAB,M,ISORT)
      IASUIV = IANPRE + NSMAX
C                                                   ANGV  -----
      LTAB = 3 * NSMAX
      IAANGV =0
      NANGV  = ICHAR4('ANGV')
      CALL READRE(2,CHAR4(NANGV),IAANGV,LTAB,M,ISORT)
      IAANGI = IAANGV + NSMAX
      IADLON = IAANGI + NSMAX
C
      IF ( IMPRE .LE. 2 ) GO TO 2
      WRITE (IMPRIM,200)
      CALL IMPCO(COORD,NSD)
      NSD1 = NSD + 1
      WRITE (IMPRIM,300) (I,NREFS(I),I=1,NSD1)
      WRITE (IMPRIM,400) (I,NREFA(I),I=1,NSD)
C
    2 CONTINUE
C                                                   NO4S  -----
      LONG4  = 2 * NSMAX
      IA4S   = 0
      NOM4   = ICHAR4('NO4S')
      CALL READRE(2,CHAR4(NOM4),IA4S,LONG4,M,ISORT)
      NSD2 = 2 * NSD
      CALL TRTATA(COORD,XM(IA4S),NSD2)
C                                                   NO5S  -----
      LONG5  = 14 * NTRMAX
      IA5S   = 0
      NOM5   = ICHAR4('NO5S')
      CALL READRE(1,CHAR4(NOM5),IA5S,LONG5,M,ISORT)
C                                                   LIST  -----
      LLIST  = 2 * NSD
      IALIST = 0
      NLIS   = ICHAR4('LIST')
      CALL READRE(1,CHAR4(NLIS),IALIST,LLIST,M,ISORT)
C
      NTR = NTRMAX
      NSO = NSMAX
      CALL TRIAU1(M(IANPRE),M(IASUIV),M(IAANGV),M(IAANGI),M(IADLON),
     +            XM(IA4S),NREFS,NREFA,NTR,NSO,NSD,NDSDE,COMPR,
     +            NEF,IMPRE,M(IALIST),M(IA5S))
C
      CALL TUER(CHAR4(NNPRE),M)
      CALL TUER(CHAR4(NLIS),M)
      CALL TUER(CHAR4(NANGV),M)
C                                                   NO4S  -----
      LONG4  = 2 * NSO
      CALL READRE(2,CHAR4(NOM4),IA4S,LONG4,M,ISORT)
C                                                   NO5S  -----
      IA5SAV = IA5S
      IA5SS   = IA5S
      LONG5  = 0
      DO 3 J=1,NTR
         CALL COMNO5(M(IA5S),1,M(IA5SS),L5)
         LONG5 = LONG5 + L5
         IA5S  = IA5S + 14
         IA5SS = IA5SS + L5
    3 CONTINUE
      CALL READRE(1,CHAR4(NOM5),IA5SAV,LONG5,M,ISORT)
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
      DO 4 J=1,27
         M( IANOP2 + J - 1 ) = 0
    4 CONTINUE
      M( IANOP2     ) = 2
      NDSR = 0
      DO 5 J=1,NSD
         NDSR = MAX(NDSR,NREFS(J),NREFA(J))
    5 CONTINUE
      M( IANOP2 + 1 ) = NDSR
      M( IANOP2 + 2 ) = NDSDE
      NCOPNP   = 1
      M( IANOP2 + 3 ) = NCOPNP
      M( IANOP2 + 4 ) = NTR
      M( IANOP2 + 7 ) = NTR
      M( IANOP2 + 8 ) = 0
      M( IANOP2 + 13) = NEF
      M( IANOP2 + 14) = NSO
      M( IANOP2 + 21) = NSO
      M( IANOP2 + 22) = 2
      M( IANOP2 + 23) = LPGDN(M(IA5SAV),NTR,NCOPNP)
      M( IANOP2 + 25) = LONG5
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
      LNOP5  = LONG5
      IANOP5 = IA5SAV
      CALL RENOMM(CHAR4(NOM5),CHAR4(NNOP5),IASAUV,LNOP5,M)
C
C    SAUVEGARDE
C    ----------
      CALL SDSAUV(M,'NOPO',NFNOPO,NINOPO,MCNOPO,19,NNOPO,IANOPO,
     +                     NMENOP)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,500)
      END
