      SUBROUTINE COLIB2(M,NFNOPO,NINOPO,NDIMES,NBS1,NA1,NBGRO,NBFR,
     +                  XYZ,NTNRS,NARET,XYZINT,NTFR,NSUP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MAILLAGE 2-D ET 3-D A PARTIR D'ELEMENTS GROSSIERS
C  ---   ( VERSION 1989 )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M            : LE SUPER TABLEAU
C  NF(NI)NOPO   : FICHIER ET NIVEAU DE LA S.D.S. NOPO
C  NDIMES       : DIMENSION DE L'ESPAGE ( 2 OU 3 )
C  NBS1         : NOMBRE DE SOMMETS DES ELEMENTS GROSSIERS
C  NA1          : NOMBRE D'ARETES DES ELEMENTS GROSSIERS
C  NBGRO        : NOMBRE D'ELEMENTS GROSSIERS
C  NBFR         : NOMBRE DE FACES AYANT UNE REFERENCE
C  XYZ(3,NBS1)  : TABLEAU DES COORDONNEES DU MAILLAGE GROSSIER
C  NTNRS(NBS1)  : TABLEAU DES NUMEROS DE REFERENCE DES SOMMETS
C  NARET(5,NA1) : TABLEAU DES ARETES DU MAILLAGE GROSSIER :
C           NARET(1,I) : SOMMET ORIGINE DE LA IEME ARETE
C           NARET(2,I) : SOMMET EXTREMITE
C           NARET(3,I) : CODE DE DECOUPAGE (0 OU 1)
C           NARET(4,I) : NOMBRE DE POINTS DE L'ARETE ( HORS EXTREMITES )
C           NARET(5,I) : NUMERO DE REFERENCE DE L'ARETE
C  XYZINT(3,?)  : TABLEAU DES COORDONNEES INTERMEDIAIRES DES ARETES
C  NTFR(6,NBFR) : TABLEAU DES FACES REFERENCEES DU MAILLAGE GROSSIER
C           NTFR(1,I)   : REFERENCE DE LA IEME FACE REFERENCEE
C           NTFR(2,I)   : TYPE DE LA FACE (3 OU 4)
C           NTFR(3-6,I) : LISTE DES SOMMETS DE LA FACE
C  NSUP(11,NBGRO) : TABLEAU DES ELEMENTS GROSSIERS
C           NSUP(1,I)   : TYPE DU IEME ELEMENT GROSSIER (2 A 7)
C           NSUP(2-9,I) : LISTE DES SOMMETS DE L'ELEMENT GROSSIER
C           NSUP(10,I)  : TYPE DES ELEMENTS FINIS DE DECOUPAGE (2 A 7)
C           NSUP(11,I)  : SOUS-DOMAINE DE L'ELEMENT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  :  PL. G INRIA 1988
C  ...................................................................
      DIMENSION M(*)
      INTEGER   NTNRS(NBS1),NARET(5,NA1),NTFR(6,NBFR),NSUP(11,NBGRO)
      INTEGER   NOP2(27)
      REAL      XYZ(3,NBS1),XYZINT(3,*)
      COMMON / TRAVA1 / NTITRE(20),NDATE(2),NOMCRE(6),IFILL(5)
      COMMON / TRAVAI / IM,LM,NOMTAB,NNN,NW(1020)
      COMMON / COLDEB / NPGROS,NPARET,NPFACE,NPINT
 1000 FORMAT(1X,3E10.3,3X,3E10.3)
 1002 FORMAT (1X,78('&')/' MODULE COLIB2 : ',20A4/,1X,78('&'))
 1003 FORMAT (1X,78('&')/' FIN DU MODULE COLIB2',/,1X,78('&'))
  100 FORMAT(/' NOMBRE DE SOMMETS FOURNIS         (NBS) : ',I6/
     +       ' NOMBRE D''ARETES FOURNIES           (NA) : ',I6/
     +       ' NOMBRE D''ELEMENTS FOURNIS       (NBGRO) : ',I6/
     +       ' NOMBRE DE FACES A REFERENCER     (NBFR) : ',I6)
  110 FORMAT(' S.D.S NOPO           (NFNOPO ET NINOPO) : ',2I6)
C
      IMPRE = IINFO('BAVARD')
      IMP   = IINFO('IMPRIMANTE')
      IF ( IMPRE .NE. 0 ) WRITE(IMP,1002) NTITRE
      IF ( IMPRE .GT. 2 ) THEN
         WRITE (IMP,110) NFNOPO,NINOPO
         WRITE (IMP,100) NBS1,NA1,NBGRO,NBFR
      END IF
C
      NPGROS = 0
      NPARET = 0
      NPFACE = 0
      NPINT  = 0
C     ----------------------------------------------------------------
C     ------                CALCUL DES RESSOURCES               ------
C     ----------------------------------------------------------------
      CALL COLRES(NBS1,NARET,NA1,NBGRO,NSUP,NES,LARET,
     +            LPOIN,NFS,LFACE,LVOL)
C     ----------------------------------------------------------------
C     ------       CREATION DU TABLEAU GENERAL DES ARETES       ------
C     ----------------------------------------------------------------
      NUMERO = NBS1 + 1
      LONG   = 2 * NA1 * LARET
      CALL READRE(1,'TARG',IARET,LONG,M,IRET)
      LONG   = 4 * NA1
      CALL READRE(1,'COAR',IACOA,LONG,M,IRET)
      LONG   = 3 * LPOIN
      CALL READRE(2,'TPOG',IAN4,LONG,M,IRET)
C
      CALL COLARE(NUMERO,NARET,NA1,NBS1,XYZ,XYZINT,M(IARET),M(IACOA),
     +            M(IACOA+2*NA1),M(IAN4),IMPRE)
C     ----------------------------------------------------------------
C     ------        CREATION DU TABLEAU DES SUPER ELEMENTS      ------
C     ----------------------------------------------------------------
      LONG   = NES * 11
      CALL READRE(1,'TELG',IAELG,LONG,M,IRET)
      CALL COLELS(NSUP,NBS1,NBGRO,M(IARET),M(IACOA),M(IACOA+2*NA1),NA1,
     +            NES,M(IAN4),M(IAELG),IMPRE)
C     ----------------------------------------------------------------
C     ------           CREATION DU TABLEAU DES FACES            ------
C     ------           POINTEUR : VOLUMES <--> FACES            ------
C     ------           POINTEUR : FACES   <--> ARETES           ------
C     ----------------------------------------------------------------
      LONG   = NFS * LFACE
      CALL READRE(1,'TFAG',IAFAG,LONG,M,IRET)
      LONG   = NFS
      CALL READRE(1,'COFA',IACODF,LONG,M,IRET)
      LONG   = NFS
      CALL READRE(1,'TAUX',IAAUX,LONG,M,IRET)
      LONG   = 4*NFS
      CALL READRE(1,'ARFA',IAARFA,LONG,M,IRET)
      LONG   = 6*NES
      CALL READRE(1,'FAVO',IAFAVO,LONG,M,IRET)
      CALL COLFAC(M,M,M(IAELG),NBS1,NES,M(IARET),M(IACOA),
     +            M(IACOA+2*NA1),NA1,M(IAN4),NTNRS,NTFR,NBFR,NUMERO,
     +            NFS,M(IACODF),M(IAFAG),M(IAFAVO),M(IAARFA),M(IAAUX),
     +            IAREFS,IMPRE)
      CALL TUER('TAUX',M)
      LONG   = NFS * LFACE
      CALL READRE(1,'TFAG',IAFAG,LONG,M,IRET)
      LONG   = 4*NFS
      CALL READRE(1,'ARFA',IAARFA,LONG,M,IRET)
C     ----------------------------------------------------------------
C     ------      COORDONNEES DES POINTS INTERNES DES FACES     ------
C     ----------------------------------------------------------------
      CALL COLCFA(M(IAFAG),NFS,M(IAARFA),M(IARET),NA1,M(IAN4),IMPRE)
C     ----------------------------------------------------------------
C     ------               DECOUPAGE DES ELEMENTS               ------
C     ------         ET GENERATION DES POINTS INTERNES          ------
C     ----------------------------------------------------------------
      LONG   = 3*LARET*LARET*LARET
C
      IF ( NDIMES .EQ. 2 ) LONG = 3*LARET*LARET
C 
      CALL READRE(1,'MATR',IAMAT,LONG,M,IRET)
      LONG   = 36*LVOL
      CALL READRE(1,'ELEM',IAELEM,LONG,M,IRET)
      LONG   = LVOL
      CALL READRE(1,'NCGE',IANCGE,LONG,M,IRET)
      CALL COLDEC(M(IAELG),NDIMES,NBGRO,M(IAFAVO),M(IAARFA),M(IAREFS),
     +            NBS1,M(IARET),NA1,M(IAFAG),NFS,NUMERO,M(IAMAT),
     +            M(IAN4),NOP2,M(IANCGE),M(IAELEM),NES,IMPRE)
      LONG   = NES
      CALL READRE(1,'NCGE',IANCGE,LONG,M,IRET)
      CALL TUER('MATR',M)
      CALL TUER('TARG',M)
      CALL TUER('COAR',M)
      CALL TUER('TELG',M)
      CALL TUER('TFAG',M)
      CALL TUER('COFA',M)
      CALL TUER('FAVO',M)
      CALL TUER('ARFA',M)
      CALL TUER('REFS',M)
C     ----------------------------------------------------------------
C     ------                  LA S.D. NOPO                      ------
C     ----------------------------------------------------------------
      IEX = - 1
      CALL COLNOP(M,M,NFNOPO,NINOPO,IEX,IEX,IEX,IEX,NOP2,M(IANCGE),
     +            M(IAELEM),NES,M(IAN4),NDIMES)
      CALL TUER('ELEM',M)
      CALL TUER('NCGE',M)
      CALL TUER('TPOG',M)
C     ----------------------------------------------------------------
      IF (IMPRE .NE. 0) WRITE(IMP,1003)
      END
