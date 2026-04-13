      SUBROUTINE TRICOO(M,XM,IMAX,COORLI,NREFS,NREFA,NDSDE,
     +                  NFNOPO,NINOPO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MAILLAGE 2-D POUR UN TRIANGLE COURBE ( CF. QUACOO POUR LE
C  ---   CAS DU QUADRANGLE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M,XM         : LE SUPER TABLEAU
C  IMAX         : NOMBRE DE POINTS PAR COTE
C  COORLI(*)    : LES COORDONNEES DES POINTS DES 3 ARETES DU CONTOUR
C  NREFS,NREFA    : REFERENCE DES POINTS ET DES ARETES INITIALES
C  NDSDE        : NUMERO DE SOUS-DOMAINE
C  NF(NI)NOPO   : FICHIER ET NIVEAU DE LA S.D.S. NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  :  PL. G INRIA 1990
C  ...................................................................
      DIMENSION M(*),XM(*)
      REAL COORLI(2,*)
      INTEGER NREFS(*),NREFA(*),NTNRS(3),IND(3),NOP2(27)
      COMMON / TRAVA1 / NTITRE(20),NDATE(2),NOMCRE(6),IFILL(5)
      COMMON / TRAVAI / IM,LM,NOMTAB,NNN,NW(1020)
      COMMON / COLDEB / NPGROS,NPARET,NPFACE,NPINT
C
  104 FORMAT(1X,78('&')/' MODULE TRICOO : ',20A4/1X,78('&')/)
  105 FORMAT(' S.D.S. NOPO           (NFNOPO ET NINOPO) : ',2I6/
     +       ' NOMBRE DE POINTS DES COTES        (IMAX) : ',I6/
     +       ' NUMERO DE SOUS DOMAINE           (NDSDE) : ',I6)
  106 FORMAT(1X,78('&')/' FIN DU MODULE TRICOO '/1X,78('&')/)
C
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('IMPRIMANTE')
C
C    IMPRESSION DU TITRE ET DES PARAMETRES D'ENTREE
C    ----------------------------------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,104) NTITRE
      IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,105) NFNOPO,NINOPO,IMAX,NDSDE
      CALL TUERSD(M,'NOPO',NINOPO,1)
C    INITIALISATIONS  ET RESSOURCES   ------
      LARET = IMAX + 3
      LPOIN = 3 + 3*(IMAX -2) + (IMAX-2)**2
      LFACE = (IMAX-2)**2 + 7
      LVOL  = (IMAX-1)**2
C
C      NDIMES = 2
      NBS1   = 3
      NA1    = 3
      NES    = 1
      NFS    = 1
      NBFR   = 0
C     --- TABLEAU "XYZ" = COORLI POUR LES 3 SOMMETS ---
      LONG = 3 * NBS1
      CALL READRE(2,'XYZS',IAXYZ,LONG,M,IRET)
      IND(1) = 1
      IND(2) = IMAX
      IND(3) = 2 * IMAX - 1
      DO 1 I=1,NBS1
         I1 = IND(I)
         XM(IAXYZ + 3*(I-1))      = COORLI(1,I1)
         XM(IAXYZ + 3*(I-1) + 1 ) = COORLI(2,I1)
         XM(IAXYZ + 3*(I-1) + 2 ) = 0.
    1 CONTINUE
C     --- TABLEAU "NTNRS"  DE NREFS ---
      NTNRS(1) = NREFS(1)
      NTNRS(2) = NREFS(IMAX)
      NTNRS(3) = NREFS(2*IMAX-1)
C     --- TABLEAU "NARET"  A CONSTRUIRE ---
      LONG = 15
      CALL READRE(1,'TNAR',INARET,LONG,M,IRET)
      IAR = INARET
      M( IAR )     = 1
      M( IAR + 1 ) = 2
      M( IAR + 2 ) = 1
      M( IAR + 3 ) = IMAX - 2
      M( IAR + 4 ) = NREFA(1)
      IAR = IAR + 5
      M( IAR )     = 2
      M( IAR + 1 ) = 3
      M( IAR + 2 ) = 1
      M( IAR + 3 ) = IMAX - 2
      M( IAR + 4 ) = NREFA(IMAX)
      IAR = IAR + 5
      M( IAR )     = 3
      M( IAR + 1 ) = 1
      M( IAR + 2 ) = 1
      M( IAR + 3 ) = IMAX - 2
      M( IAR + 4 ) = NREFA(2*IMAX-1)
C     --- TABLEAU "XYZINT" = COORLI POUR LES POINTS INTERMEDIARES ---
      LONG = 3 * LPOIN
      CALL READRE(2,'XYZI',IAXYZI,LONG,M,IRET)
      IND(1) = 2
      IND(2) = IMAX + 1
      IND(3) = 2 * IMAX
      I = 0
      DO 2 J=1,3
         I1 = IND(J)
         DO 2 K=1,IMAX-2
            I = I + 1
            XM(IAXYZI + 3*(I-1))      = COORLI(1,I1+K-1)
            XM(IAXYZI + 3*(I-1) + 1 ) = COORLI(2,I1+K-1)
            XM(IAXYZI + 3*(I-1) + 2 ) = 0.
    2 CONTINUE
C     ---  TABLEAU "NTFR" = VIDE ==> IND ---
C     ---  TABLEAU "NSUP"  A CONSTRUIRE ---
      LONG = 11
      CALL READRE(1,'NSUP',IASUP,LONG,M,IRET)
      M( IASUP     ) = 3
      M( IASUP + 1 ) = 1
      M( IASUP + 2 ) = 2
      M( IASUP + 3 ) = 3
      M( IASUP + 9 ) = 3
      M( IASUP + 10 ) = NDSDE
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
      CALL COLARE(NUMERO,M(INARET),NA1,NBS1,M(IAXYZ),M(IAXYZI),
     +            M(IARET),M(IACOA),M(IACOA+2*NA1),M(IAN4),IMPRE)
C     ----------------------------------------------------------------
C     ------        CREATION DU TABLEAU DES SUPER ELEMENTS      ------
C     ----------------------------------------------------------------
      LONG   = NES * 11
      CALL READRE(1,'TELG',IAELG,LONG,M,IRET)
      CALL COLEL1(M(IASUP),NBS1,M(IARET),M(IACOA),M(IACOA+2*NA1),NA1,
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
     +            M(IACOA+2*NA1),NA1,M(IAN4),NTNRS,IND,NBFR,NUMERO,
     +            NFS,M(IACODF),M(IAFAG),M(IAFAVO),M(IAARFA),M(IAAUX),
     +             IAREFS,IMPRE)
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
      CALL READRE(1,'MATR',IAMAT,LONG,M,IRET)
      LONG   = 36*LVOL
      CALL READRE(1,'ELEM',IAELEM,LONG,M,IRET)
      LONG   = LVOL
      CALL READRE(1,'NCGE',IANCGE,LONG,M,IRET)
      NDIMES = 2
      CALL TRICO1(M(IAELG),NDIMES,M(IAFAVO),M(IAARFA),NTNRS,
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
      IF (IMPRE .NE. 0) WRITE(IMPRIM,106)
      END
