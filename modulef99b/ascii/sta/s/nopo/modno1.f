      SUBROUTINE MODNO1(M,XM,DM,ICHOIX,NUMTAB,COOR,NAME,
     +                  IVAL,CVAL,RVAL,DVAL,NFNOPE,NINOPE,NFNOPS,NINOPS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : MODIFIER DES COORDONNEES OU DES VALEURS D'UN TABLEAU
C   ---   DE LA SD NOPO
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   IN  :
C   --
C   M      : LE SUPER-TABLEAU DE TRAVAIL
C   ICHOIX : MODIFICATION DE COORDONNEES          (0)
C                         DE VALEURS D'UN TABLEAU (1)
C   NUMTAB : NUMERO DES POINTS CONCERNES OU INDICE DES VALEURS A CHANGER
C   COOR   : LES NDIM NOUVELLES VALEURS POUR CHAQUE POINT
C   NAME   : LE NOM DU TABLEAU A MODIFIER
C   (I C R D)VAL : LES NOUVELLES VALEURS SELON LE TYPE
C   NF(NI)NOPE : NUMERO ET NIVEAU DU FICHIER SUPPORT DE LA S.D.E.NOPO
C   NF(NI)NOPS : NUMERO ET NIVEAU DU FICHIER SUPPORT DE LA S.D.S.NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL. GEORGE (1983)
C  .....................................................................
      CHARACTER*4 CHAR4,NAMTAB
      DIMENSION M(*),XM(*),NZNOPO(19),COOR(*),NUMTAB(*),IVAL(*),RVAL(*)
      DOUBLE PRECISION DVAL(*),DM(*)
      INTEGER CVAL(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,N1020(1020)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,
     +              IMPLEC,INILEC,IFILL
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NZNOPO(1),NENOPO)
  110 FORMAT(' NUMERO DU FICHIER NOPO EN ENTREE  (NFNOPE) : ',I6,/,
     +       ' SON NIVEAU                        (NINOPE) : ',I6,/,
     +       ' NUMERO DU FICHIER NOPO RESULTAT   (NFNOPS) : ',I6,/,
     +       ' SON NIVEAU                        (NINOPS) : ',I6)
  115 FORMAT(' NOM DU TABLEAU A MODIFIER       (NAME-OLD) :   ',A)
  125 FORMAT(' NOM DU TABLEAU APRES MODIFICATIONS  (NAME) :   ',A)
  135 FORMAT(' %% ERREUR MODNO1 : TABLEAU NON RETROUVE ')
  120 FORMAT(1X,78('&')/' MODULE MODNO1 : ',20A4/1X,78('&')/)
  130 FORMAT(/,' MODIFICATION DES COORDONNEES DE CERTAINS POINTS',/)
  140 FORMAT(' NOUVELLES COORDONNEES DU POINT ',I6,' : ',2G15.7)
  100 FORMAT(' NOUVELLES COORDONNEES DU POINT ',I6,' : ',G15.7)
  150 FORMAT(' NOUVELLES COORDONNEES DU POINT ',I6,' : ',3G15.7)
  160 FORMAT(/,' MODIFICATION DE VALEURS DANS UN TABLEAU ',/)
  170 FORMAT(2X,A4,' ( ',I6,' )   : ',I6)
  180 FORMAT(2X,A4,' ( ',I6,' )   : ',A4)
  190 FORMAT(2X,A4,' ( ',I6,' )   : ',G15.7)
  210 FORMAT(1X,78('&')/' FIN DU MODULE MODNO1 '/1X,78('&')/)
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,120) NTITRE
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,110) NFNOPE,NINOPE,NFNOPS,NINOPS
C
C    RESTAURATION DE LA S.D.E. NOPO EN M.C.
C    --------------------------------------
      IF ( NINOPE .NE. NINOPS ) CALL TUERSD(M,'NOPO',NINOPS,1)
      CALL SDREST(M,'NOPO',NFNOPE,NINOPE,NZNOPO,19,
     +            NCNO1,ICNO1)
C
C    EN VUE DE LA SAUVEGARDE
C    -----------------------
      IF ( NINOPE .NE. NINOPS ) THEN
         CALL COPISD(M,'NOPO',6,NINOPE,NCNO1,ICNO1,NINOPS,NCNO2,ICNO2)
         CALL INICSD(M,'NOPO',NINOPS,NZNOPO,19,NCNO2,ICNO2)
                                ELSE
         NCNO2 = NCNO1
         ICNO2 = ICNO1
      END IF
C
C    CHOIX DE LA MODIFICATION
C    ------------------------
      IF ( ICHOIX .EQ. 0 ) THEN
         IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,130)
C    COORDONNEES DE CERTAINS POINTS
         NDIM   = M(IANOP2)
C
         J = 1
    1    CONTINUE
         IND = NUMTAB(J)
         IF ( IND .EQ. 0 ) GO TO 3
         IADS = IANOP4 + NDIM * ( IND - 1 )
         IADE = NDIM * ( J - 1 )
         IF ( NDIM .EQ. 1 ) THEN
            XM( IADS     ) = COOR( IADE + 1 )
            IF ( IMPRE .GT. 4 ) WRITE (IMPRIM,100) IND,XM( IADS )
         ELSE IF ( NDIM .EQ. 2 ) THEN
            XM( IADS     ) = COOR( IADE + 1 )
            XM( IADS + 1 ) = COOR( IADE + 2 )
            IF ( IMPRE .GT. 4 ) WRITE (IMPRIM,140) IND,
     +                          XM( IADS ),XM( IADS + 1 )
         ELSE IF ( NDIM .EQ. 3 ) THEN
            XM( IADS     ) = COOR( IADE + 1 )
            XM( IADS + 1 ) = COOR( IADE + 2 )
            XM( IADS + 2 ) = COOR( IADE + 3 )
            IF ( IMPRE .GT. 4 ) WRITE (IMPRIM,150) IND,
     +                          XM( IADS ),XM( IADS + 1 ),XM( IADS + 2 )
         END IF
         J = J + 1
         GO TO 1
      ELSE IF ( ICHOIX .EQ. 1 ) THEN
         IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,160)
         NAMTAB = CHAR4(NAME)
         NAMTAB = CHAR4(INCANO(NAMTAB,NINOPE,3))
         IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,115) NAMTAB
C    VALEURS D'UN TABLEAU
         CALL TROUVE(NTYP,CHAR4(NAME),IATAB,LTAB,NRET,M)
         IF ( IATAB .EQ.  0 ) THEN
            WRITE (IMPRIM,135)
            STOP
         END IF
         NAMTAB = CHAR4(NAME)
         IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,125) NAMTAB
         J = 1
    2    CONTINUE
         IND = NUMTAB(J)
         IF ( IND .EQ. 0 ) GO TO 3
         IF ( NTYP .EQ. 1 ) THEN
            M( IATAB + IND - 1 ) = IVAL(J)
            IF ( IMPRE .GT. 4 ) WRITE (IMPRIM,170) NAME,IND,IVAL(J)
         ELSE IF ( NTYP .EQ. 2 ) THEN
            XM( IATAB + IND - 1 ) = RVAL(J)
            IF ( IMPRE .GT. 4 ) WRITE (IMPRIM,190) NAME,IND,RVAL(J)
         ELSE IF ( NTYP .EQ. 4 ) THEN
            M( IATAB + IND - 1 ) = CVAL(J)
            IF ( IMPRE .GT. 4 ) WRITE (IMPRIM,180) NAME,IND,CVAL(J)
         ELSE IF ( NTYP .EQ. 5 ) THEN
            DM( IATAB + IND - 1 ) = DVAL(J)
            IF ( IMPRE .GT. 4 ) WRITE (IMPRIM,190) NAME,IND,DVAL(J)
         END IF
         J = J + 1
         GO TO 2
      END IF
C
C   SAUVEGARDE
C   ----------
    3 CONTINUE
C
      CALL SDSAUV(M,'NOPO',NFNOPS,NINOPS,NZNOPO,19,NCNO2,ICNO2,
     +              NMENOP)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,210)
      END
