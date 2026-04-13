      SUBROUTINE COLNOP(M,XM,NFNOPS,NINOPS,NFNOPE,NINOPE,
     +                  NCNOPE,ICNOPE,NOP2,NCGEL,ELEM,NE,XYZG,NDIM)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CREER LA S.D. NOPO
C     ---   SI NFNOPE = - 1 ( APPEL DE COLIB2 : CREATION EX NIHILO )
C           SINON  ( APPEL DE RETRIN : CREATION A PARTIR DE NINOPE )
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER M(*),NOP2(*),ELEM(36,*),NCGEL(*)
      REAL    XM(*),XYZG(3,*)
      CHARACTER*4 CHAR4
      INTEGER NZNOPO(19)
C
      COMMON/ALNOPO/NNOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                    NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                    NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NZNOPO(1),NNOPO)
C
C     ------   PREPARATION EN VUE DE LA SAUVEGARDE   ------
C
      IF ( NFNOPE .NE. - 1 ) THEN
C        ---   A PARTIR DE NINOPE :
         IF ( NINOPS .NE. NINOPE ) THEN
           CALL COPISD(M,'NOPO',6,NINOPE,NCNOPE,ICNOPE,NINOPS,NCS,ICS)
           CALL INICSD(M,'NOPO',NINOPS,NZNOPO,19,NCS,ICS)
         ELSE
           NCS = NCNOPE
           ICS = ICNOPE
         END IF
      ELSE
C        ---   POUR COLIB2 :
         CALL INICSD(M,'NOPO',NINOPS,NZNOPO,19,NCS,ICS)
         LNOP0 = 32
         CALL READRE(1,CHAR4(NNOP0),IANOP0,LNOP0,M,ISORT)
         CALL INTAB0('NOPO',NINOPS,0,M(IANOP0))
      END IF
C     -----------------
C     ---   TABLEAU 2 :
C     -----------------
      LNOP2   = 27
      CALL READRE(1,CHAR4(NNOP2),IANOP2,LNOP2,M,ISORT)
      NOP2(1)  = NDIM
      NOP2(4)  = 1
      NOP2(23) = 2
      NOP2(24) = -100
      NOP2(26) = -100
      NOP2(27) = 1
C     -----------------
C     ---   TABLEAU 4 :
C     -----------------
      NP      = NOP2(22)
      LNOP4   = NDIM * NP
      CALL READRE(2,CHAR4(NNOP4),IANOP4,LNOP4,M,ISORT)
      IF ( NDIM .EQ. 2 ) THEN
         DO 42 I=1,NP
            DO 42 K=1,2
               XM( IANOP4 + 2*(I-1) + K - 1 ) = XYZG(K,I)
   42    CONTINUE
      ELSE
         DO 43 I=1,NP
            DO 43 K=1,3
               XM( IANOP4 + 3*(I-1) + K - 1 ) = XYZG(K,I)
   43    CONTINUE
      END IF
C     -----------------
C     ---   TABLEAU 5 :
C     -----------------
      CALL MAXTAM(M,IAMAX,LMAX)
      CALL READRE(1,CHAR4(NNOP5),IANOP5,LMAX,M,ISORT)
      LPGDN = 0
      NE    = NOP2(5)
      IA    = IANOP5
      NREF  = 0
      DO 50 I=1,NE
         NCGE = NCGEL(I)
         NBSO = NBSOME(NCGE)
         NBAR = NBARET(NCGE)
         NBFA = NBFACE(NCGE)
         M( IA ) = NCGE
         IA = IA + 1
         IANMAE = IA
         IA = IA + 1
         M( IA ) = ELEM(9,I)
         IA = IA + 1
         M( IA ) = NBSO
         IA = IA + 1
         MAXIP  = 0
         MINIP  = ELEM(1,I)
         DO 51 J=1,NBSO
            M( IA ) = ELEM(J,I)
            MAXIP   = MAX( MAXIP, M(IA) )
            MINIP   = MIN( MINIP, M(IA) )
            IA = IA + 1
   51    CONTINUE
         LPGDNE = MAXIP - MINIP
         INING = ELEM(10,I)
         IF ( INING .EQ. 0 ) THEN
            NMAE = 0
            M( IANMAE ) = NMAE
         ELSE IF ( INING .EQ. 3 ) THEN
            NMAE = NBSO + 1
            M( IA ) = INING
            IA = IA + 1
            DO 31 J=1,NBSO
               M( IA ) = ELEM(10+J,I)
               IA = IA + 1
   31       CONTINUE
            M( IANMAE ) = NMAE
         ELSE IF ( INING .EQ. 2 ) THEN
            NMAE = NBSO + NBAR + 1
            M( IA ) = INING
            IA = IA + 1
            DO 21 J=1,NBAR
               M( IA ) = ELEM(18+J,I)
               IA = IA + 1
   21       CONTINUE
            DO 22 J=1,NBSO
               M( IA ) = ELEM(10+J,I)
               IA = IA + 1
   22       CONTINUE
            M( IANMAE ) = NMAE
         ELSE IF ( INING .EQ. 1 ) THEN
            NMAE = NBSO + NBAR + NBFA + 1
            M( IA ) = INING
            IA = IA + 1
            DO 11 J=1,NBFA
               M( IA ) = ELEM(30+J,I)
               IA = IA + 1
   11       CONTINUE
            DO 12 J=1,NBAR
               M( IA ) = ELEM(18+J,I)
               IA = IA + 1
   12       CONTINUE
            DO 13 J=1,NBSO
               M( IA ) = ELEM(10+J,I)
               IA = IA + 1
   13       CONTINUE
            M( IANMAE ) = NMAE
         END IF
         LPGDN = MAX( LPGDN,LPGDNE )
         IF(NMAE.NE.0) NREF=NREF+1
   50 CONTINUE
      LNOP5    = IA - IANOP5
      NOP2(14) = NREF
      NOP2(15) = NP
      NOP2(24) = LPGDN + 1
      NOP2(26) = LNOP5
      CALL READRE(1,CHAR4(NNOP5),IANOP5,LNOP5,M,ISORT)
      CALL TRTATA(NOP2,M(IANOP2),LNOP2)
C     ---------------------------------------
C     ---   ECRITURE EVENTUELLE SUR FICHIER :
C     ---------------------------------------
      CALL SDSAUV(M,'NOPO',NFNOPS,NINOPS,NZNOPO,19,NCS,ICS,MO)
      END
