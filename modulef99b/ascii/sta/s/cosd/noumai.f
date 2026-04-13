      SUBROUTINE NOUMAI(M,MAI2,MAI3,MAIC,MAIL,LNNF,NNF,LNDSD,NNDSD,
     +                  NOM2,IA2,LONG2,NOM3,IA3,LONG3,NOML,IAL,LONGL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MODIFIER LES TABLEAUX 2 3 ET L D'UNE S.D. MAIL
C  ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C   M           : SUPER TABLEAU M
C   LNNF        : NBRE DE NUMEROS DE FRONTIERE A CHANGER
C   NNF(2*LNNF) : ANCIEN-NOUVEAU NUMERO DES FRONTIERES
C   LNDSD       : NBRE DE NUMEROS DE SOUS-DOMAINES A CHANGER
C   NNDSD(2*LNDSD) : ANCIEN-NOUVEAU NUMERO DES SOUS-DOMAINES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : P.L. GEORGE  INRIA JUILLET 1986
C  ...................................................................
      DIMENSION M(*),NNF(2,*),NNDSD(2,*),MAIL(*)
      INTEGER MAI2(*),MAI3(*),MAIC(*)
      CHARACTER*4 CHAR4
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
      COMMON/UNITES/LEC,IMP,UUUU(30)
 1004 FORMAT(/' CORRESPONDANCE ENTRE LES NUMEROS DE SOUS DOMAINES :'/
     +        '  ANCIEN NUMERO ----> NOUVEAU NUMERO'/
     +          3(I6,' --> ',I6,' ** '))
 1005 FORMAT(/' CORRESPONDANCE ENTRE LES NUMEROS DE FRONTIERES :'/
     +        '  ANCIEN NUMERO ----> NOUVEAU NUMERO'/
     +          3(I6,' --> ',I6,' ** '))
 1006 FORMAT(' %% ERREUR NOUMAI : ELEMENT INCOMPATIBLE'/)
C
C    NOMBRE DE SOUS DOMAINE ET DE REFERENCES
C    --------------------------------------
      NDSD  = MAI3(4)
      CALL READRE(1,':MSD',IMOD,NDSD,M,IRET)
      DO 1 J=1,NDSD
         M(IMOD+J-1) = J
    1 CONTINUE
      IF ( LNDSD .NE. 0 ) THEN
         IF ( IMPRE .GT. 1 ) WRITE(IMP,1004)
     +                       (NNDSD(1,JJ),NNDSD(2,JJ),JJ=1,LNDSD)
         DO 2 J=1,LNDSD
            M( IMOD + NNDSD(1,J) ) = NNDSD(2,J)
    2    CONTINUE
         NDSD2 = 0
         DO 3 J=1,NDSD
            NDSD2 = MAX(NDSD2,M(IMOD+J-1))
    3    CONTINUE
         M(IA3+3) = NDSD2
         DO 4 J=1,NDSD
            M(IMOD+J-1) = J
    4    CONTINUE
         DO 5 J=1,LNDSD
            M(IMOD+NNDSD(1,J)-1) = NNDSD(2,J)
    5    CONTINUE
      END IF
      NNR = MAI2(4)
      CALL READRE(1,':ROD',JMOD,NNR,M,IRET)
      DO 6 J=1,NNR
         M(JMOD+J-1) = J
    6 CONTINUE
      IF ( LNNF .NE. 0 ) THEN
         IF ( IMPRE .GT. 1 ) WRITE(IMP,1005)
     +                       (NNF(1,JJ),NNF(2,JJ),JJ=1,LNNF)
         DO 7 J=1,LNNF
            M( JMOD + NNF(1,J) - 1 ) = NNF(2,J)
    7    CONTINUE
         NNR2 = 0
         DO 8 J=1,NNR
            NNR2 = MAX(NNR2,M(JMOD+J-1))
    8    CONTINUE
         M(IA2+3) = NNR2
         DO 9 J=1,NNR
            M(JMOD+J-1) = J
    9    CONTINUE
         DO 10 J=1,LNNF
            M(JMOD+NNF(1,J)-1) = NNF(2,J)
   10    CONTINUE
      END IF
C     ---   TABLEAU 2 :
      LONG2 = 12
      LONG3 = 4 + 32 * NDSD
C
C     MISE A JOUR DU TABLEAU 3 :
C     ------------------------
      IF ( LNDSD .NE. 0 ) THEN
         LONG3 = 4 + 32*NDSD2
         CALL READRE(1,':AUX',IA,LONG3,M,IRET)
         DO 13 J=1,NDSD
            DO 12 K=1,LNDSD
               IF ( NNDSD(1,K) .EQ. J ) THEN
C                  ---   LE SD J EST SUJET A VARIATION   ---
                  IANEW = IA + 4 + 32 * ( NNDSD(2,K)-1 )
                  IAOLD = 4 + 32 * ( NNDSD(1,K)-1 )
                  DO 11 I=1,32
                     M( IANEW + I - 1 ) = MAI3( IAOLD + I )
   11             CONTINUE
               END IF
   12       CONTINUE
   13    CONTINUE
         CALL RENOMM(':AUX',CHAR4(NOMT3),IA,LONG3,M)
         IA3 = IA
      END IF
C
C    MODIFICATION DU TABLEAU DESCRIPTIF DES ELEMENTS ( MAIL ==> M(IAL) )
C    -------------------------------------------------------------------
      NE    = MAI3(1)
      IAIN  = 1
      NCARAC = MAI2(7)
      NCOPNP = MAI2(8)
      LMAIL  = MAI2(11)
      LONGL  = LMAIL
      CALL READRE(7,':MAI',IAOUT,LONGL,M,IRET)
      IAL = IAOUT
C
      IF (LNNF .EQ. 0 .AND. LNDSD .EQ. 0 ) RETURN
      DO 30 I=1,NE
         M(IAOUT) = MAIL(IAIN)
         IAIN   = IAIN  + 1
         IAOUT  = IAOUT + 1
         NTYE  = MAIL(IAIN)
         M(IAOUT) = MAIL(IAIN)
         NCGE  = MAIC(NTYE)
         IAIN   = IAIN  + 1
         IAOUT  = IAOUT + 1
         NMAE  = MAIL(IAIN)
         M(IAOUT) = MAIL(IAIN)
         INMAES = IAOUT
         IAIN   = IAIN + 1
         IAOUT  = IAOUT + 1
C        ---  NUMERO DE SD   ---
         NDSDS = M(IMOD+NDSD-1)
         M(IAOUT) = NDSDS
         IAIN = IAIN + 1
         IAOUT = IAOUT + 1
         NTALIR = MAIL(IAIN)
         M(IAOUT) = MAIL(IAIN)
         IF ( NCARAC .NE. 0 ) THEN
            IAIN = IAIN + 1
            IAOUT = IAOUT + 1
            M(IAOUT) = MAIL(IAIN)
         END IF
         IAIN = IAIN + 1
         IAOUT = IAOUT + 1
         NNO = MAIL(IAIN)
         M(IAOUT) = MAIL(IAIN)
         DO 21 J=1,NNO
            IAIN = IAIN + 1
            IAOUT = IAOUT + 1
            M(IAOUT) = MAIL(IAIN)
   21    CONTINUE
         IF ( NCOPNP .NE. 1 ) THEN
            IAIN = IAIN + 1
            IAOUT = IAOUT + 1
            NPO = MAIL(IAIN)
            M(IAOUT) = MAIL(IAIN)
            DO 22 J=1,NPO
               IAIN = IAIN + 1
               IAOUT = IAOUT + 1
               M(IAOUT) = MAIL(IAIN)
   22       CONTINUE
         END IF
         IF ( NTALIR .NE. 0 ) THEN
            IF ( NMAE .EQ. 0 ) GO TO 30
            IAIN = IAIN + 1
            INING = MAIL(IAIN)
            IAOUT = IAOUT + 1
            M(IAOUT) = MAIL(IAIN)
            ININS = IAOUT
            LREF = NMAE - 1
            IAIN = IAIN + 1
            IAOUT = IAOUT + 1
            M(IAOUT) = MAIL(IAIN)
            DO 23 J=1,LREF
               NREF = MAIL(IAIN+J-1)
               IF ( NREF .NE. 0 ) THEN
                  NREFS = M(JMOD+NREF-1)
               ELSE
                  NREFS = 0
               END IF
               M(IAOUT+J-1) = NREFS
   23       CONTINUE
C            LREF1 = LREF    OPTIM
            IAIN = IAIN + LREF
            IF ( INING .EQ. 3 ) THEN
               NREF = NBSOME(NCGE)
               KFLAG = 0
               DO 24 J=1,NREF
                  IF ( M(ININS+J) .NE. 0 ) KFLAG = 1
   24          CONTINUE
               LREF1 = LREF
               IF ( KFLAG .EQ. 0 ) THEN
C                 ---   COMPRESSION   ---
                  LREF1 = LREF1 - NREF - 1
                  NMAES = NMAE - NREF - 1
                  M(INMAES) = NMAES
               END IF
            ELSE IF ( INING .EQ. 2 ) THEN
               NREF = NBARET(NCGE)
               NBARE = NREF
               KFLAG = 0
               DO 25 J=1,NREF
                  IF ( M(ININS+J) .NE. 0 ) KFLAG = 1
   25          CONTINUE
               LREF1 = LREF
               IF ( KFLAG .EQ. 0 ) THEN
C                 ---   COMPRESSION   ---
                  LREF1 = LREF1 - NREF
                  NMAES = NMAE - NREF
                  M(INMAES) = NMAES
                  M(ININS)  = 3
                  NBSOM = NBSOME(NCGE)
                  CALL TRTATA(M(ININS+1+NBARE),M(ININS+1),NBSOM)
               END IF
               IF ( KFLAG .EQ. 0 ) THEN
                  NREF = NBSOM
                  KFLAG = 0
                  DO 26 J=1,NREF
                     IF ( M(ININS+J) .NE. 0 ) KFLAG = 1
   26             CONTINUE
                  IF ( KFLAG .EQ. 0 ) THEN
C                    ---   COMPRESSION   ---
                     LREF1 = LREF1 - NREF - 1
                     NMAES = NMAE - NREF - 1
                     M(INMAES) = NMAES
                 END IF
              END IF
            ELSE
               NREF = NBFACE(NCGE)
               NBFAC = NREF
               KFLAG = 0
               DO 27 J=1,NREF
                  IF ( M(ININS+J) .NE. 0 ) KFLAG = 1
   27          CONTINUE
               LREF1 = LREF
               IF ( KFLAG .EQ. 0 ) THEN
C                 ---   COMPRESSION   ---
                  LREF1 = LREF1 - NREF
                  NMAES = NMAE - NREF
                  M(INMAES) = NMAES
                  M(ININS)  = 2
                  NBARE = NBARET(NCGE)
                  CALL TRTATA(M(ININS+1+NBFAC),M(ININS+1),NBARE)
               END IF
               IF ( KFLAG .EQ. 0 ) THEN
                  NREF = NBARE
                  NBARE = NREF
                  KFLAG = 0
                  DO 28 J=1,NREF
                     IF ( M(ININS+J) .NE. 0 ) KFLAG = 1
   28             CONTINUE
                  IF ( KFLAG .EQ. 0 ) THEN
C                    ---   COMPRESSION   ---
                     LREF1 = LREF1 - NREF
                     NMAES = NMAE - NREF
                     M(INMAES) = NMAES
                     M(ININS)  = 3
                     NBSOM = NBSOME(NCGE)
                     CALL TRTATA(M(ININS+1+NBARE),M(ININS+1),NBSOM)
                  END IF
                  IF ( KFLAG .EQ. 0 ) THEN
                     NREF = NBSOM
                     KFLAG = 0
                     DO 29 J=1,NREF
                     IF ( M(ININS+J) .NE. 0 ) KFLAG = 1
   29                CONTINUE
                     IF ( KFLAG .EQ. 0 ) THEN
C                       ---   COMPRESSION   ---
                        LREF1 = LREF1 - NREF - 1
                        NMAES = NMAE - NREF - 1
                        M(INMAES) = NMAES
                    END IF
                END IF
              END IF
            END IF
            IAOUT = IAOUT + LREF1
         END IF
   30 CONTINUE
      LONGL = IAOUT - IAL
      M(IA2+10) = LONGL
      CALL RENOMM(':MAI',CHAR4(NOMTL),IAL,LONGL,M)
      END
