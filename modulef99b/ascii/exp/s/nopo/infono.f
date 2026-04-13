      SUBROUTINE INFONO(M,IOPT,TYPESD,NIVEAU,TAB2,TAB4,TAB5,NUMREC,
     +                  XREC,YREC,ZREC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DONNER DES INFORMATIONS SUR UNE S.D. DE MAILLAGE ( NOPO )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1986
C  ...................................................................
      CHARACTER*4 TYPESD,TEXTE(6)*25
      DIMENSION M(*)
      INTEGER TAB2(*),TAB5(*),NOPO(20),NONO(20),NTOT(9)
      REAL TAB4(*)
      DATA NTOT/1,3,6,8,14,20,26,-100,5/
 1011 FORMAT(A25,I6,' : ',G15.7,2X,G15.7)
 2011 FORMAT(A25,I6,' : ',G15.7,2X,G15.7,2X,G15.7)
 1006 FORMAT(A25,I6,' : ',5(I6,1X))
 1000 FORMAT(A25)
 2000 FORMAT(A25,I6)
      TEXTE(3) = '  **  PAS D''ITEM RETROUVE'
      TEXTE(4) = '  **  NO SUCH ITEM       '
      TEXTE(5) = '  %%  ERREUR INFONO, CODE'
      TEXTE(6) = '  %%  ERROR INFONO, CODE '
C
      ILANG  = IINFO('LANGUE')
      IMPRIM = IINFO('I')
      IF ( TYPESD .NE. 'NOPO' ) THEN
         ICODE = -1
         WRITE (IMPRIM,2000) TEXTE(ILANG+5),ICODE
         STOP
      END IF
C
      IF ( IOPT .EQ. 0 ) THEN
C        -CAS0-------------------
C        ------   RETOUR   ------
C        ------------------------
         RETURN
      ELSE IF ( IOPT .EQ. - 1 ) THEN
C        -CAS-1------------------
C        ------   IMAGE    ------
C        ------------------------
          NFSD = 0
          CALL IMNOPO(M,NFSD,NIVEAU,NUMREC)
      ELSE IF ( IOPT .EQ. - 2 ) THEN
C        -CAS-2------------------
C        ------   VERIFICATION  -
C        ------------------------
          NFSD = 0
          CALL GEODET(M,M,M,'NOPO',NFSD,NIVEAU)
      ELSE IF ( IOPT .EQ. 1 ) THEN
C        -CAS1---------------------------------
C        ------   TABLEAU NOP2           ------
C        --------------------------------------
         CALL IMNOP2(TAB2)
      ELSE IF ( IOPT .EQ. 2 ) THEN
C        -CAS2-------------------------------
C        ------   UN ELEMENT DE NOP5   ------
C        ------------------------------------
         NCOPNP = TAB2(4)
         NE     = TAB2(5)
         IA = 1
         DO 20 I=1,NE
            IF ( I .EQ. NUMREC ) THEN
               IAM1 = IA - 1
               CALL IMNOP5(NCOPNP,I,TAB5,IAM1)
               RETURN
            END IF
            CALL CLNOIA(NCOPNP,TAB5,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
   20    CONTINUE
      ELSE IF ( IOPT .EQ. 3 ) THEN
C         -CAS3---------------------------------------------------
C         ------   ELEMENTS CONTENANT LE POINT NUMREC       ------
C         --------------------------------------------------------
         NDIM   = TAB2(1)
         NCOPNP = TAB2(4)
         NE     = TAB2(5)
C         NP     = TAB2(22)
         IPOIN  = NUMREC
C           ---   LE POINT EST IPOIN :
         X = TAB4( NDIM * IPOIN - NDIM + 1 )
         Y = TAB4( NDIM * IPOIN - NDIM + 2 )
         TEXTE(1) = ' POINT                   '
         IF ( NDIM .EQ. 3 ) THEN
            Z = TAB4( NDIM * IPOIN     )
            WRITE (IMPRIM,2011) TEXTE(1),IPOIN,X,Y,Z
         ELSE
            WRITE (IMPRIM,1011) TEXTE(1),IPOIN,X,Y
         END IF
         IA  = 1
C         NBRE = 0
C        ---   CHERCHER LES ELEMENTS CONTENANT LE POINT IPOIN :
         DO 33 I=1,NE
            IAEL = IA
            CALL CLNOIA(NCOPNP,TAB5,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
            DO 31 K=1,NPO
               IF ( NOPO(K) .EQ. IPOIN ) GO TO 32
   31       CONTINUE
            GO TO 33
   32       CONTINUE
C           ---   L'ELEMENT I CONTIENT LE POINT IPOIN
            IAELM1 = IAEL - 1
            CALL IMNOP5(NCOPNP,I,TAB5,IAELM1)
   33    CONTINUE
      ELSE IF ( IOPT .EQ. 4 ) THEN
C         -CAS4---------------------------------------------------
C         ------   ELEMENTS CONTENANT LE POINT XREC,YREC    ------
C         --------------------------------------------------------
         NDIM   = TAB2(1)
         NCOPNP = TAB2(4)
         NE     = TAB2(5)
         NP     = TAB2(22)
         X = TAB4(1)
         Y = TAB4(2)
         DMIN = ( X - XREC )*( X - XREC ) + ( Y - YREC )*( Y - YREC )
         IF ( NDIM .EQ. 3 ) THEN
            Z = TAB4(3)
            DMIN = DMIN + ( Z - ZREC )*( Z - ZREC )
         END IF
         IPOIN = 1
         IER   = 1
         DO 40 I=1,NP
           X = TAB4( NDIM * I - NDIM + 1 )
           Y = TAB4( NDIM * I - NDIM + 2 )
           DTEST = ( X - XREC )*( X - XREC ) + ( Y - YREC )*( Y - YREC )
           IF ( NDIM .EQ. 3 ) THEN
              Z = TAB4( NDIM * I )
              DTEST = DTEST + ( Z - ZREC )*( Z - ZREC )
           END IF
           IF ( DTEST .GT. DMIN ) THEN
              GO TO 40
           ELSE
              IER   = 0
              IPOIN = I
              DMIN = DTEST
           END IF
   40    CONTINUE
C     ---   RESULTAT DE CETTE RECHERCHE :
         IF ( IER .EQ. 1 ) THEN
C           ---   PAS DE POINT RETROUVE :
            WRITE (IMPRIM,1000) TEXTE(ILANG+3)
            RETURN
         ELSE
C           ---   LE POINT RETROUVE EST IPOIN :
            X = TAB4( NDIM * IPOIN - NDIM + 1 )
            Y = TAB4( NDIM * IPOIN - NDIM + 2 )
            TEXTE(1) = ' POINT RETROUVE          '
            TEXTE(2) = ' FOUNDED POINT           '
            IF ( NDIM .EQ. 2 ) THEN
               WRITE (IMPRIM,1011) TEXTE(ILANG+1),IPOIN,X,Y
            ELSE
               Z = TAB4( NDIM * IPOIN )
               WRITE (IMPRIM,2011) TEXTE(ILANG+1),IPOIN,X,Y,Z
            END IF
         END IF
         IA  = 1
C         NBRE = 0
C        ---   CHERCHER LES ELEMENTS CONTENANT LE POINT IPOIN :
         DO 43 I=1,NE
            IAEL = IA
            CALL CLNOIA(NCOPNP,TAB5,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
            DO 41 K=1,NPO
               IF ( NOPO(K) .EQ. IPOIN ) GO TO 42
   41       CONTINUE
            GO TO 43
   42       CONTINUE
C           ---   L'ELEMENT I CONTIENT LE POINT IPOIN
            IAELM1 = IAEL - 1
            CALL IMNOP5(NCOPNP,I,TAB5,IAELM1)
   43    CONTINUE
      ELSE IF ( IOPT .EQ. 5 ) THEN
C        -CAS5----------------------------------------------
C        ------   ELEMENT CONTENANT LE NOEUD NUMREC   ------
C        ---------------------------------------------------
         IA = 1
         NCOPNP = TAB2(4)
         NE     = TAB2(5)
         DO 50 IEL=1,NE
            IAEL = IA
            NCGE   = TAB5(IA)
            IA = IA+1
            NMAE   = TAB5(IA)
            IA = IA+2
            NNO    = TAB5(IA)
            DO 51 I=1,NNO
               IA = IA+1
               NONO(I) = TAB5(IA)
   51       CONTINUE
            IF (NCOPNP .EQ. 1) GO TO 53
            IA = IA+1
            NPO    = TAB5(IA)
            DO 52 I=1,NPO
               IA = IA+1
               NOPO(I) = TAB5(IA)
   52       CONTINUE
            GOTO 55
   53       NPO    = NNO
            DO 54 I=1,NPO
               NOPO(I) = NONO(I)
   54       CONTINUE
   55       CONTINUE
            IA = IA+1
            IF (NMAE .EQ .0) GO TO 504
            INING = TAB5(IA)
            KS = NBSOME(NCGE)
            KA = KS+NBARET(NCGE)
            KF = NTOT(NCGE)
            GOTO (56,58,500),INING
   56       K1 = KA+1
            DO 57 I=K1,KF
               IA = IA+1
   57       CONTINUE
   58       K1 = KS+1
            DO 59 I=K1,KA
               IA = IA+1
   59       CONTINUE
  500       CONTINUE
C            K1 = 1
            DO 501 I=1,KS
               IA = IA+1
  501       CONTINUE
            IA = IA+1
  504       CONTINUE
C
            IPOIN = NUMREC
            DO 502 K=1,NNO
               IF ( NONO(K) .EQ. IPOIN ) GO TO 503
  502       CONTINUE
            GO TO 50
  503       CONTINUE
C           ---   L'ELEMENT I CONTIENT LE POINT IPOIN
            IAELM1 = IAEL - 1
            CALL IMNOP5(NCOPNP,IEL,TAB5,IAELM1)
   50 CONTINUE
      ELSE IF ( IOPT .EQ. 6 ) THEN
C        -CAS6------------------------------------------
C        ------   POINT DE REFERENCE DONNEE   ----------
C        -----------------------------------------------
         NCOPNP = TAB2(4)
         NE     = TAB2(5)
         IA = 1
         NBPOI = 0
         NBITEM = 0
         DO 60 I=1,NE
C            IAEL = IA
            CALL CLNOIA(NCOPNP,TAB5,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
            IF ( IAS .EQ. 0 ) GO TO 60
            DO 61 J=1,NPO
               IF ( NUMREC .EQ. TAB5(IAS+J-1) ) THEN
                  NOPO(J) = - NOPO(J)
               END IF
   61       CONTINUE
            TEXTE(1) = ' POINTS DE REFERENCE     '
            TEXTE(2) = ' POINTS WITH REFERENCE   '
            DO 62 J=1,NPO
               IF ( NOPO(J) .LT. 0 ) THEN
                  NBITEM = 1
                  NBPOI = NBPOI + 1
                  IF ( NBPOI .LT. 20 ) THEN
                     NONO(NBPOI) = - NOPO(J)
                  ELSE
                     NONO(NBPOI) = - NOPO(J)
                     CALL KONKAT(NONO,NBPOI)
                     IF ( NBPOI .EQ. 20 ) THEN
                        ILANG1=ILANG+1
                        WRITE (IMPRIM,1006) TEXTE(ILANG1),NUMREC,
     +                                      (NONO(K),K=1,NBPOI)
                        NBPOI = 0
                     END IF
                  END IF
               END IF
   62       CONTINUE
   60    CONTINUE
         IF ( NBITEM .EQ. 0 ) THEN
            WRITE (IMPRIM,1000) TEXTE(ILANG+3)
         END IF
         IF ( NBPOI .NE. 0 ) THEN
            CALL KONKAT(NONO,NBPOI)
            ILANG1=ILANG+1
            WRITE (IMPRIM,1006) TEXTE(ILANG1),NUMREC,
     +                                      (NONO(K),K=1,NBPOI)
         END IF
      ELSE IF ( IOPT .EQ. 7 ) THEN
C        -CAS7------------------------------------------
C        ------   NOEUD DE REFERENCE DONNEE   ----------
C        -----------------------------------------------
         NCOPNP = TAB2(4)
         NE     = TAB2(5)
         N1     = TAB2(16)
         ISET   = TAB2(17)
         ISEQ   = TAB2(18)
         IA = 1
         NBPOI = 0
         NBITEM = 0
         DO 70 I=1,NE
C            IAEL = IA
            CALL CLNOIN(NCOPNP,TAB5,IA,NCGE,IAS,IAR,IAF,NPO,NNO,NONO)
            NBNARE = N1 * NBARET(NCGE)
            NBNINT = MAX(ISET,ISEQ)
            NBNRES = NNO - NBNARE - NBNINT
            IF ( IAS .NE. 0 ) THEN
               DO 71 J=1,NNO
                  IF ( NCOPNP .EQ. 1 ) THEN
                     IF ( NUMREC .EQ. TAB5(IAS + J - 1 ) ) THEN
                        NONO(J) = - NONO(J)
                      END IF
                  ELSE
                     IF ( J .LE. NBNRES ) THEN
                        IF ( NUMREC .EQ. TAB5(IAS + J - 1 ) ) THEN
                           NONO(J) = - NONO(J)
                        END IF
                     ELSE IF ( J .LE. NBNRES + NBNARE ) THEN
                        IR = ( J - NBNRES + N1 - 1 ) / N1
                        IF ( IAR .NE. 0 ) THEN
                           IF ( NUMREC .EQ. TAB5(IAR + IR - 1 ) ) THEN
                              NONO(J) = - NONO(J)
                           END IF
                        END IF
                     END IF
                  END IF
   71          CONTINUE
            END IF
            TEXTE(1) = ' NOEUDS DE REFERENCE     '
            TEXTE(2) = ' NODES WITH REFERENCE    '
            DO 72 J=1,NNO
               IF ( NONO(J) .LT. 0 ) THEN
                  NBITEM = 1
                  NBPOI = NBPOI + 1
                  IF ( NBPOI .LT. 20 ) THEN
                     NOPO(NBPOI) = - NONO(J)
                  ELSE
                     NOPO(NBPOI) = - NONO(J)
                     CALL KONKAT(NOPO,NBPOI)
                     IF ( NBPOI .EQ. 20 ) THEN
                        ILANG1=ILANG+1
                        WRITE (IMPRIM,1006) TEXTE(ILANG1),NUMREC,
     +                                      (NOPO(K),K=1,NBPOI)
                        NBPOI = 0
                     END IF
                  END IF
               END IF
   72       CONTINUE
   70    CONTINUE
         IF ( NBITEM .EQ. 0 ) THEN
            WRITE (IMPRIM,1000) TEXTE(ILANG+3)
         END IF
         IF ( NBPOI .NE. 0 ) THEN
            CALL KONKAT(NOPO,NBPOI)
            ILANG1=ILANG+1
            WRITE (IMPRIM,1006) TEXTE(ILANG1),NUMREC,
     +                                      (NOPO(K),K=1,NBPOI)
         END IF
      ELSE IF ( IOPT .EQ. 8 ) THEN
C        -CAS8----------------------------------------------------
C        ------   ELEMENT D'ARETE DE REFERENCE DONNEE   ----------
C        ---------------------------------------------------------
         NCOPNP = TAB2(4)
         NE     = TAB2(5)
         IA = 1
         NBITEM = 0
         DO 80 I=1,NE
            IAEL = IA
            CALL CLNOIA(NCOPNP,TAB5,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
            NBAR = NBARET(NCGE)
            IF ( IAR .EQ. 0 ) GO TO 80
            DO 81 J=1,NBAR
               IF ( NUMREC .EQ. TAB5(IAR+J-1) ) THEN
                  GO TO 82
               END IF
   81       CONTINUE
            GO TO 80
   82       CONTINUE
            NBITEM = 1
            IAELM1 = IAEL - 1
            CALL IMNOP5(NCOPNP,I,TAB5,IAELM1)
   80    CONTINUE
         IF ( NBITEM .EQ. 0 ) THEN
            WRITE (IMPRIM,1000) TEXTE(ILANG+3)
         END IF
      ELSE IF ( IOPT .EQ. 9 ) THEN
C        -CAS9----------------------------------------------------
C        ------   ELEMENT DE FACE ARETE DE REFERENCE DONNEE   ----------
C        ---------------------------------------------------------
         NCOPNP = TAB2(4)
         NE     = TAB2(5)
         IA = 1
         NBITEM = 0
         DO 90 I=1,NE
            IAEL = IA
            CALL CLNOIA(NCOPNP,TAB5,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
            NBAR = NBARET(NCGE)
            IF ( IAR .NE. 0 ) THEN
               DO 91 J=1,NBAR
                  IF ( NUMREC .EQ. TAB5(IAR+J-1) ) THEN
                     GO TO 93
                  END IF
   91          CONTINUE
            END IF
            NBFAC = NBFACE(NCGE)
            IF ( IAF .NE. 0 ) THEN
               DO 92 J=1,NBFAC
                  IF ( NUMREC .EQ. TAB5(IAF+J-1) ) THEN
                     GO TO 93
                  END IF
   92          CONTINUE
            END IF
            GO TO 90
   93       CONTINUE
            NBITEM = 1
            IAELM1 = IAEL - 1
            CALL IMNOP5(NCOPNP,I,TAB5,IAELM1)
   90    CONTINUE
         IF ( NBITEM .EQ. 0 ) THEN
            WRITE (IMPRIM,1000) TEXTE(ILANG+3)
         END IF
      ELSE IF ( IOPT .EQ. 10 ) THEN
C        -CAS10-----------------------------------------
C        ------   ELEMENT DE SOUS-DOMAINE DONNE   ------
C        -----------------------------------------------
         NCOPNP = TAB2(4)
         NE     = TAB2(5)
         IA = 1
         NBITEM = 0
         DO 100 I=1,NE
            IAEL = IA
            NDSDE = TAB5(IA + 2 )
            CALL CLNOIA(NCOPNP,TAB5,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
            IF ( NUMREC .EQ. NDSDE ) GO TO 101
            GO TO 100
  101       CONTINUE
            NBITEM = 1
C           ---   L'ELEMENT I EST DE S_D NDSDE
            IAELM1 = IAEL - 1
            CALL IMNOP5(NCOPNP,I,TAB5,IAELM1)
  100    CONTINUE
         IF ( NBITEM .EQ. 0 ) THEN
            WRITE (IMPRIM,1000) TEXTE(ILANG+3)
         END IF
      ELSE IF ( IOPT .EQ. 11 ) THEN
C        -CAS11----------------------------------
C        ------   COORDONNEES D'UN POINT   ------
C        ----------------------------------------
          NDIM = TAB2(1)
          NP   = TAB2(22)
          IF ( NUMREC .GT. NP .OR. NUMREC .LE. 0  ) THEN
             WRITE (IMPRIM,2000) TEXTE(ILANG+5),IOPT
             RETURN
          END IF
          XX   = TAB4( NDIM * ( NUMREC - 1 ) + 1 )
          YY   = TAB4( NDIM * ( NUMREC - 1 ) + 2 )
          TEXTE(1) = ' COORDONNEES DU POINT    '
          TEXTE(2) = ' LOCATION OF POINT       '
          IF ( NDIM .EQ. 2 ) THEN
             WRITE (IMPRIM,1011) TEXTE(ILANG+1),NUMREC,XX,YY
          ELSE
             ZZ   = TAB4( NDIM * ( NUMREC - 1 ) + 3 )
             WRITE (IMPRIM,2011) TEXTE(ILANG+1),NUMREC,XX,YY,ZZ
          END IF
      ELSE IF ( IOPT .EQ. 12 ) THEN
C        -CAS12-----------------------------------------------
C        ------   ELEMENT DE FACE DE REFERENCE DONNEE   ------
C        -----------------------------------------------------
         NCOPNP = TAB2(4)
         NE     = TAB2(5)
         IA = 1
         NBITEM = 0
         DO 120 I=1,NE
            IAEL = IA
            CALL CLNOIA(NCOPNP,TAB5,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
            NBFAC = NBFACE(NCGE)
            IF ( IAF .NE. 0 ) THEN
               DO 121 J=1,NBFAC
                  IF ( NUMREC .EQ. TAB5(IAF+J-1) ) THEN
                     GO TO 123
                  END IF
  121          CONTINUE
            END IF
            GO TO 120
  123       CONTINUE
            NBITEM = 1
            IAELM1 = IAEL - 1
            CALL IMNOP5(NCOPNP,I,TAB5,IAELM1)
  120    CONTINUE
         IF ( NBITEM .EQ. 0 ) THEN
            WRITE (IMPRIM,1000) TEXTE(ILANG+3)
         END IF
      ELSE
C        -CAS.AUTRE--------------
C        ------   RETOUR   ------
C        ------------------------
         RETURN
      END IF
      END
