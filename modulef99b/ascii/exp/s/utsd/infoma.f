      SUBROUTINE INFOMA(M,IOPT,TYPESD,NIVEAU,TAB2,TAB3,TABC,TABI,TABJ,
     +                  IAMAIL,NUMREC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DONNER DES INFORMATIONS SUR UNE S.D. MAIL
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1987
C  ...................................................................
      CHARACTER*4 TYPESD,TEXTE(6)*25
      DIMENSION M(*)
      INTEGER TAB2(*),TAB3(*),TABI(*),TABJ(*),TABC(*)
      INTEGER NOPO(20),NONO(20),NTOT(9)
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
      IF ( TYPESD .NE. 'MAIL' ) THEN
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
          CALL IMMAIL(M,NFSD,NIVEAU,NUMREC)
      ELSE IF ( IOPT .EQ. 1 ) THEN
C        -CAS1---------------------------------
C        ------   TABLEAU MAI2           ------
C        --------------------------------------
         CALL IMMAI2(TAB2)
      ELSE IF ( IOPT .EQ. 2 ) THEN
C        -CAS2-------------------------------
C        ------   UN ELEMENT DE MAIL   ------
C        ------------------------------------
         NCOPNP = TAB2(8)
         NE     = TAB3(1)
         IA = 0
         DO 20 I=1,NE
            IF ( I .EQ. NUMREC ) THEN
               IAM1 = IAMAIL + IA - 1
               IIMPR = 0
               JIMPR = 0
               IMPR1 = 5
               CALL IMTAIL(M,IAM1,TAB2,TABI,TABJ,IMPR1,IIMPR,JIMPR,I)
               RETURN
            END IF
            IA = IA + 1
            CALL CLMAIA(NCOPNP,M(IAMAIL),TABC,IA,NCGE,IAS,IAR,IAF,NPO,
     +           NOPO)
            IA = IA - 1
   20    CONTINUE
      ELSE IF ( IOPT .EQ. 3 ) THEN
C         -CAS3---------------------------------------------------
C         ------   ELEMENTS CONTENANT LE POINT NUMREC       ------
C         --------------------------------------------------------
         NCOPNP = TAB2(8)
         NE     = TAB3(1)
         IPOIN  = NUMREC
         IA   = 1
C        ---   CHERCHER LES ELEMENTS CONTENANT LE POINT IPOIN :
         DO 33 I=1,NE
            IAEL = IA
            CALL CLMAIA(NCOPNP,M(IAMAIL),TABC,IA,NCGE,IAS,IAR,IAF,NPO,
     +           NOPO)
            DO 31 K=1,NPO
               IF ( NOPO(K) .EQ. IPOIN ) GO TO 32
   31       CONTINUE
            GO TO 33
   32       CONTINUE
C           ---   L'ELEMENT I CONTIENT LE POINT IPOIN
            IAELM1 = IAMAIL + IAEL - 2
            IMPR1 = 5
            IIMPR = 0
            JIMPR = 0
            CALL IMTAIL(M,IAELM1,TAB2,TABI,TABJ,IMPR1,IIMPR,JIMPR,I)
   33    CONTINUE
      ELSE IF ( IOPT .EQ. 4 ) THEN
C         -CAS4--------------------------------
C         ------   LE TABLEAU MAI3        -----
C         -------------------------------------
         CALL IMMAI3(TAB3)
      ELSE IF ( IOPT .EQ. 5 ) THEN
C        -CAS5----------------------------------------------
C        ------   ELEMENT CONTENANT LE NOEUD NUMREC   ------
C        ---------------------------------------------------
         IA = 0
         NCOPNP = TAB2(8)
         NE     = TAB3(1)
         DO 50 IEL=1,NE
            IAEL = IAMAIL + IA - 1
            IA = IA + 1
            CALL CLMAIA(NCOPNP,M(IAMAIL),TABC,IA,NCGE,IAS,IAR,IAF,NPO,
     +                  NOPO)
            IA = IA - 1
C
            IPOIN = NUMREC
            DO 502 K=1,NPO
               IF ( NOPO(K) .EQ. IPOIN ) GO TO 503
  502       CONTINUE
            GO TO 50
  503       CONTINUE
C           ---   L'ELEMENT IEL CONTIENT LE NOEUD IPOIN
            IAELM1 = IAEL
            IMPR1 = 5
            IIMPR = 0
            JIMPR = 0
            CALL IMTAIL(M,IAELM1,TAB2,TABI,TABJ,IMPR1,IIMPR,JIMPR,IEL)
   50 CONTINUE
      ELSE IF ( IOPT .EQ. 6 ) THEN
C        -CAS6------------------------------------------
C        ------   POINT DE REFERENCE DONNEE   ----------
C        -----------------------------------------------
         NCOPNP = TAB2(8)
         NE     = TAB3(1)
         IA    = 1
         NBPOI = 0
         NBITEM = 0
         DO 60 I=1,NE
            CALL CLMAIA(NCOPNP,M(IAMAIL),TABC,IA,NCGE,IAS,IAR,IAF,NPO,
     +           NOPO)
            IF ( IAS .EQ. 0 ) GO TO 60
            IAS = IAMAIL + IAS - 1
            DO 61 J=1,NPO
               IF ( NUMREC .EQ. M(IAS+J-1) ) THEN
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
         NCOPNP = TAB2(8)
         NE     = TAB3(1)
         IA    = 1
         NBPOI = 0
         NBITEM = 0
         DO 70 I=1,NE
            CALL CLMAIA(NCOPNP,M(IAMAIL),TABC,IA,NCGE,IAS,IAR,IAF,NPO,
     +           NOPO)
            IF ( IAS .EQ. 0 ) GO TO 70
            IAS = IAMAIL + IAS - 1
            DO 71 J=1,NPO
               IF ( NUMREC .EQ. M(IAS+J-1) ) THEN
                  NOPO(J) = - NOPO(J)
               END IF
   71       CONTINUE
            TEXTE(1) = ' NOEUDS DE REFERENCE     '
            TEXTE(2) = ' NODES WITH REFERENCE    '
            DO 72 J=1,NPO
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
   72       CONTINUE
   70    CONTINUE
         IF ( NBITEM .EQ. 0 ) THEN
            WRITE (IMPRIM,1000) TEXTE(ILANG+3)
         END IF
         IF ( NBPOI .NE. 0 ) THEN
            CALL KONKAT(NONO,NBPOI)
            ILANG1=ILANG+1
            WRITE (IMPRIM,1006) TEXTE(ILANG1),NUMREC,
     +                                      (NONO(K),K=1,NBPOI)
         END IF
      ELSE IF ( IOPT .EQ. 8 ) THEN
C        -CAS8----------------------------------------------------
C        ------   ELEMENT D'ARETE DE REFERENCE DONNEE   ----------
C        ---------------------------------------------------------
         NCOPNP = TAB2(8)
         NE     = TAB3(1)
         IA     = 1
         NBITEM = 0
         DO 80 I=1,NE
            IAEL = IA
            CALL CLMAIA(NCOPNP,M(IAMAIL),TABC,IA,NCGE,IAS,IAR,IAF,NPO,
     +           NOPO)
            IF ( IAR .EQ. 0 ) GO TO 80
            IAR = IAMAIL + IAR - 1
            DO 81 J=1,NBARET(NCGE)
               IF ( NUMREC .EQ. M(IAR+J-1) ) THEN
                  NBITEM = NBITEM + 1
                  IAELM1 = IAMAIL + IAEL - 2
                  IMPR1 = 5
                  IIMPR = 0
                  JIMPR = 0
                  CALL IMTAIL(M,IAELM1,TAB2,TABI,TABJ,IMPR1,IIMPR,
     +                        JIMPR,I)
                  GO TO 80
               END IF
   81       CONTINUE
   80    CONTINUE
         IF ( NBITEM .EQ. 0 ) THEN
            WRITE (IMPRIM,1000) TEXTE(ILANG+3)
         END IF
      ELSE IF ( IOPT .EQ. 9 ) THEN
C        -CAS9----------------------------------------------------
C        ------   ELEMENT DE FACE ARETE DE REFERENCE DONNEE   ----------
C        ---------------------------------------------------------
         NCOPNP = TAB2(8)
         NE     = TAB3(1)
         IA = 1
         NBITEM = 0
         DO 90 I=1,NE
            IAEL = IA
            CALL CLMAIA(NCOPNP,M(IAMAIL),TABC,IA,NCGE,IAS,IAR,IAF,NPO,
     +           NOPO)
            IF ( IAR .NE. 0 ) THEN
               IAR = IAMAIL + IAR - 1
               DO 91 J=1,NBARET(NCGE)
                  IF ( NUMREC .EQ. M(IAR+J-1) ) THEN
                     NBITEM = NBITEM + 1
                     IAELM1 = IAMAIL + IAEL - 2
                     IMPR1 = 5
                     IIMPR = 0
                     JIMPR = 0
                     CALL IMTAIL(M,IAELM1,TAB2,TABI,TABJ,IMPR1,IIMPR,
     +                          JIMPR,I)
                     GO TO 90
                  END IF
   91          CONTINUE
            END IF
            IF ( IAF .NE. 0 ) THEN
               IAF = IAMAIL + IAF - 1
               NAUX = NBFACE(NCGE)
               DO 92 J=1,NAUX
                  IF ( NUMREC .EQ. M(IAF+J-1) ) THEN
                     NBITEM = NBITEM + 1
                     IAELM1 = IAMAIL + IAEL - 2
                     IMPR1 = 5
                     IIMPR = 0
                     JIMPR = 0
                     CALL IMTAIL(M,IAELM1,TAB2,TABI,TABJ,IMPR1,IIMPR,
     +                          JIMPR,I)
                     GO TO 90
                  END IF
   92          CONTINUE
            END IF
   90    CONTINUE
         IF ( NBITEM .EQ. 0 ) THEN
            WRITE (IMPRIM,1000) TEXTE(ILANG+3)
         END IF
      ELSE IF ( IOPT .EQ. 10 ) THEN
C        -CAS10-----------------------------------------
C        ------   ELEMENT DE SOUS-DOMAINE DONNE   ------
C        -----------------------------------------------
         NCOPNP = TAB2(8)
         NE     = TAB3(1)
         IA     = 1
         NBITEM = 0
         DO 100 I=1,NE
            IAEL = IAMAIL + IA - 1
            NDSDE = M(IAMAIL + IA + 2 )
            CALL CLMAIA(NCOPNP,M(IAMAIL),TABC,IA,NCGE,IAS,IAR,IAF,NPO,
     +           NOPO)
            IF ( NUMREC .EQ. NDSDE ) GO TO 101
            GO TO 100
  101       CONTINUE
            NBITEM = 1
C           ---   L'ELEMENT I EST DE S_D NDSDE
            IAELM1 = IAEL - 1
            IMPR1 = 5
            IIMPR = 0
            JIMPR = 0
            CALL IMTAIL(M,IAELM1,TAB2,TABI,TABJ,IMPR1,IIMPR,JIMPR,I)
  100    CONTINUE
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
