      SUBROUTINE RECOEI(M2,XM2,NEMAX,NPMAX,
     +           NE1,NP1,COOR1,SIMP1,VOIS1,POID1,
     +           NE2,NP2,COOR2,SIMP2,VOIS2,POID2,
     +           NE ,NP ,COOR ,SIMP ,VOIS ,POIDS,IRET)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RECOLLEMENT DE DEUX MAILLAGES 'SIMP,VOIS' ET 
C  ---   DE DEUX POIDS 'POID1,POID2' S'APPUYANT SUR CES MAILLAGES  
C   MAILLAGE 1 : COMPLEMENTAIRE DU FRONTALIER
C   MAILLAGE 2 : CONTROLE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
C  OUT : IRET = 0 SI OK
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE INRIA 1994
C .....................................................................
      DIMENSION M2(*),XM2(*)
      INTEGER   NE1,NP1,SIMP1(3,NE1),VOIS1(3,NE1)
      REAL      COOR1(2,NP1),POID1(NP1)
      INTEGER   NE2,NP2,SIMP2(3,NE2),VOIS2(3,NE2)
      REAL      COOR2(2,NP2),POID2(NP2) 
      INTEGER   IRET,NEMAX,NPMAX
      INTEGER   NE,NP,SIMP(3,NEMAX),VOIS(3,NEMAX)
      REAL      COOR(2,NPMAX),POIDS(NPMAX) 
C
      INTEGER CUBE 
C
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
C
      IRET = 0  
      CUBE = 4
C     -------------------------------------------------------
C     ---       RECHERCHE DES POINTS COMMUNS              ---
C     -------------------------------------------------------
C     ---   LES POINTS CANDIDATS (I.E. LA FRONTIERE) :
      CALL READRE(1,'PO1F',IPOFR1,NP1,M2,NRET)
      CALL READRE(1,'NUD1',IANUC1,NP1,M2,NRET)
      CALL READRE(1,'PO2F',IPOFR2,NP2,M2,NRET) 
      CALL READRE(1,'NUD2',IANUC2,NP2,M2,NRET)
      DO 1 I=1,NP1
         M2(IPOFR1 + I - 1 ) = 0 
         POIDS(I)            = POID1(I)
    1 CONTINUE
      DO 3 I=1,NE1 
         DO  3 J=1,3
            IV = VOIS1(J,I)
            IF ( IV .EQ. 0 ) THEN 
               DO 2 K=1,3 
                  IF ( K .NE. J ) THEN 
                     IP                   = SIMP1(K,I) 
                     IF ( IP .GT. CUBE ) THEN
                        M2(IPOFR1 + IP - 1)  = IP 
                     END IF
                  END IF
    2          CONTINUE
            END IF
    3 CONTINUE 
      IFR1 = 0 
      DO 4 I=1,NP1 
         IF ( M2 ( IPOFR1 + I - 1 ) .NE. 0 ) THEN
            IFR1 = IFR1 + 1 
            M2(IANUC1 + IFR1 - 1 ) = I 
         END IF
    4 CONTINUE
      CALL READRE(1,'NUD1',IANUC1,IFR1,M2,NRET)
C
      DO 10 I=1,NP2
         M2(IPOFR2 + I - 1 ) = 0
   10 CONTINUE
      DO 12 I=1,NE2 
         DO  12 J=1,3
            IV = VOIS2(J,I)
            IF ( IV .EQ. 0 ) THEN 
               DO 11 K=1,3 
                  IF ( K .NE. J ) THEN 
                     IP                   = SIMP2(K,I)
                     M2(IPOFR2 + IP - 1)  = IP
                  END IF
   11          CONTINUE
            END IF
   12 CONTINUE 
      IFR2 = 0
      DO 13 I=1,NP2 
         IF ( M2 ( IPOFR2 + I - 1 ) .NE. 0 ) THEN
            IFR2 = IFR2 + 1
            M2(IANUC2 + IFR2 - 1 ) = I
         END IF
   13 CONTINUE
      CALL READRE(1,'NUD2',IANUC2,IFR2,M2,NRET)
C
      IF ( IFR1 .NE. IFR2 ) THEN 
         WRITE (IMPRIM,*) ' %% RECOEI : FRONTIERES INCOMPATIBLES ',
     +                    IFR1,IFR2 
         IRET = 1 
         RETURN
      END IF 
C
C     ---   LES POINTS CANDIDATS (CODAGE PUIS TRI) : 
C
      CALL READRE(2,'COD1',IACOD1,2*IFR1,M2,NRET)
C     ---   BASE DE CODAGE :
      DO 20 I=1,IFR1
         IP   = M2( IANUC1 + I - 1 )
         XM2(IACOD1 + 2*(I-1)     ) = ANINT(COOR1(1,IP)/128.) 
         XM2(IACOD1 + 2*(I-1) + 1 ) = COOR1(2,IP)
   20 CONTINUE
      CALL HEAX2R(XM2(IACOD1),M2(IANUC1),IFR1)
      DO 21 I=1,IFR2
         IP   = M2( IANUC2 + I - 1 )
         XM2(IACOD1 + 2*(I-1)     ) = ANINT(COOR2(1,IP)/128.) 
         XM2(IACOD1 + 2*(I-1) + 1 ) = COOR2(2,IP)
   21 CONTINUE
      CALL HEAX2R(XM2(IACOD1),M2(IANUC2),IFR2) 
      CALL TUER('COD1',M2)
C
C     ---  TABLEAU DES POINTS COMMUNS  :
C
      CALL READRE(1,':POC2',IAPOC2,NP2,M2,NRET) 
      DO 30 I=1,NP2
         M2(IAPOC2 + I - 1 ) = 0
   30 CONTINUE  
      DO 31 I=1,IFR2 
         IP1 = M2(IANUC1 + I - 1 )
         IP2 = M2(IANUC2 + I - 1 )
         M2(IAPOC2 + IP2 - 1 ) = IP1 
C         PRINT *,IP1,IP2,COOR1(1,IP1),COOR2(1,IP2),
C     +                   COOR1(2,IP1),COOR2(2,IP2)
   31 CONTINUE  
C     ---------------------------------------------
C     ------   RECOLLEMENT PROPREMENT DIT    ------
C     --------------------------------------------- 
C     ETAPE 1 : LES SIMPLEXES, LES COORDONNEES , LES POIDS
      INUM = NP1
      DO 40 I=1,NE2 
         II = I + NE1
         DO 40 J=1,3
            IP2  = SIMP2(J,I)
            ICOM =  M2(IAPOC2 + IP2 - 1 )
            IF ( ICOM .EQ. 0 ) THEN 
C              ------     POINT NON COMMUN
               INUM = INUM + 1 
               M2(IAPOC2 + IP2 - 1 ) = - INUM 
               SIMP(J,II)   = INUM 
               COOR(1,INUM) = COOR2(1,IP2)
               COOR(2,INUM) = COOR2(2,IP2)
               POIDS(INUM)  = POID2(IP2)
            ELSE  IF ( ICOM .LT. 0 ) THEN
C              ------     POINT NON COMMUN DEJA VU
               SIMP(J,II) = - ICOM
            ELSE
C              ------     POINT COMMUN 
               SIMP(J,II)   =  ICOM 
               POIDS(ICOM) =  POID2(IP2)
            END IF
   40 CONTINUE
      CALL TUER(':POC2',M2)
      CALL TUER('PO1F',M2)
      CALL TUER('PO2F',M2)
      CALL TUER('NUD1',M2)
      CALL TUER('NUD2',M2)
      NE = NE1 + NE2
      NP = NP1 + NP2 - IFR1 
C     ETAPE 2 : LES VOISINS 
      NSMAX  = 3 * NPMAX
      NHCOD  = NSMAX
      CALL READRE(1,':COD',IACOD,NHCOD,M2,IRET)
      CALL READRE(1,':ART',IAART,3*NE,M2,IRET)
      IF (IMPRE .GT. 2) THEN
         WRITE(IMPRIM,*)
         WRITE(IMPRIM,*) '(RECOEI) : CONSTRUCTION DES VOISINS CONT'
      ENDIF 
      CALL TABVOI(NE,SIMP,NHCOD,M2(IACOD),M2(IAART),VOIS)
C debut provisoire 
         print *,' fin recoei '  
         impre = 10
         call MESQUA(coor,simp,1,NE,QUALMI,QUALMA) 
         call conto2(ne,simp,vois)
C  fin provisoire
      CALL TUER(':COD',M2)
      CALL TUER(':ART',M2)  
      END
