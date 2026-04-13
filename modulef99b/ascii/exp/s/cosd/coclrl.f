      SUBROUTINE COCLRL(M,XM,NOFR,NNR,NDIM,NTY,IAMPL2,IAMPL4,COO4,
     +                  NCLRL,NMTRL,LB5,LB6,NZBDCL)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     UTILITAIRE POUR TRAITER LES CONDITIONS AUX LIMITES EN RELATION
C     LINEAIRE DU MODULE COBDC1
C  IN :
C    NOFR   : TABLEAU NOFR(NNR) DE TOUS LES NUMEROS DE REFERENCE
C    NDIM   : DIMENSION DE L'ESPACE
C    IAMPL2, IAMPL4 : ADRESSE DES TABLEAUX 2 ET 4 DE LA S.D MPLR
C    COO4   : COORDONNEES DES NOEUDS
C    NTY    : TYPE = 2 REEL S.PRECISION ( = 5 REEL DOUBLE PRECISION)
C  OUT :
C   1) (NCLRL=-1) :  ON CREE LES TABLEAUX
C     M(IALONG) : NOMBRE DE NOEUDS SUR CHAQUE REFERENCE
C     M(IANUME) : LISTE DES NOEUDS (TRIES) POUR CHAQUE REFERENCE
C     ON RECUPERE NCRL ET NMTRL VIA LE CALL SPCLRL
C     NCRL  : NOMBRE DE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C     NMTRL : NOMBRE MAXIMUM DE TERMES EN RELATION LINEAIRE
C     => ON ADRESSE LES TABLEAUX BDC5 ET BDC6 DE LA S.D. BDCL
C   2) (NCLRL > 0)
C     ON TRIE LES NOEUDS SI DEMANDE (EPS >0) ET ON REMPLIT BDC5(LB5) ET
C     BDC6(LB6) : TABLEAUX 5 ET 6 DE LA S.D.S. BDCL(VIA LE CALL SPCLRL)
C .....................................................................
C     A. HASSIM - INRIA - 1988
C .....................................................................
      DIMENSION M(*),XM(*),NOFR(NNR),COO4(NDIM,*)
      DIMENSION NZBDCL(3,0:6)
      CHARACTER*4 CHAR4
C
      IF(NCLRL .EQ. -1) THEN
        IMPRIM = IINFO('I')
        WRITE(IMPRIM,*)'%% ATTENTION COCLRL:',
     +    ' TABLEAU EN PLUS A L APPEL DE SPCLRL (1-4-99)'
         NOEFF = M(IAMPL2+4)
         IMPL4 = M(IAMPL2+9)
         IF(NOEFF .EQ. 0 ) THEN
           WRITE(IMPRIM,*)'*** WARNING COCLRL: PAS DE NOEUDS REFERENCES'
           RETURN
         END IF
C        TABLEAU ':NUM' -> NUMEROS DES NOEUDS POUR CHAQUE REFERENCE
C        TABLEAU ':LON' -> NOMBRE DE NOEUDS POUR CHAQUE REFERENCE
C        TABLEAU ':NDL'  -> NOMBRE DE DEGREES DE LIBERTE PAR NOEUD
         CALL READRE(1,':NUM',IANUME,NOEFF,M,NSORTI)
         CALL READRE(1,':LON',IALONG,NNR,M,NSORTI)
         CALL READRE(1,':NDL',IANDL,NOEFF,M,NSORTI)
C         --- BOUCLE SUR TOUTES LES REFERENCES
         IANUMI = IANUME
         IANDLI = IANDL
         DO 2 I = 1 , NNR
           NBNOEU = 0
           DO 1 K = 1 , NOEFF
             NUREF = M( IAMPL4 + NOEFF + K - 1 )
             IF(I .EQ. 1 .AND. IMPL4 .GE. 0) THEN
               M(IANDL + K - 1) = IMPL4
             END IF
             IF( NUREF .EQ. NOFR(I) ) THEN
               NUNOEU  = M( IAMPL4 + K - 1 )
               M( IANUMI + NBNOEU ) = NUNOEU
               IF(IMPL4 .LT. 0) THEN
                 M(IANDLI + NBNOEU) = M( IAMPL4 + 2*NOEFF + K - 1 )
               END IF
               NBNOEU  = NBNOEU + 1
             END IF
    1      CONTINUE
           IF(NBNOEU .GE. 1) THEN
             IANUMI = IANUMI + NBNOEU
             IANDLI = IANDLI + NBNOEU
           END IF
           M(IALONG + I - 1) = NBNOEU
    2    CONTINUE
C        -- 1-ER APPEL : ON RECUPERE NCLRL, NMTRL ET EPS
         CALL SPCLRL(M,NOEFF,NOFR,NNR,M(IALONG),M(IANUME),M(IANDL),COO4,
     +      NDIM,NCLRL,NMTRL,M(NZBDCL(2,5)),LB5,M(NZBDCL(2,6)),LB6,EPS)
      END IF
      IF(NCLRL .GT. 0) THEN
C       -- MAJORER LES TAILLES DE BDC5 ET BDC6
        NZBDCL(3,5) = (2*NMTRL+1)*NCLRL
        CALL TYPMOT(NTY,NBREMO)
        NZBDCL(3,6) = (NMTRL+1)*NCLRL*NBREMO
        CALL READRE(1,CHAR4(NZBDCL(1,5)),NZBDCL(2,5),NZBDCL(3,5),M,NRET)
        CALL READRE(NTY,CHAR4(NZBDCL(1,6)),NZBDCL(2,6),NZBDCL(3,6),
     &              M,NRET)
        IF( EPS .GE. 0 ) THEN
C          --- ON TRIE LES NOEUDS
C         TABLEAU DES COORDONNEES (CRITERE DU TRI)
          CALL READRE(2,':CRI',IACRI,NOEFF,M,NSORTI)
          IANUMI    = IANUME
          DO 10 I = 1 ,NNR
            NBNOEU = M(IALONG+I-1)
            IF(NBNOEU .GT. 1) THEN
              DO 3 K = 1 , NBNOEU
                  NUNOEU = M( IANUMI + K - 1 )
                  XM(IACRI + K - 1 )   = COO4(1,NUNOEU)
    3         CONTINUE
C             --- 1-ERE PASSE TRIER SUIVANT CRITERE = COORDONNEES X
              CALL TRIRE1(XM(IACRI),M(IANUMI),NBNOEU)
C             --- 2-EME PASSE TRIER SUIVANT CRITERE = COORDONNEES Y
              J1 = 1
    4         LART = 1
              X1 = COO4(1,M(IANUMI+J1-1))
              XM(IACRI) = COO4(2,M(IANUMI+J1-1))
              DO 5 J = J1 + 1 , NBNOEU
                X2 = COO4(1,M(IANUMI+J-1))
                IF( ABS(X1- X2) .LT. EPS ) THEN
                  XM(IACRI + LART) = COO4(2,M(IANUMI+J-1))
                  LART = LART + 1
                ELSE
                  GO TO 6
                END IF
    5         CONTINUE
    6         CONTINUE
              IF(LART.GT.1) CALL TRIRE1(XM(IACRI),M(IANUMI+J1-1),LART)
              J1 = J
              IF(J1 .LT. NBNOEU) GO TO 4
              IF( NDIM .EQ. 3 ) THEN
C                --- 3-EME PASSE TRIER SUIVANT CRITERE = COORDONNEES Z
                 J1 = 1
    7            LART = 1
                 X1 = COO4(1,M(IANUMI+J1-1))
                 Y1 = COO4(2,M(IANUMI+J1-1))
                 XM(IACRI) = COO4(3,M(IANUMI+J1-1))
                 DO 8 J = J1 + 1 , NBNOEU
                   X2 = COO4(1,M(IANUMI+J-1))
                   Y2 = COO4(2,M(IANUMI+J-1))
                   IF( ABS(X1-X2).LT.EPS .AND. ABS(Y1-Y2).LT.EPS) THEN
                     XM(IACRI + LART) = COO4(3,M(IANUMI+J-1))
                     LART = LART + 1
                   ELSE
                     GO TO 9
                   END IF
    8            CONTINUE
    9            CONTINUE
                 IF(LART.GT.1)
     +                       CALL TRIRE1(XM(IACRI),M(IANUMI+J1-1),LART)
                 J1 = J
                 IF(J1 .LT. NBNOEU) GO TO 7
              END IF
C
            END IF
            IANUMI = IANUMI + NBNOEU
   10     CONTINUE
          CALL TUER(':CRI',M)
        END IF
C
        CALL SPCLRL(M,NOEFF,NOFR,NNR,M(IALONG),M(IANUME),m(iandl),COO4,
     +      NDIM,NCLRL,NMTRL,M(NZBDCL(2,5)),LB5,M(NZBDCL(2,6)),LB6,EPS)
        CALL TUER(':NUM',M)
        CALL TUER(':LON',M)
      ELSEIF(NCLRL.LE. 0) THEN
        PRINT * ,' ERREUR SPCLRL : NCLRL = ',NCLRL
      END IF
      END
