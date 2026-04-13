      SUBROUTINE ES2P2X(NOTELM,NOTELF,X,Y,SURM,LSURM,SURF,SIG0,LSURF,
     &                   ARET,LARET,NDSDE,NOREF,NDSM,NOPTIO,TEMPER,BE,
     &                   LVECT,XAR,YAR,DELTA,ES,E,ALF,XX,YY,
     &                   DELT1,DELT2,A)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES ( ELASTICITE)
C    ---    INTERPOLATION LAGRANGE DEGRE 2 SURF UN TRIANGLE DROIT
C    PARAMETRE : VOIR BROCHURE 95 OU PROGRAMME DE DOC ESXDOC
C    ---------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :     A.PERRONNET . LAN189 . PL GEORGE . INRIA .
C                    P. PATE                SIMULOG 1992
C  ....................................................................
      DIMENSION NOREF(LVECT,*),NOTELF(LVECT,*),NOTELM(LVECT,*)
      INTEGER IP(4),IB(3),II(3,6),ISI(9)
      DOUBLE PRECISION A(LVECT,3),XAR(LVECT,*),YAR(LVECT,3),
     &    DELTA(LVECT),DELT1(LVECT), DELT2(LVECT),ES(6,LVECT),
     &    ALF(3,LVECT),E(6,LVECT)
      DOUBLE PRECISION SURF(NDSM,2,3,LVECT),BE(LVECT,NDSM,*),
     &                 ARET(NDSM,2,3,LVECT,3),SURM(9,LVECT),
     &                 TEMPER(LVECT,NDSM,*),SIG0(NDSM,3,3,LVECT)
      REAL X(LVECT,*),Y(LVECT,*),XX(LVECT,3),YY(LVECT,3)
      COMMON/THELA0/IN1,INDICS,INDICE,INDICP,MWW(1020)
C
      DATA IP /2, 3, 1, 2/
      DATA IB /1, 3, 2/
      DATA ISI /-1, 1, -1, -1, -1, 1, 1, -1, -1/
      DATA II /1, 3, 5, 2, 4, 6, 3, 5, 1,
     &         4, 6, 2, 7, 9, 11, 8, 10, 12/ 
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      IF (INDICS .NE. 1) THEN
         DO 1 I = 1, 3
            DO 1 LV = 1, LVECT
               XAR (LV,I) = DBLE(X(LV,IP(I))) - DBLE(X(LV,I)) 
               YAR (LV,I) = DBLE(Y(LV,IP(I))) - DBLE(Y(LV,I))
    1    CONTINUE
         DO 3 LV = 1, LVECT
            DELTA(LV) = XAR(LV,3)*YAR(LV,1) - XAR(LV,1)*YAR(LV,3) 
 3       CONTINUE
         INDICS = 1
      ENDIF
C
C
      DO 4 LV = 1, LVECT
          DELT1(LV) =  DELTA(LV) / 6.D+00
  4   CONTINUE
C
C
C --  INTEGRATION : TERMES SURFFACIQUES  ----
C
      NCOMP = 2
      NPI = 3
      IF ( IABS(NOTELF(1,1)) .GE. 20 ) THEN
         DO 5 J=1,3
            DO 5 LV=1,LVECT  
              XX(LV,J) = ( X(LV,J) + X(LV,IP(J)) ) / 2.
              YY(LV,J) = ( Y(LV,J) + Y(LV,IP(J)) ) / 2.
 5       CONTINUE
         CALL SPUVEL('EFOO',NDSDE,XX,YY,N,NDSM,NCOMP,LVECT,
     &             SURF(1,1,1,1),NPI)
      END IF
      DO 7 N=1,NDSM
         DO 6 J=1,3
            DO 6 I=1,2
               IJ = 2 * ( J - 1 ) + I
               IJ6 = IJ + 6
               DO 8 LV=1,LVECT 
                  BE(LV,N,IJ)  = 0.D+00
                  BE(LV,N,IJ6) = SURF(N,I,J,LV) * DELT1(LV)
 8             CONTINUE
 6          CONTINUE
 7       CONTINUE
C
C   --  INTEGRATION : TERMES DE BORD  ----
C
      DO 9 LV =1,LVECT
      DO 9 NB =1,3
         IF( NOREF(LV,NB) .NE. 0 ) THEN
            DELT1(LV) = DSQRT(XAR(LV,NB)**2 + YAR(LV,NB)**2 ) 
     &                   / 6.D+00
            DELT2(LV) = 4.D+00 * DELT1(LV)
            IF ( IABS(NOTELF(LV,NB+1)) .GE. 20 ) THEN
               NCOMP = 2
               XX(LV,1) = X(LV,NB)
               YY(LV,1) = Y(LV,NB)
               CALL SPUVEL('EFOF',NOREF(LV,NB),XX(LV,1),YY(LV,1),
     &                     N,NDSM,NCOMP,1,ARET(1,1,1,LV,NB),1)
               XX(LV,2) = X(LV,IP(NB))
               YY(LV,2) = Y(LV,IP(NB))
               CALL SPUVEL('EFOF',NOREF(LV,NB),XX(LV,2),YY(LV,2),
     &                     N,NDSM,NCOMP,1,ARET(1,1,2,LV,NB),1)
               XX(LV,3) = ( X(LV,NB) + X(LV,IP(NB)) ) / 2.
               YY(LV,3) = ( Y(LV,NB) + Y(LV,IP(NB)) ) / 2.
               CALL SPUVEL('EFOF',NOREF(LV,NB),XX(LV,3),YY(LV,3),
     &                     N,NDSM,NCOMP,1,ARET(1,1,3,LV,NB),1)
            ENDIF
         DO 13 N=1,NDSM    
           DO 11 I=1,2
              DO 12 J=1,2
                BE(LV,N,II(NB,(J-1)*2+I)) = BE(LV,N,II(NB,(J-1)*2+I)) +
     &                 DELT1(LV)*ARET(N,I,J,LV,NB)
 12          CONTINUE
             BE(LV,N,II(NB,4+I)) = BE(LV,N,II(NB,4+I)) + 
     &                 DELT2(LV)*ARET(N,I,3,LV,NB)
 11        CONTINUE
 13      CONTINUE
         END IF
 9    CONTINUE
C
C
C     PROBLEME CLASSIQUE
C     ------------------
       IF ( NOPTIO .EQ. 0 ) RETURN 
C
C     CONTRIBUTIONS DES CONTRAINTES INITIALES
C     ---------------------------------------
      IF ( (NOPTIO .EQ. 3) .OR . (NOPTIO .EQ. 4) ) THEN
       IF ( NOTELF(1,1) .GE. 20 ) THEN
          NCOMP = 3 
          NPI = 3
          DO 15 J=1,3
          DO 15 LV=1,LVECT  
             XX(LV,J) = ( X(LV,J) + X(LV,IP(J)) ) / 2.
             YY(LV,J) = ( Y(LV,J) + Y(LV,IP(J)) ) / 2.
 15       CONTINUE
          CALL SPUVEL('SIGM',NDSDE,XX,YY,N,NDSM,NCOMP,LVECT,
     &             SIG0(1,1,1,1),NPI)
       END IF
C
      DO 18 I =1,2  
C     BOUCLE SUR LES COMPOSANTES
      DO 18 J =1,3  
C     BOUCLE SUR LE NOEUDS
         IJ = 2 * ( J - 1 ) + I
         IJ6 = IJ + 6
         DO 19 IPI =1,3
C   BOUCLES SIR LES POINTS D'INTEGRATION
            ISS = (J-1)*3 +IPI
            ISM = (IP(J+1)-1)*3 +IPI
            DO 20 N=1,NDSM
            DO 20 LV = 1, LVECT
               BE(LV,N,IJ) = BE(LV,N,IJ) - ISI(ISS) * 
     &            ( SIG0(N,IB(I),IPI,LV)*YAR(LV,IP(J)) -
     &              SIG0(N,IB(I+1),IPI,LV)*XAR(LV,IP(J)) ) / 6.D0
               BE(LV,N,IJ6) = BE(LV,N,IJ6) - ISI(ISM) * 
     &            ( SIG0(N,IB(I),IPI,LV)*YAR(LV,IPI) -
     &              SIG0(N,IB(I+1),IPI,LV)*XAR(LV,IPI) ) / 3.D0
 20         CONTINUE
 19      CONTINUE
 18   CONTINUE
      ENDIF
C
      IF ( NOPTIO .EQ. 4 ) RETURN
C     CONTRIBUTIONS DES CONTRAINTES THERMIQUES
C     ----------------------------------------
C     CALCUL DANS TOUS LES CAS DE LA MATRICE D ELASTICITE E(6)
C
      IF ( (NOPTIO .EQ. 2) .OR . (NOPTIO .EQ. 3) ) THEN
         IF ( INDICE .NE. 1 ) THEN
C
C      APPEL DU SP SPELAS MODIFIANT SURM
C
            IF ( IABS( NOTELM(1,1) ) .GE. 20 ) THEN
               N      = 0
               DO 25 LV=1,LVECT
                  XX(LV,1)  = ( X(LV,1) + X(LV,2) + X(LV,3) ) / 3.
                  YY(LV,1)  = ( Y(LV,1) + Y(LV,2) + Y(LV,3) ) / 3.
 25            CONTINUE
               LVAL1  = 1
               NCOMP = 2
               NPI = 1
               IF ( NOTELM(1,1) .LE. -20 ) NCOMP = 6
               CALL SPUVEL('ELAS',NDSDE,XX,YY,N,LVAL1,NCOMP,LVECT,
     &               SURM(1,LVECT),NPI)
C     
            ENDIF
            CALL EN2ELA(NOTELM(1,1),SURM,E,LVECT)
            CALL TRTATA(E,ES,6*NBREMO*LVECT)
            INDICE = 1
         ENDIF
C
         IF (INDICP .NE. 0) THEN
           IF ( IABS( NOTELM(1,1) ) .GE. 20 ) THEN
              N      = 0
              DO 26 LV=1,LVECT
                 XX(LV,1)  = ( X(LV,1) + X(LV,2) + X(LV,3) ) / 3.
                 YY(LV,1)  = ( Y(LV,1) + Y(LV,2) + Y(LV,3) ) / 3.
 26           CONTINUE
              LVAL1  = 1
              NCOMP = 3
              NPI = 1
              CALL SPUVEL('DILA',NDSDE,XX,YY,N,LVAL1,NCOMP,LVECT,
     &             SURM(7,1),NPI)
           ENDIF
C
           IF (NOTELM(1,1) .GE. 0) THEN
C       CAS ISOTROPE
             DO 28 LV = 1,LVECT
                ALF(1,LV) = SURM(7,LV)
                ALF(2,LV) = 0.D0
                ALF(3,LV) = ALF(1,LV)
 28          CONTINUE
           ELSE
C       CAS ANISOTROPE
             DO 29 LV = 1,LVECT
                ALF(1,LV) = SURM(7,LV)
                ALF(2,LV) = SURM(8,LV)
                ALF(3,LV) = SURM(9,LV)
 29          CONTINUE
           ENDIF
           INDICP = 1
         ENDIF
C
C
C     CALCUL DE LA MATRICE TENSEUR D'ELASTICITE * TENSEUR THERMIQUE
C
      DO 30 LV=1,LVECT
         A(LV,1) = ALF(1,LV)*ES(1,LV) + ALF(3,LV)*ES(2,LV) +
     &             ALF(2,LV)*ES(4,LV)
         A(LV,2) = ALF(1,LV)*ES(2,LV) + ALF(3,LV)*ES(3,LV) + 
     &             ALF(2,LV)*ES(5,LV)
         A(LV,3) = ALF(1,LV)*ES(4,LV) + ALF(3,LV)*ES(5,LV) +
     &             ALF(2,LV)*ES(6,LV)
 30   CONTINUE
C
      DO 31 I =1,2   
C    BOUCLE SUR LES COMPOSANTES
      DO 31 J =1,3  
C     BOUCLE SUR LE NOEUDS
         IJ = 2 * ( J - 1 ) + I
         IJ6 = IJ + 6
         DO 32 IPI =1,3  
C  BOUCLES SIR LES POINTS D'INTEGRATION
            ISS = (J-1)*3 +IPI
            ISM = (IP(J+1)-1)*3 +IPI
            DO 33 N=1,NDSM
            DO 33 LV = 1, LVECT
             BE(LV,N,IJ ) = BE(LV,N,IJ ) + ISI(ISS)*TEMPER(LV,N,IPI+3)*
     &                 ( A(LV,IB( I ))*YAR(LV,IP(J))  -
     &                   A(LV,IB(I+1))*XAR(LV,IP(J)) ) / 6.D0
             BE(LV,N,IJ6) = BE(LV,N,IJ6) + ISI(ISM)*TEMPER(LV,N,IPI+3)*
     &                 ( A(LV,IB( I ))*YAR(LV,IPI) -
     &                   A(LV,IB(I+1))*XAR(LV,IPI) ) / 3.D0
 33            CONTINUE
 32      CONTINUE
 31   CONTINUE
      ENDIF
      END
