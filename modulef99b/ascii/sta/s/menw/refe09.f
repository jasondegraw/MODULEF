      SUBROUTINE REFE09(NR,*)
C ======================================================================
C  INTERACTIF DE REFEXX : 'COUPER'
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB INRIA MAI 1988
C ======================================================================
C
C ============================================
      LOGICAL ROTATE,REMPLI,ZOOM,ROTVS,ROTVP,GROUPE,LSTERE,TRCCUT,MIXT
     +, SUSGRA
      INTEGER SGNOBS
      COMMON/COMREF/IOPTRA(6),IALSPO,INAFFE,INFFF,INAF1,INAFF,IADIST,
     + IADRES,OBSS(3),PVUU(3),IVERTC,SHRINK,ANGLEH,ANGLEV,ROTATE,
     + REMPLI,ZOOM,XZOOM(4),ALPHAC,BETAC,ISELFA(11),ROTVS(5),ROTVP(5),
     + IAPNFA,KREF,GROUPE,NBCOGR,NCOLOR,LSTERE,EQCUT(0:4),TRCCUT,
     + IALACU,IACUTA,MIXT,SGNOBS,NAC,NBRVOL,NBFFRO,ISELFR(11),IPELEM,
     + SPEED,IALSSD,ISELSD(6),SUSGRA,VB(3),IPNB,IFACB,CRINF,VBIDON(100)
C ==========================================
C
      COMMON M(1)
      CHARACTER*20 ITEM,CODE,CAR*1,BUFFER*100
      REAL P(3,3)
C
   10 FORMAT(' >> POINT EXTERIEUR')
111   FORMAT(' EQUATION DU PLAN :',/,
     +G10.3,'*X + ',G10.3,'*Y + ',G10.3,'*Z + ',G10.3 ,' = 0')
113   FORMAT(' >> ERREUR : IL FAUT 3 POINTS POUR DEFINIR UN PLAN')
115   FORMAT('> PLAN D''EQUATION: ',
     +G10.3,'*X + ',G10.3,'*Y + ',G10.3,'*Z + ',G10.3 ,' = 0')
C
      IMP = IINFO('I')
C
      CALL RACTIV('M',1)
      CALL RACTIV('M',2)
      CALL DACTIV('G',1)
C
      CALL ADDARB(1,'COUPER...')
      CALL AFFMEN('COUPER')
      CALL AFFMEN('MENU ANNULER')
C
      IF ( EQCUT(0) .EQ. 1 ) THEN
C        ====== COUPE OPAQUE
         CALL ALLCOD(1,'CPO' )
      ELSE IF ( EQCUT(0) .EQ. 2 ) THEN
C        ====== COUPE TRANSPARENTE
         CALL ALLCOD(1,'CPT')
      ELSE IF ( EQCUT(0) .EQ. 0 ) THEN
C        ====== COUPE TRANSPARENTE
         CALL ALLCOD(1,'NCP')
      ELSE IF ( EQCUT(0) .EQ. 3 ) THEN
C        ====== COUPE TRANSPARENTE
         CALL ALLCOD(1,'SEC')
      ENDIF
C
      ICUT = EQCUT(0)
C
      NP = 0
  1   CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
      CALL HELP(CAR,'REFEXX',ITEM,*1)
  3   CONTINUE
C ==============
      IF ( ITEARB .EQ. 1 ) THEN
         GOTO 1
C
      ELSE IF ( ITEARB .GT. 1 ) THEN
         EQCUT(0) = ICUT
         CALL MESAG0('DESSIN DE REFEXX','CALCUL LA COUPE',M)
         NR = ITEARB - 2
         CALL SUBARB(1)
         RETURN 1
      ENDIF
C ===============
      IF ( NUFEN .EQ. 1 ) THEN
C
C        ======
         IF ( CODE .EQ. 'NCP' ) THEN
            IF ( ICUT .EQ. 1 ) THEN
               CALL ETECOD(1,'CPO' )
            ELSE IF ( ICUT .EQ. 2 ) THEN
               CALL ETECOD(1,'CPT')
            ELSE IF ( ICUT .EQ. 3 ) THEN
               CALL ETECOD(1,'SEC')
            ENDIF
            CALL ALLCOD(1,'NCP')
            ICUT = 0
            TRCCUT = .FALSE.
            GOTO 1
C
C        ======
         ELSE IF ( CODE .EQ. 'CPO' ) THEN
            IF ( ICUT .EQ. 0 ) THEN
               CALL ETECOD(1,'NCP')
            ELSE IF ( ICUT .EQ. 2 ) THEN
               CALL ETECOD(1,'CPT')
             ELSE IF ( ICUT .EQ. 3 ) THEN
               CALL ETECOD(1,'SEC')
            ENDIF
            CALL ALLCOD(1,'CPO')
            ICUT = 1
            GOTO 1
C
C        ======
         ELSE IF ( CODE .EQ. 'CPT' ) THEN
            IF ( ICUT .EQ. 0 ) THEN
               CALL ETECOD(1,'NCP')
            ELSE IF ( ICUT .EQ. 1 ) THEN
               CALL ETECOD(1,'CPO')
            ELSE IF ( ICUT .EQ. 3 ) THEN
               CALL ETECOD(1,'SEC')
            ENDIF
            CALL ALLCOD(1,'CPT')
            ICUT = 2
            GOTO 1
C
C        ======
         ELSE IF ( CODE .EQ. 'SEC' ) THEN
            IF ( ICUT .EQ. 0 ) THEN
               CALL ETECOD(1,'NCP' )
            ELSE IF ( ICUT .EQ. 1 ) THEN
               CALL ETECOD(1,'CPO' )
            ELSE IF ( ICUT .EQ. 2 ) THEN
               CALL ETECOD(1,'CPT')
            ENDIF
            CALL ALLCOD(1,'SEC')
            ICUT = 3
            GOTO 1
C
C        ======
         ELSE IF ( CODE .EQ. 'PE' ) THEN
            CALL RACTIV('G',1)
            CALL ALLCOD(1,'PE')
    2       CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
            CALL HELP(CAR,'REFEXX',ITEM,*2)
C
            IF ( NUFEN .EQ. 1 .OR. NUFEN .EQ. 2 ) THEN
               CALL ETECOD(1,'PE')
               CALL DACTIV('G',1)
               GOTO 3
            ENDIF
C
            CALL EFFFEG(2)
            CALL PRTEXT(2,'> JE CHERCHE LE POINT')
            CALL COPO3D(X,Y,Z,NUFAC,IREFAC,M)
            CALL EFFFEG(2)
            IF ( NUFAC .EQ. -1 ) THEN
               CALL BIP(1)
               WRITE(IMP,10)
               CALL REFECO('> POINT EXTERIEUR')
               GOTO 2
            ELSE
               NP = NP + 1
               P(1,NP) = X
               P(2,NP) = Y
               P(3,NP) = Z
               IF ( NP .EQ. 3 )THEN
                  CALL ETECOD(1,'PE')
                  CALL DACTIV('G',1)
                  GOTO 200
               ENDIF
               GOTO 2
            ENDIF
C
C        ======
         ELSE IF ( CODE .EQ. 'NP' ) THEN
            CALL RACTIV('G',1)
            CALL ALLCOD(1,'NP')
    5       CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
            CALL HELP(CAR,'REFEXX',ITEM,*5)
C
            IF ( NUFEN .EQ. 1 .OR. NUFEN .EQ. 2 ) THEN
               CALL ETECOD(1,'NP')
               CALL DACTIV('G',1)
               GOTO 3
            ENDIF
C
            CALL EFFFEG(2)
            CALL PRTEXT(2,'> JE CHERCHE LE NOEUD')
            CALL CONO3D(X,Y,Z,NUPNT,NUFAC,IREFPN,M)
            CALL EFFFEG(2)
            IF ( NUFAC .EQ. -1 ) THEN
               CALL BIP(1)
               WRITE(IMP,10)
               CALL REFECO('> POINT EXTERIEUR')
               GOTO 5
            ELSE IF ( NUFAC .EQ. -2 ) THEN
               CALL BIP(1)
               WRITE(IMP,*) ' >> PAS DE NOEUD A PROXIMITE'
               CALL REFECO('> PAS DE NOEUD A PROXIMITE')
               GOTO 5
            ELSE
               NP = NP + 1
               P(1,NP) = X
               P(2,NP) = Y
               P(3,NP) = Z
               IF ( NP .EQ. 3 )THEN
                  CALL ETECOD(1,'NP')
                  GOTO 200
               ENDIF
               GOTO 5
            ENDIF
C
         ELSE IF ( CODE .EQ. '3C' ) THEN
            CALL ALLCOD(1,'3C')
            X = 0
            Y = 0
            Z = 0
            CALL EFFFEG(2)
            CALL INPRSP(2,'> X= ',X)
            CALL EFFFEG(2)
            CALL INPRSP(2,'> Y= ',Y)
            CALL EFFFEG(2)
            CALL INPRSP(2,'> Z= ',Z)
            CALL EFFFEG(2)
            NP = NP + 1
            P(1,NP) = X
            P(2,NP) = Y
            P(3,NP) = Z
            CALL ETECOD(1,'3C')
            IF ( NP .EQ. 3 ) GOTO 200
            GOTO 1
C
         ELSE IF ( CODE .EQ. 'EQ' ) THEN
            CALL ALLCOD(1,'EQ')
            A = 0
            B = 0
            C = 0
            D = 0
            CALL EFFFEG(2)
            CALL INPRSP(2,'> A= ',A)
            CALL EFFFEG(2)
            CALL INPRSP(2,'> B= ',B)
            CALL EFFFEG(2)
            CALL INPRSP(2,'> C= ',C)
            CALL EFFFEG(2)
            CALL INPRSP(2,'> D= ',D)
            CALL EFFFEG(2)
            CALL ETECOD(1,'EQ')
            EQCUT(1) = A
            EQCUT(2) = B
            EQCUT(3) = C
            EQCUT(4) = D
            GOTO 2000
C
C        ======
         ELSE
            PRINT*,'>> REFE09: APPLICATION NON INSTALLEE'
            GOTO 1
         ENDIF
C
C ===============
      ELSE
C        === 2EME FENETRE ===
         IF ( CODE .EQ. 'ANNT' ) THEN
            CALL EFFFEG(2)
            CALL PRTEXT(2,'> POINTAGES ANNULES')
            NP = 0
            GOTO 1
         ELSE IF ( CODE .EQ. 'ANN' ) THEN
            CALL EFFFEG(2)
            CALL PRTEXT(2,'> DERNIER POINTAGE ANNULE')
            NP = NP - 1
            NP = MAX(0,NP)
            GOTO 1
         ELSE IF ( CODE .EQ. 'X' ) THEN
            IF ( NP .NE. 0 .AND. ICUT .NE. 0 ) THEN
               CALL REFECO('> ERREUR : IL FAUT DEFINIR 3 POINTS')
               WRITE(IMP,113)
               GOTO 1
            ENDIF
C
            CALL ALLCOD(2,CODE)
            EQCUT(0) = ICUT
            IF ( ICUT .NE. 0 ) THEN
               CALL REFECO('> DESSIN DE LA COUPE EN COURS')
            ELSE
               CALL REFECO('> ANNULATION DE LA COUPE EN COURS')
            ENDIF
            CALL MESAG0('DESSIN DE REFEXX','DESSINE LA COUPE',M)
            CALL ETECOD(2,CODE)
            CALL EFFFEG(2)
            NP = 0
            GOTO 1
         ELSE IF ( CODE .EQ. 'Q' )THEN
            NR = 0
            EQCUT(0) = ICUT
            CALL ALLCOD(2,CODE)
            CALL MESAG0('DESSIN DE REFEXX','CALCUL LA COUPE',M)
            CALL ETECOD(2,CODE)
            CALL SUBARB(1)
            RETURN 1
         ELSE
            CALL REFECO('>> REFE09: NON APPELABLE')
            GOTO 1
         ENDIF
      ENDIF
C ===================================================================
C
  200 CONTINUE
C     === EQUATION DU PLAN
      X1 = P(1,1)
      Y1 = P(2,1)
      Z1 = P(3,1)
C     --- 2-EME POINT
      X2 = P(1,2)
      Y2 = P(2,2)
      Z2 = P(3,2)
C     --- 3-EME POINT
      X3 = P(1,3)
      Y3 = P(2,3)
      Z3 = P(3,3)
C     --- CALCUL DES COEFFICIENTS
      EQCUT(1) = (Y2-Y1)*(Z3-Z1) - (Z2-Z1)*(Y3-Y1)
      EQCUT(2) = (Z2-Z1)*(X3-X1) - (X2-X1)*(Z3-Z1)
      EQCUT(3) = (X2-X1)*(Y3-Y1) - (Y2-Y1)*(X3-X1)
      EQCUT(4) = -( EQCUT(1)*X1 + EQCUT(2)*Y1 + EQCUT(3)*Z1 )
      DNORM = SQRT(EQCUT(1)**2 +  EQCUT(2)**2 +  EQCUT(3)**2 )
      IF ( DNORM .NE. 0 ) THEN
         EQCUT(1) = EQCUT(1) / DNORM
         EQCUT(2) = EQCUT(2) / DNORM
         EQCUT(3) = EQCUT(3) / DNORM
         EQCUT(4) = EQCUT(4) / DNORM
      ENDIF
 2000 CONTINUE
      WRITE(IMP,111) EQCUT(1),EQCUT(2),EQCUT(3),EQCUT(4)
      BUFFER = ' '
      WRITE(BUFFER,115) EQCUT(1),EQCUT(2),EQCUT(3),EQCUT(4)
      CALL REFECO(BUFFER)
C
      TRCCUT = .FALSE.
      NP = 0
C
      GOTO 1
      END
