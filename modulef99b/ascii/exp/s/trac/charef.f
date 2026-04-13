      SUBROUTINE CHAREF(XIN,YIN,ITYPE,IREF,IRET,LSSD,M)
C ======================================================================
C BUT : CHANGER LA REFERENCE D'UNE ENTITE GEOMETRIQUE
C ======================================================================
C ENTREE :
C     XIN,YIN COORDONNEES DU POINTAGE DANS LE MASQUE DEFINI PAR PRSPCT
C     ITYPE : TYPE D'ENTITE
C           = 1 --> POINT
C           = 2 --> ARETE
C           = 3 --> FACETTE
C           = 4 --> ELEMENT GROSSIER
C           = 5 --> SOUS-DOMAINE
C           = 6 --> POINT ARETE FACE
C     IREF : LA NOUVELLE REFERENCE OU NUMERO DE SOUS DOMAINE
C            SI = -1 --> PREMIER PLAN (ITYPIN = 3)
C
C SORTIE :
C     IRET = 0 SI TOUT S'EST BIEN PASSE
C          = 1 SINON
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
      INTEGER M(*)
      CHARACTER*100 BUFFER
      REAL P1(3),P2(3),COORP(3,20),XX(20),YY(20),ZZ(20)
      INTEGER COULRF,NONO(20),NUAR(20),C1,C2,LSSD(2,*),NF(10),NFP(10)
      LOGICAL LSHRNK
C
      COMMON/ALGEOM/NGEOM,NGEO0,IAGEO0,LGEO0,
     +                    NGEO1,IAGEO1,LGEO1,
     +                    NGEO2,IAGEO2,LGEO2,
     +                    NGEO3,IAGEO3,LGEO3,
     +                    NGEO4,IAGEO4,LGEO4,
     +                    NGEO5,IAGEO5,LGEO5,
     +                    NGEO6,IAGEO6,LGEO6,
     +                    NGEO7,IAGEO7,LGEO7
C
   10 FORMAT(' >> REFERENCE DU POINT ',I4,' CHANGEE DE ',I4,' A ',I4)
   20 FORMAT(' >> REFERENCE DE L''ARETE ',I4,' CHANGEE DE ',I4,' A ',I4)
   30 FORMAT(' >> REFERENCE DE LA FACE ',I4,' CHANGEE DE ',I4,' A ',I4)
   40 FORMAT(' >> REFERENCE DE L''ELEMENT GROSSIER ',I4,
     +       ' CHANGEE DE ',I4,' A ',I4)
   50 FORMAT(' >> POINT EXTERIEUR')
   60 FORMAT(' >> PAS DE NOEUD A PROXIMITE')
   70 FORMAT(' >> PAS DE NOEUD SUR LE PLAN DE COUPE')
   80 FORMAT(' >> CECI EST UNE FACETTE DUE A LA COUPE !')
   90 FORMAT(' >> LES SOUS DOMAINES DOIVENT ETRE INDIQUES SUR UN ',
     +       'PLAN DE COUPE')
  100 FORMAT('>> NUMERO DE SOUS-DOMAINE MIS A ',I3)
C
      IMP = IINFO('I')
      CALL INIMSQ(1)
C
      X = XIN
      Y = YIN
      LSHRNK = .FALSE.
C
      IF ( ITYPE .EQ. 1 ) THEN
         CALL CONO3D(X,Y,Z,NUPNT,NUFAC,IREFPN,M)
         IF ( NUFAC .EQ. -1 ) THEN
            IRET = 1
            CALL REFECO('> POINT EXTERIEUR')
         ELSE IF ( NUFAC .EQ. -2 ) THEN
            IRET = 1
            CALL REFECO('> PAS DE NOEUD A PROXIMITE')
         ELSE IF ( NUFAC .EQ. -3 ) THEN
            IRET = 1
            CALL REFECO('> PAS DE NOEUD SUR LE PLAN DE COUPE')
         ELSE
            M(IAGEO7 - 1 + NUPNT) = IREF
            BUFFER = ' '
            WRITE(IMP,10) NUPNT,IREFPN,IREF
            WRITE(BUFFER,10) NUPNT,IREFPN,IREF
            CALL REFECO(BUFFER)
            IRET = 0
C
            IF ( REMPLI ) THEN
               ICOL = 0
            ELSE
               ICOL = COULRF(-1)
            ENDIF
            CALL LIGH3(0,0,ICOL)
            CALL THICK(1.)
            CALL TXT3D('*',1,X,Y,Z)
            CALL THICK(0.01)
C
         ENDIF
C
      ELSE IF ( ITYPE .EQ. 2 ) THEN
         CALL ACQARE(X,Y,NUARE,NREFAR,P1,P2,M)
         IF ( NUARE .EQ. -1 ) THEN
            IRET = 1
            CALL REFECO('> POINT EXTERIEUR')
         ELSE
            M(IAGEO5 - 1 + 3*NUARE) = IREF
            BUFFER =  ' '
            WRITE(IMP,20) NUARE,NREFAR,IREF
            WRITE(BUFFER,20) NUARE,NREFAR,IREF
            CALL REFECO(BUFFER)
            IRET = 0
C
            CALL THICK(0.5)
            IF ( REMPLI ) THEN
               ICOL = 0
            ELSE
               ICOL = COULRF(-1)
            ENDIF
            CALL LIGH3(0,0,ICOL)
            CALL MOV3TO(P1(1),P1(2),P1(3))
            CALL LIN3TO(P2(1),P2(2),P2(3))
            CALL THICK(0.01)
C
         ENDIF
C ========
C
      ELSE IF ( ITYPE .EQ. 3 ) THEN
C        === FACES =====================
         CALL COPO3D(X,Y,Z,NUFAC,IREFAC,M)
         IF ( NUFAC .EQ. -1 ) THEN
            IRET = 1
            CALL REFECO('> POINT EXTERIEUR')
         ELSE IF ( NUFAC .EQ. -3 ) THEN
            IRET = 1
            CALL REFECO('> CE POINT APPARTIENT AU PLAN DE COUPE')
         ELSE
            IPF = M(IAPNFA+NUFAC-1)
            IF ( IREF .NE. -1 ) THEN
               NBRAR = M(IAGEO4 - 1 + IPF )
               M(IAGEO4 + IPF + NBRAR ) = IREF
               BUFFER =  ' '
               WRITE(IMP,30) NUFAC,IREFAC,IREF
               WRITE(BUFFER,30) NUFAC,IREFAC,IREF
               CALL REFECO(BUFFER)
            ENDIF
            IRET = 0
C
            IOPT = IOPTRA(1)
            IOPTA = ABS(IOPT)
            IF ( IOPTA.EQ.4 .OR. IOPTA.EQ.5 .OR. IOPTA.EQ.6 .OR.
     +           IOPTA.EQ.8 ) LSHRNK = .TRUE.
            IPE = IPF - 1
            CALL COORPF(IPE,M(IAGEO4),M(IAGEO5),M(IAGEO6),
     +                  NONO,NNO,NUAR,NCGF)
C
            CALL COORPO (NNO,NONO,M(IAGEO6),COORP)
C
            IF ( LSHRNK ) CALL COPOSH (NNO,COORP,3,SHRINK)
C
            DO 23 I = 1 , NNO
               XX(I) = COORP(1,I)
               YY(I) = COORP(2,I)
               ZZ(I) = COORP(3,I)
   23       CONTINUE
C
            IF ( IREF .NE. -1 ) THEN
               IREFC = IREF
            ELSE
               IREFC = IREFAC
            ENDIF
C
            IF ( LSHRNK ) GOTO 21
C
            IF ( NCOLOR .LE. 2 ) THEN
C
               IF ( IOPT .LT. 0 ) THEN
C                COULEUR DU FOND POUR LES ARETES
                 IF ( REMPLI ) THEN
                    C1 = 0
                    C2 = 1
                  ELSE
                    C1 = 1
                    C2 = 0
                  ENDIF
C
               ELSE
                 IF ( REMPLI ) THEN
                    C1 = 0
                    C2 = 0
                 ELSE
                    C1 = 1
                    C2 = 1
                 ENDIF
               ENDIF
               IF (IREF .EQ. -1) CALL SWAPI(C1,C2)
C
            ELSE
               IF ( IOPT .LT. 0 ) THEN
                 IF ( REMPLI ) THEN
                    C1 = COULRF(IREFC)
                    C2 = 0
                 ELSE
                    CALL THICK(0.3)
                    C1 = 0
                    C2 = COULRF(IREFC)
                  ENDIF
               ELSE
                  IF ( REMPLI ) THEN
                    C1 = COULRF(IREFC)
                    C2 = C1
                  ELSE
                    CALL THICK(0.3)
                    C1 = 0
                    C2 = COULRF(IREFC)
                  ENDIF
               ENDIF
            END IF
C
            GOTO 22
C
   21       CONTINUE
C           === SHRINK
            IF (NCOLOR .LE. 2) THEN
              IF ( REMPLI ) THEN
C                PAS LA COULEUR DU FOND POUR LES FACES
                 C1 = 0
C                COULEUR DU FOND POUR LES ARETES
                 C2 = 1
              ELSE
                 C1 = 1
                 C2 = 0
              ENDIF
              IF (IREF .EQ. -1) CALL SWAPI(C1,C2)
           ELSE
              IF ( REMPLI ) THEN
C                COULEUR FACE
                 C1 = COULRF(IREFC)
C                COULEUR DE L'ARETE
                 C2 = COULRF(IREFC + 5)
              ELSE
                 C1 = 0
                 C2 = COULRF(IREFC)
              ENDIF
           END IF
C
   22      CONTINUE
C
            CALL POLY3F(XX,YY,ZZ,NNO,C1,C2,2)
C
         ENDIF
C
C =======
C
      ELSE IF ( ITYPE .EQ. 6 ) THEN
C        ==== POINT ARETE FACE ====
         CALL COPO3D(X,Y,Z,NUFAC,IREFAC,M)
         IF ( NUFAC .EQ. -1 ) THEN
            IRET = 1
            CALL REFECO('> POINT EXTERIEUR')
         ELSE IF ( NUFAC .EQ. -3 ) THEN
            IRET = 1
            CALL REFECO('> CE POINT APPARTIENT AU PLAN DE COUPE')
         ELSE
            IPF = M(IAPNFA+NUFAC-1)
            NBRAR = M(IAGEO4 - 1 + IPF )
            M(IAGEO4 + IPF + NBRAR ) = IREF
C            BUFFER = ' '
            WRITE(IMP,30) NUFAC,IREFAC,IREF
C            WRITE(BUFFER,30) NUFAC,IREFAC,IREF
C            CALL REFECO(BUFFER)
            IRET = 0
C
            IOPT = IOPTRA(1)
            IOPTA = ABS(IOPT)
            IF ( IOPTA.EQ.4 .OR. IOPTA.EQ.5 .OR. IOPTA.EQ.5 .OR.
     +           IOPTA.EQ.6 ) LSHRNK = .TRUE.
            IPE = IPF - 1
            CALL COORPF(IPE,M(IAGEO4),M(IAGEO5),M(IAGEO6),
     +                  NONO,NNO,NUAR,NCGF)
C
            CALL COORPO (NNO,NONO,M(IAGEO6),COORP)
C
            IF ( LSHRNK ) CALL COPOSH (NNO,COORP,3,SHRINK)
C
            DO 27 I = 1 , NNO
               NREFAR = M(IAGEO5 - 1 + 3*NUAR(I))
               M(IAGEO5 - 1 + 3*NUAR(I)) = IREF
C               BUFFER = ' '
               WRITE(IMP,20) NUAR(I),NREFAR,IREF
C               WRITE(BUFFER,20) NUAR(I),NREFAR,IREF
C               CALL REFECO(BUFFER)
   27       CONTINUE
C
            DO 28 I = 1 , NNO
               IREFPN = M(IAGEO7 - 1 + NONO(I))
               M(IAGEO7 - 1 + NONO(I)) = IREF
C               BUFFER =  ' '
               WRITE(IMP,10) NONO(I),IREFPN,IREF
C               WRITE(BUFFER,10) NONO(I),IREFPN,IREF
C               CALL REFECO(BUFFER)
C
               XX(I) = COORP(1,I)
               YY(I) = COORP(2,I)
               ZZ(I) = COORP(3,I)
   28       CONTINUE
C
            CALL REFECO('> POINTS ARETES ET FACE CHANGES')
C
            IF ( LSHRNK ) GOTO 29
C
            IF ( NCOLOR .LE. 2 ) THEN
C
               IF ( IOPT .LT. 0 ) THEN
C                COULEUR DU FOND POUR LES ARETES
                 IF ( REMPLI ) THEN
                    C1 = 0
                    C2 = 1
                  ELSE
                    C1 = 1
                    C2 = 0
                  ENDIF
C
               ELSE
                 IF ( REMPLI ) THEN
                    C1 = 0
                    C2 = 0
                 ELSE
                    C1 = 1
                    C2 = 1
                 ENDIF
               ENDIF
C
            ELSE
               IF ( IOPT .LT. 0 ) THEN
                 IF ( REMPLI ) THEN
                    C1 = COULRF(IREF)
                    C2 = 0
                 ELSE
                    CALL THICK(0.3)
                    C1 = 0
                    C2 = COULRF(IREF)
                  ENDIF
               ELSE
                  IF ( REMPLI ) THEN
                    C1 = COULRF(IREF)
                    C2 = C1
                  ELSE
                    CALL THICK(0.3)
                    C1 = 0
                    C2 = COULRF(IREF)
                  ENDIF
               ENDIF
            END IF
C
            GOTO 31
C
   29       CONTINUE
C           === SHRINK
            IF (NCOLOR .LE. 2) THEN
              IF ( REMPLI ) THEN
C                PAS LA COULEUR DU FOND POUR LES FACES
                 C1 = 0
C                COULEUR DU FOND POUR LES ARETES
                 C2 = 1
              ELSE
                 C1 = 1
                 C2 = 0
              ENDIF
           ELSE
              IF ( REMPLI ) THEN
C                COULEUR FACE
                 C1 = COULRF(IREF)
C                COULEUR DE L'ARETE
                 C2 = COULRF(IREF + 5)
              ELSE
                 C1 = 0
                 C2 = COULRF(IREF)
              ENDIF
           END IF
C
   31      CONTINUE
C
            CALL POLY3F(XX,YY,ZZ,NNO,C1,C2,2)
C
         ENDIF
C
C
      ELSE IF ( ITYPE .EQ. 5 ) THEN
C        === NUMERO DE SOUS DOMAINE ===
         CALL CONO3D(X,Y,Z,IPE,NUFAC,IREFAC,M)
         IF ( NUFAC .NE. -3 ) THEN
            IRET = 1
           CALL REFECO('> SOUS DOMAINE SUR LE PLAN DE COUPE UNIQUEMENT')
         ELSE
            NBFE = M(IAGEO3 + IPE- 1 )
            DO 32 I = 1 , NBFE
               NFP(I) = ABS(M(IAGEO3+IPE+I-1))
C                     = POINTEUR DE LA FACE
               NF(I) = ABS(M(IAGEO4+NFP(I)-1))
C                    = NUMERO DE LA FACE
   32       CONTINUE
C
            NSDOLD = M(IAGEO3 + IPE + NBFE)
            IF ( NSDOLD .NE. IREF ) THEN
C              === MISE A JOUR DU TABLEAU LSSD ===
               DO 33 I = 1 , NBFE
                  N = NF(I)
                  IF ( LSSD(1,N) .EQ. NSDOLD ) THEN
                     LSSD(1,N) = IREF
                  ELSE
                     LSSD(2,N) = IREF
                  ENDIF
C                  IF ( LSSD(1,N) .NE. LSSD(2,N) ) THEN
C                    === LA FACE DOIT ETRE CONSIDERE COMME FRONTIERE
C                     M(IAGEO4+NFP(I)+1) = ABS(M(IAGEO4+NFP(I)+1) )
C                                       = CODAGE DE NBRAR
C                  ELSE
C                    === LA FACE N'EST PLUS FRONTIERE
C                     M(IAGEO4+NFP(I)+1) = -ABS(M(IAGEO4+NFP(I)+1))
C                  ENDIF
   33          CONTINUE
            ENDIF
C
            M( IAGEO3 + IPE + NBFE ) = IREF
            BUFFER =  ' '
            WRITE(IMP,100) IREF
            WRITE(BUFFER,100) IREF
            CALL REFECO(BUFFER)
            IRET = 0
C
            IOPT = IOPTRA(1)
            IOPTA = ABS(IOPT)
            IF ( IOPTA.EQ.4 .OR. IOPTA.EQ.5 .OR. IOPTA.EQ.5 .OR.
     +           IOPTA.EQ.6 ) LSHRNK = .TRUE.
            CALL ELECUT(IPE,M(IAGEO3),M(IAGEO4),M(IALACU),M(IACUTA),
     +      3,COORP,NNO,M(1))
C
C
            DO 24 I = 1 , NNO
               XX(I) = COORP(1,I)
               YY(I) = COORP(2,I)
               ZZ(I) = COORP(3,I)
   24       CONTINUE
C
            IF ( LSHRNK ) GOTO 25
C
            IF ( NCOLOR .LE. 2 ) THEN
C
               IF ( IOPT .LT. 0 ) THEN
C                COULEUR DU FOND POUR LES ARETES
                 IF ( REMPLI ) THEN
                    C1 = 1
                    C2 = 0
                  ELSE
                    C1 = 0
                    C2 = 1
                  ENDIF
C
               ELSE
                 IF ( REMPLI ) THEN
                    C1 = 1
                    C2 = 1
                 ELSE
                    C1 = 0
                    C2 = 0
                 ENDIF
               ENDIF
C
            ELSE
               IF ( IOPT .LT. 0 ) THEN
                 IF ( REMPLI ) THEN
                    C1 = COULRF(IREF)
                    C2 = 0
                 ELSE
                    CALL THICK(0.3)
                    C1 = 0
                    C2 = COULRF(IREF)
                  ENDIF
               ELSE
                  IF ( REMPLI ) THEN
                    C1 = COULRF(IREF)
                    C2 = C1
                  ELSE
                    CALL THICK(0.3)
                    C1 = 0
                    C2 = COULRF(IREF)
                  ENDIF
               ENDIF
            END IF
C
            GOTO 26
C
   25       CONTINUE
C           === SHRINK
            IF (NCOLOR .LE. 2) THEN
              IF ( REMPLI ) THEN
                 C1 = 1
                 C2 = 0
              ELSE
                 C1 = 0
                 C2 = 1
              ENDIF
           ELSE
              IF ( REMPLI ) THEN
C                COULEUR FACE
                 C1 = COULRF(IREF)
C                COULEUR DE L'ARETE
                 C2 = COULRF(IREF + 5)
              ELSE
                 C1 = 0
                 C2 = COULRF(IREF)
              ENDIF
           END IF
C
   26      CONTINUE
C
            CALL POLY3F(XX,YY,ZZ,NNO,C1,C2,2)
C
         ENDIF
C
         RETURN
C ====
      ELSE
         PRINT*,'APPLICATION NON INSTALLE'
         IRET = 0
      ENDIF
C
      END
