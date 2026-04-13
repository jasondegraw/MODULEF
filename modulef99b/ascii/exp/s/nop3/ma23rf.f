      SUBROUTINE MA23RF(NOP52,NCGE3,NUCOU,DESREF,NBDES,
     +                  NDSD,NMAE,NOPMAE,NOEDEP,MXREF)
C ======================================================================
C BUT: TRANSFERT DE REFERENCES 2D --> 3D
C ======================================================================
C ENTREE :
C     NOP52 : DESCRIPTIF DE "L'ELEMENT" 2D DE DEPART
C     NCGE3 : CODE DE LA GEOMETRIE DE L'ELEMENT 3D OBTENU
C     NUCOU : NUMERO DE LA COUCHE A LAQUELLE APPARTIENT L'ELEMENT 3D
C     DESREF: DESCRIPTION DES TRANSFERTS DE REFERENCE (VOIR REFCOW)
C     NBDES : NOMBRE DE DESCRIPTIONS DIFFERENTES
C     NOEDEP: DANS LE CAS D'UN QUADRANGLE DEGENERE FAIT CORRESPONDRE
C             LE SOMMET 1 DU PENTAEDRE A CELUI SUR LE QUADRANGLE
C SORTIE :
C     NDSD  : NUMERO DU SOUS DOMAINE DU MATERIAU (PAR DEFAUT = 1 )
C     NMAE  : NOMBRE DE MOT NECESSAIRE POUR LE STOCKAGE DES REF 3D
C     NOPMAE: TABLEAU DES REFERENCES 3D (FORMAT NOP5: INING+REF)
C     MXREF : MAX DES REF
C REMARQUE : SI ON N'A PAS D'INFORMATION SUR LES REF --> REF = 0
C ======================================================================
C     ARDESHIR GOLGOLAB    INRIA JUILLET 1988
C     TECHSONIC   1994     TEL : 93 74 94 71
C ======================================================================
C
      INTEGER NOP52(*),DESREF(5,*),NOPMAE(*)
      INTEGER NREFPO(8),NREFAR(12),NREFFA(6),NREFP2(4),NREFA2(4)
      INTEGER HEARFA(4),PENRFA(3),HPARBA(3),HPFALA(3),HPARPA(3),
     +        HPPOBA(2),HPPOSU(2),HPARNO(2),ENS(4),SQPOSU(2),HPPODE(2)
      INTEGER NBFA(3),NBAR(5),NBPO(6)
      LOGICAL LINF,LSUP,LINT,ARREF,POREF
C
      DATA HEARFA/3,5,6,2/ NBFA/4,5,6/ NBAR/3,4,6,9,12/
     +     NBPO/1,2,4,4,6,8/
     +     PENRFA/3,5,2/ HPARBA/1,4,7/ HPFALA/1,2,4/ HPARPA/2,6,8/
     +     HPPOBA/1,4/ HPPOSU/3,6/ HPPODE/5,2/ HPARNO/3,9/ ENS/1,2,3,4/
     +     SQPOSU/4,3/
C
      MXREF = 0
      NCGE2 = NOP52(1)
      NMAE2 = NOP52(2)
      NDSD2 = NOP52(3)
      NNO   = NOP52(4)
      IF ( NMAE2 .NE. 0 ) THEN
         IA = 5 + NNO
         INING2 = NOP52(IA)
      ELSE
         INING2 = 0
      ENDIF
C
      IF ( INING2 .EQ.  3 ) THEN
C        === REFERENCE  POINT ===
C         IREFA2 = 0
C         IREFP2 = NNO
         ARREF = .FALSE.
         POREF = .TRUE.
         DO 2 I = 1 , NNO
            NREFP2(I) = NOP52(IA+I)
    2    CONTINUE
C
      ELSE IF ( INING2 .EQ. 2 ) THEN
C        === REFERENCE ARETE ET POINT ===
         IREFA2 = NCGE2
         IREFP2 = NNO
         ARREF = .TRUE.
         POREF = .TRUE.
C
         DO 3 I = 1 , IREFA2
            NREFA2(I) = NOP52(IA+I)
    3    CONTINUE
C
         IA = IA + IREFA2
         DO 4 I = 1 , IREFP2
            NREFP2(I) = NOP52(IA+I)
    4    CONTINUE
C
      ELSE IF ( INING2 .EQ. 0 ) THEN
C         IREFA2 = 0
C         IREFP2 = 0
         ARREF = .FALSE.
         POREF = .FALSE.
      ELSE
         CALL TILT
      ENDIF
C
      NUSEC1 = NUCOU - 1
      NUSEC2 = NUCOU
      IREFPO = 0
      IREFAR = 0
      IREFFA = 0
      NDSD = 1
      DO 21 I = 1 , 8
         NREFPO(I) = 0
   21 CONTINUE
      DO 22 I = 1 , 12
         NREFAR(I) = 0
   22 CONTINUE
      DO 23 I = 1 , 6
         NREFFA(I) = 0
   23 CONTINUE
C
C
      DO 1 I = 1 , NBDES
         IINF = DESREF(1,I)
         ISUP = DESREF(2,I)
         IF ( IINF.LE.NUSEC1 .AND. ISUP.GE.NUSEC2 .OR.
     +        NUSEC2.EQ.IINF .OR.  NUSEC1.EQ.ISUP ) THEN
C           === ELEMENT DONT LES SECTIONS SONT DANS L'INTERVALLE ===
            LINF = .TRUE.
            LSUP = .TRUE.
C
            IF ( NUSEC2 .EQ. IINF ) THEN
C              === ELEMENT FROLANT LA LIMITE INFERIEUR ===
               LINF = .FALSE.
C                   --> LA PARTIE INFERIEURE N'EST PAS CONCERNEE
            ELSE IF ( NUSEC1 .EQ. ISUP ) THEN
C              === ELEMENT FROLANT LA LIMITE SUPERIEURE ===
               LSUP = .FALSE.
C                   --> LA PARTIE SUPERIEURE N'EST PAS CONCERNEE
            ENDIF
C
            LINT = LINF .AND. LSUP
C                = .TRUE. SI ELEMENT COMPLETEMENT A L'INTERIEUR
C
            ITYPE = DESREF(3,I)
            IREF1 = DESREF(4,I)
            IREF2 = DESREF(5,I)
C
            IF ( NCGE2.EQ.4 .AND. NCGE3.EQ.7 ) THEN
C
C              =========================================================
C              === TRANSFORMATION QUADRANGLE --> HEXAEDRE ==============
C              =========================================================
               IF ( ITYPE .EQ. 1 .AND. LINT ) THEN
C                 === SOUS DOMAINE / SOUS DOMAINE ===
                  IF ( NDSD2.EQ.IREF1  ) THEN
                     NDSD = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 2 ) THEN
C                 === SOUS DOMAINE / FACE PARALLELE ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
C                    === REFERENCE FACE SUPERIEURE ===
                     IREFFA = 6
                     IF ( LSUP ) NREFFA(4) = IREF2
                     IF ( LINF ) NREFFA(1) = IREF2
                  ENDIF

C---MODIF TECHSONIC
               ELSE IF ( ITYPE .EQ. 10 ) THEN
C                 == SOUS DOMAINE / FACE PARALLELE , ARETES , POINTS ==
                  IF ( NDSD2.EQ.IREF1 ) THEN
                     IREFFA = 6
                     IREFAR = 12
                     IREFPO = 8
                     IF ( LSUP ) THEN
                        NREFFA(4) = IREF2
                        DO 200 J = 1 , 4
                           NREFPO(J+4) = IREF2
                           NREFAR(J+8) = IREF2
 200                    CONTINUE
                     END IF
                     IF ( LINF ) THEN
                        NREFFA(1) = IREF2
                        DO 204 J = 1 , 4
                           NREFPO(J) = IREF2
                           NREFAR(J) = IREF2
 204                    CONTINUE
                     END IF
                  ENDIF
               ELSE IF ( ITYPE .EQ. 11 ) THEN
C                 === SOUS DOMAINE / ARETES , POINTS ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
                     IREFAR = 12
                     IREFPO = 8
                     IF ( LSUP ) THEN
                        DO 300 J = 1 , 4
                           NREFPO(J+4) = IREF2
                           NREFAR(J+8) = IREF2
 300                    CONTINUE
                     END IF
                     IF ( LINF ) THEN
                        DO 304 J = 1 , 4
                           NREFPO(J) = IREF2
                           NREFAR(J) = IREF2
 304                    CONTINUE
                     END IF
                  ENDIF
               ELSE IF ( ITYPE .EQ. 12 ) THEN
C                 === SOUS DOMAINE / POINTS ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
                     IREFPO = 8
                     IF ( LSUP ) THEN
                        DO 400 J = 1 , 4
                           NREFPO(J+4) = IREF2
 400                    CONTINUE
                     END IF
                     IF ( LINF ) THEN
                        DO 404 J = 1 , 4
                           NREFPO(J) = IREF2
 404                    CONTINUE
                     END IF
                  ENDIF



C
               ELSE IF ( ITYPE .EQ. 3 .AND. LINT ) THEN
C                 === ARETE / FACE NORMALE ===
                  IF ( INING2 .NE. 2 ) GOTO 1
                  DO 5 J = 1 , 4
                     IF ( NREFA2(J).EQ.IREF1 ) THEN
                        IREFFA = 6
                        NREFFA(HEARFA(J))=IREF2
                     ENDIF
    5             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 4 ) THEN
C                 === ARETE / ARETE PARALLELE ===
                  IF ( INING2 .NE. 2 ) GOTO 1
                  DO 6 J = 1 , 4
                     IF ( NREFA2(J) .EQ. IREF1 ) THEN
                        IREFAR = 12
                        IF ( LSUP ) NREFAR(J+8) = IREF2
                        IF ( LINF ) NREFAR(J)   = IREF2
                     ENDIF
    6             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 5 ) THEN
C                 === ARETE / FACE NORMALE, ARETE PARALLELE ===
                  IF ( INING2 .NE. 2 ) GOTO 1
C                 === ARETES :
                  DO 7 J = 1 , 4
                     IF ( NREFA2(J) .EQ. IREF1 ) THEN
                        IREFAR = 12
                        IF ( LSUP ) NREFAR(J+8) = IREF2
                        IF ( LINF ) NREFAR(J)   = IREF2
                     ENDIF
    7             CONTINUE
C                 === FACES :
                  IF ( .NOT. LINT ) GOTO 1
                  DO 8 J = 1 , 4
                     IF ( NREFA2(J).EQ.IREF1 ) THEN
                        IREFFA = 6
                        NREFFA(HEARFA(J))=IREF2
                     ENDIF
    8             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 6 .AND. LINT ) THEN
C                 === POINT / ARETE NORMALE ====
                  IF ( INING2 .EQ. 0 ) GOTO 1
                  DO 9 J = 1 , 4
                     IF ( NREFP2(J).EQ.IREF1 ) THEN
                        IREFAR = 12
                        NREFAR(J+4)=IREF2
                     ENDIF
    9             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 7 ) THEN
C                 === POINT / POINT ===
                  IF ( INING2 .EQ. 0 ) GOTO 1
                  DO 10 J = 1 , 4
                     IF ( NREFP2(J).EQ.IREF1 ) THEN
                        IREFPO = 8
                        IF ( LSUP ) NREFPO(J+4) = IREF2
                        IF ( LINF ) NREFPO(J)   = IREF2
                     ENDIF
   10             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 8 ) THEN
C                 === POINT / ARETE NORMALE , POINT ===
                  IF ( INING2 .EQ. 0 ) GOTO 1
                  DO 11 J = 1 , 4
                     IF ( NREFP2(J).EQ.IREF1 ) THEN
                        IREFPO = 8
                        IF ( LSUP ) NREFPO(J+4) = IREF2
                        IF ( LINF ) NREFPO(J)   = IREF2
                     ENDIF
   11             CONTINUE
C
                  IF ( .NOT. LINT ) GOTO 1
                  DO 12 J = 1 , 4
                     IF ( NREFP2(J).EQ.IREF1 ) THEN
                        IREFAR = 12
                        NREFAR(J+4)=IREF2
                     ENDIF
   12             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 0 ) THEN
C                 === REFERENCE FACES ===
                  IREFFA = 6
                  IF ( LSUP ) NREFFA(4) = IREF2
                  IF ( LINF ) NREFFA(1) = IREF2
C                 === ARETE / ARETE PARALLELE ===
C                 === POINT / POINT ===
                  IREFAR = 12
                  IREFPO = 8
                  DO 32 J = 1 , 4
                     IF ( LSUP ) THEN
                        NREFAR(J+8) = IREF2
                        NREFPO(J+4) = IREF2
                     ENDIF
                     IF ( LINF ) THEN
                        NREFAR(J)   = IREF2
                        NREFPO(J)   = IREF2
                     ENDIF
   32             CONTINUE
C
               ELSE IF ( ITYPE .EQ. -1 ) THEN
C                 === TRANSMISSION GLOBALE LATERRALE ===
                  DO 51 J = 1 , 4
C                    === ARETES // :
                     IF ( ARREF .AND. NREFA2(J) .NE. 0 ) THEN
                        IREFAR = 12
                        IF ( LSUP ) NREFAR(J+8) = NREFA2(J)
                        IF ( LINF ) NREFAR(J)   = NREFA2(J)
                     ENDIF
C                    === POINT :
                     IF ( POREF .AND. NREFP2(J).NE.0 ) THEN
                        IREFPO = 8
                        IF ( LSUP ) NREFPO(J+4) = NREFP2(J)
                        IF ( LINF ) NREFPO(J)   = NREFP2(J)
                     ENDIF
   51             CONTINUE
C
                  IF ( .NOT. LINT ) GOTO 1
                  DO 50 J = 1 , 4
C                    === FACES :
                     IF ( ARREF .AND. NREFA2(J) .NE. 0  ) THEN
                        IREFFA = 6
                        NREFFA(HEARFA(J))=NREFA2(J)
                     ENDIF
C                    === ARETE VERT:
                     IF ( POREF .AND. NREFP2(J).NE. 0 ) THEN
                        IREFAR = 12
                        NREFAR(J+4)=NREFP2(J)
                     ENDIF
   50             CONTINUE
C
               ENDIF
C
C
            ELSE IF ( NCGE2.EQ.3 .AND. NCGE3.EQ.6 ) THEN
C
C              =========================================================
C              === TRANSFORMATION TRIANGLE --> PENTAEDRE  ==============
C              =========================================================
               IF ( ITYPE .EQ. 1 .AND. LINT ) THEN
C                 === SOUS DOMAINE / SOUS DOMAINE ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
                     NDSD = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 2 ) THEN
C                 === SOUS DOMAINE / FACE PARALLELE ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
C                    === REFERENCE FACE SUPERIEURE ===
                     IREFFA = 5
                     IF ( LSUP ) NREFFA(4) = IREF2
                     IF ( LINF ) NREFFA(1) = IREF2
                  ENDIF

C---MODIF TECHSONIC
               ELSE IF ( ITYPE .EQ. 10 ) THEN
C                 == SOUS DOMAINE / FACE PARALLELE , ARETES , POINTS ==
                  IF ( NDSD2.EQ.IREF1 ) THEN
                     IREFFA = 5
                     IREFAR = 9 
                     IREFPO = 6
                     IF ( LSUP ) THEN
                        NREFFA(4) = IREF2
                        DO 208 J = 1 , 3
                           NREFPO(J+3) = IREF2
                           NREFAR(J+6) = IREF2
 208                    CONTINUE
                     END IF
                     IF ( LINF ) THEN
                        NREFFA(1) = IREF2
                        DO 212 J = 1 , 3
                           NREFPO(J) = IREF2
                           NREFAR(J) = IREF2
 212                    CONTINUE
                     END IF
                  ENDIF
               ELSE IF ( ITYPE .EQ. 11 ) THEN
C                 === SOUS DOMAINE / ARETES , POINTS ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
                     IREFAR = 9 
                     IREFPO = 6
                     IF ( LSUP ) THEN
                        DO 308 J = 1 , 3
                           NREFPO(J+3) = IREF2
                           NREFAR(J+6) = IREF2
 308                    CONTINUE
                     END IF
                     IF ( LINF ) THEN
                        DO 312 J = 1 , 3
                           NREFPO(J) = IREF2
                           NREFAR(J) = IREF2
 312                    CONTINUE
                     END IF
                  ENDIF
               ELSE IF ( ITYPE .EQ. 12 ) THEN
C                 === SOUS DOMAINE / POINTS ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
                     IREFPO = 6
                     IF ( LSUP ) THEN
                        DO 408 J = 1 , 3
                           NREFPO(J+3) = IREF2
 408                    CONTINUE
                     END IF
                     IF ( LINF ) THEN
                        DO 412 J = 1 , 3
                           NREFPO(J) = IREF2
 412                    CONTINUE
                     END IF
                  ENDIF



C
               ELSE IF ( ITYPE .EQ. 3 .AND. LINT ) THEN
C                 === ARETE / FACE NORMALE ===
                  IF ( INING2 .NE. 2 ) GOTO 1
                  DO 13 J = 1 , 3
                     IF ( NREFA2(J).EQ.IREF1 ) THEN
                        IREFFA = 5
                        NREFFA(PENRFA(J))=IREF2
                     ENDIF
   13             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 4 ) THEN
C                 === ARETE / ARETE PARALLELE ===
                  IF ( INING2 .NE. 2 ) GOTO 1
                  DO 14 J = 1 , 3
                     IF ( NREFA2(J) .EQ. IREF1 ) THEN
                        IREFAR = 9
                        IF ( LSUP ) NREFAR(J+6) = IREF2
                        IF ( LINF ) NREFAR(J)   = IREF2
                     ENDIF
   14             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 5 ) THEN
C                 === ARETE / FACE NORMALE, ARETE PARALLELE ===
                  IF ( INING2 .NE. 2 ) GOTO 1
C                 === ARETES :
                  DO 15 J = 1 , 3
                     IF ( NREFA2(J) .EQ. IREF1 ) THEN
                        IREFAR = 9
                        IF ( LSUP ) NREFAR(J+6) = IREF2
                        IF ( LINF ) NREFAR(J)   = IREF2
                     ENDIF
   15             CONTINUE
C                 === FACES :
                  IF ( .NOT. LINT ) GOTO 1
                  DO 16 J = 1 , 3
                     IF ( NREFA2(J).EQ.IREF1 ) THEN
                        IREFFA = 5
                        NREFFA(PENRFA(J))=IREF2
                     ENDIF
   16             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 6 .AND. LINT ) THEN
C                 === POINT / ARETE NORMALE ====
                  IF ( INING2 .EQ. 0 ) GOTO 1
                  DO 17 J = 1 , 3
                     IF ( NREFP2(J).EQ.IREF1 ) THEN
                        IREFAR = 9
                        NREFAR(J+3)=IREF2
                     ENDIF
   17             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 7 ) THEN
C                 === POINT / POINT ===
                  IF ( INING2 .EQ. 0 ) GOTO 1
                  DO 18 J = 1 , 3
                     IF ( NREFP2(J).EQ.IREF1 ) THEN
                        IREFPO = 6
                        IF ( LSUP ) NREFPO(J+3) = IREF2
                        IF ( LINF ) NREFPO(J)   = IREF2
                     ENDIF
   18             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 8 ) THEN
C                 === POINT / ARETE NORMALE , POINT ===
                  IF ( INING2 .EQ. 0 ) GOTO 1
                  DO 19 J = 1 , 3
                     IF ( NREFP2(J).EQ.IREF1 ) THEN
                        IREFPO = 6
                        IF ( LSUP ) NREFPO(J+3) = IREF2
                        IF ( LINF ) NREFPO(J)   = IREF2
                     ENDIF
   19             CONTINUE
C
                  IF ( .NOT. LINT ) GOTO 1
                  DO 20 J = 1 , 3
                     IF ( NREFP2(J).EQ.IREF1 ) THEN
                        IREFAR = 9
                        NREFAR(J+3)=IREF2
                     ENDIF
   20             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 0 ) THEN
C                 === REFERENCE FACE SUPERIEURE ===
                  IREFFA = 5
                  IF ( LSUP ) NREFFA(4) = IREF2
                  IF ( LINF ) NREFFA(1) = IREF2
C                 === ARETE / ARETE PARALLELE ===
C                 === POINT / POINT ===
                  IREFPO = 6
                  IREFAR = 9
                  DO 33 J = 1 , 3
                     IF ( LSUP )  THEN
                        NREFAR(J+6) = IREF2
                        NREFPO(J+3) = IREF2
                     ENDIF
                     IF ( LINF ) THEN
                        NREFAR(J)   = IREF2
                        NREFPO(J)   = IREF2
                     ENDIF
   33             CONTINUE
C
               ELSE IF ( ITYPE .EQ. -1 ) THEN
C                 === GLOBALE VERTICAL ===
C                 === ARETE / FACE NORMALE, ARETE PARALLELE ===
C                 === ARETES :
                  DO 53 J = 1 , 3
                     IF ( ARREF .AND. NREFA2(J) .NE. 0 ) THEN
                        IREFAR = 9
                        IF ( LSUP ) NREFAR(J+6) = NREFA2(J)
                        IF ( LINF ) NREFAR(J)   = NREFA2(J)
                     ENDIF
                     IF ( POREF .AND. NREFP2(J) .NE. 0 ) THEN
                        IREFPO = 6
                        IF ( LSUP ) NREFPO(J+3) = NREFP2(J)
                        IF ( LINF ) NREFPO(J)   = NREFP2(J)
                     ENDIF
   53             CONTINUE
C
                  IF ( .NOT. LINT ) GOTO 1
                  DO 52 J = 1 , 3
C                    === FACES :
                     IF ( ARREF .AND. NREFA2(J).NE. 0 ) THEN
                        IREFFA = 5
                        NREFFA(PENRFA(J))=NREFA2(J)
                     ENDIF
C                    === ARETE :
                     IF ( POREF .AND. NREFP2(J).NE. 0 ) THEN
                        IREFAR = 9
                        NREFAR(J+3)=NREFP2(J)
                     ENDIF
   52             CONTINUE
               ENDIF
C
C
            ELSE IF ( NCGE2.EQ.4 .AND. NCGE3.EQ.6 ) THEN
C
C              =========================================================
C              === TRANSFORMATION QUADRANGLE --> PENTAEDRE =============
C              =========================================================
               IF ( ITYPE .EQ. 1 .AND. LINT ) THEN
C                 === SOUS DOMAINE / SOUS DOMAINE ===
                  IF ( NDSD2.EQ.IREF1 .AND.
     +                 DESREF(1,I) .LE. NUCOU    ) THEN
                     NDSD = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 2 ) THEN
C                 === SOUS DOMAINE / FACE PARALLELE ===
                  IF ( NDSD2.EQ.IREF1  ) THEN
C                    === REFERENCE FACE SUPERIEURE ===
                     IREFFA = 5
                     IF ( LSUP ) NREFFA(5) = IREF2
                     IF ( LINF ) NREFFA(3) = IREF2
                  ENDIF

C---MODIF TECHSONIC
               ELSE IF ( ITYPE .EQ. 10 ) THEN
C                 == SOUS DOMAINE / FACE PARALLELE , ARETES , POINTS ==
                  IF ( NDSD2.EQ.IREF1 ) THEN
                     IREFFA = 5
                     IREFAR = 9 
                     IREFPO = 6
                     IF ( LSUP ) THEN
                        NREFFA(5) = IREF2
                        DO 250 J = 1 , 3
 250                       NREFAR(HPARPA(J)) = IREF2 
                        DO 258 J = 1 , 2
 258                       NREFPO(HPPOSU(J)) = IREF2
                     END IF
                     IF ( LINF ) THEN
                        NREFFA(3) = IREF2
                        DO 254 J = 1 , 3
 254                       NREFAR(HPARBA(J)) = IREF2
                        DO 262 J = 1 , 2
 262                       NREFPO(HPPOBA(J)) = IREF2
                     END IF
                     NREFAR(5) = IREF2
                     DO 266 J = 1 , 2
 266                    NREFPO(HPPODE(J)) = IREF2
                  ENDIF
               ELSE IF ( ITYPE .EQ. 11 ) THEN
C                 === SOUS DOMAINE / ARETES , POINTS ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
                     IREFAR = 9 
                     IREFPO = 6
                     IF ( LSUP ) THEN
                        DO 350 J = 1 , 3
 350                       NREFAR(HPARPA(J)) = IREF2 
                        DO 358 J = 1 , 2
 358                       NREFPO(HPPOSU(J)) = IREF2
                     END IF
                     IF ( LINF ) THEN
                        DO 354 J = 1 , 3
 354                       NREFAR(HPARBA(J)) = IREF2
                        DO 362 J = 1 , 2
 362                       NREFPO(HPPOBA(J)) = IREF2
                     END IF
                     NREFAR(5) = IREF2
                     DO 366 J = 1 , 2
 366                    NREFPO(HPPODE(J)) = IREF2
                  ENDIF
               ELSE IF ( ITYPE .EQ. 12 ) THEN
C                 === SOUS DOMAINE / POINTS ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
                     IREFPO = 6
                     IF ( LSUP ) THEN
                        DO 458 J = 1 , 2
 458                       NREFPO(HPPOSU(J)) = IREF2
                     END IF
                     IF ( LINF ) THEN
                        DO 462 J = 1 , 2
 462                       NREFPO(HPPOBA(J)) = IREF2
                     END IF
                     DO 466 J = 1 , 2
 466                    NREFPO(HPPODE(J)) = IREF2
                  ENDIF



C
               ELSE IF ( ITYPE .EQ. 3 .AND. LINT ) THEN
C                 === ARETE / FACE NORMALE ===
                  IF ( INING2 .NE. 2 ) GOTO 1
                  DO 24 J = 1 , 3
                     IF (NREFA2(ICYCLE(ENS,4,NOEDEP,J-1)).EQ.IREF1) THEN
                        IREFFA = 5
                        NREFFA(HPFALA(J))=IREF2
                     ENDIF
   24             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 4 ) THEN
C                 === ARETE / ARETE PARALLELE ===
                  IF ( INING2 .NE. 2 ) GOTO 1
                  DO 25 J = 1 , 3
                     IF (NREFA2(ICYCLE(ENS,4,NOEDEP,J-1)).EQ.IREF1) THEN
                        IREFAR = 9
                        IF ( LSUP ) NREFAR(HPARPA(J)) = IREF2
                        IF ( LINF ) NREFAR(HPARBA(J))   = IREF2
                     ENDIF
   25             CONTINUE
                  IF (NREFA2(ICYCLE(ENS,4,NOEDEP,3)).EQ.IREF1) THEN
C                    === ARETE DEGENEREE :
                     IREFAR = 9
                     NREFAR(5)   = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 5 ) THEN
C                 === ARETE / FACE NORMALE, ARETE PARALLELE ===
                  IF ( INING2 .NE. 2 ) GOTO 1
C                 === ARETES :
                  DO 26 J = 1 , 3
                     IF (NREFA2(ICYCLE(ENS,4,NOEDEP,J-1)).EQ.IREF1) THEN
                        IREFAR = 9
                        IF ( LSUP ) NREFAR(HPARPA(J)) = IREF2
                        IF ( LINF ) NREFAR(HPARBA(J)) = IREF2
                     ENDIF
   26             CONTINUE
                  IF (NREFA2(ICYCLE(ENS,4,NOEDEP,3)).EQ.IREF1) THEN
C                    === ARETE DEGENEREE :
                     IREFAR = 9
                     NREFAR(5)   = IREF2
                  ENDIF
C                 === FACES :
                  IF ( .NOT. LINT ) GOTO 1
                  DO 27 J = 1 , 3
                     IF (NREFA2(ICYCLE(ENS,4,NOEDEP,J-1)).EQ.IREF1) THEN
                        IREFFA = 5
                        NREFFA(HPFALA(J))=IREF2
                     ENDIF
   27             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 6 .AND. LINT ) THEN
C                 === POINT / ARETE NORMALE ====
                  IF ( INING2 .EQ. 0 ) GOTO 1
                  DO 28 J = 1 , 2
                     IF (NREFP2(ICYCLE(ENS,4,NOEDEP,J)).EQ.IREF1) THEN
                        IREFAR = 9
                        NREFAR(HPARNO(J))=IREF2
                     ENDIF
   28             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 7 ) THEN
C                 === POINT / POINT ===
                  IF ( INING2 .EQ. 0 ) GOTO 1
                  DO 29 J = 1 , 2
                     IF (NREFP2(ICYCLE(ENS,4,NOEDEP,J)).EQ.IREF1) THEN
C                       === POINT NON DEGENERE ===
                        IREFPO = 6
                        IF ( LSUP ) NREFPO(HPPOSU(J)) = IREF2
                        IF ( LINF ) NREFPO(HPPOBA(J)) = IREF2
                     ENDIF
                     IF (NREFP2(ICYCLE(ENS,4,NOEDEP,J+2)).EQ.IREF1) THEN
C                       === POINT DEGENERE ===
                        IREFPO = 6
                        NREFPO(HPPODE(J)) = IREF2
                     ENDIF
   29             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 8 ) THEN
C                 === POINT / ARETE NORMALE , POINT ===
                  IF ( INING2 .EQ. 0 ) GOTO 1
                  DO 30 J = 1 , 2
                     IF (NREFP2(ICYCLE(ENS,4,NOEDEP,J)).EQ.IREF1) THEN
C                       === POINTS NON DEGENERES ===
                        IREFPO = 6
                        IF ( LSUP ) NREFPO(HPPOSU(J)) = IREF2
                        IF ( LINF ) NREFPO(HPPOBA(J)) = IREF2
                     ENDIF
                     IF (NREFP2(ICYCLE(ENS,4,NOEDEP,J+2)).EQ.IREF1) THEN
C                       === POINTS DEGENERES ===
                        IREFPO = 6
                        NREFPO(HPPODE(J)) = IREF2
                     ENDIF
   30             CONTINUE
C
                  IF ( .NOT. LINT ) GOTO 1
                  DO 31 J = 1 , 2
                     IF (NREFP2(ICYCLE(ENS,4,NOEDEP,J)).EQ.IREF1) THEN
                        IREFAR = 9
                        NREFAR(HPARNO(J))=IREF2
                     ENDIF
   31             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 0 ) THEN
C                 === REFERENCE FACE SUPERIEURE ===
                  IREFFA = 5
                  IF ( LSUP ) NREFFA(5) = IREF2
                  IF ( LINF ) NREFFA(3) = IREF2
C                 === ARETE / ARETE PARALLELE ===
C                 === POINT / POINT ===
                  IREFAR = 9
                  IREFPO = 6
                  IF ( LSUP ) THEN
                     DO 34 J = 1 , 3
                        NREFAR(HPARPA(J)) = IREF2
   34                CONTINUE
                     DO 37 J = 1 , 2
                        NREFPO(HPPOSU(J)) = IREF2
   37                CONTINUE
                  ENDIF
                  IF ( LINF ) THEN
                     DO 35 J = 1 , 3
                        NREFAR(HPARBA(J))   = IREF2
   35                CONTINUE
                     DO 36 J = 1 , 2
                        NREFPO(HPPOBA(J)) = IREF2
   36                CONTINUE
                  ENDIF
               ELSE IF ( ITYPE .EQ. -1  ) THEN
C                 === TRANSMISSION GLOBALE LATERALE :
C                 === ARETES //:
                  DO 56 J = 1 , 3
                     IF ( ARREF .AND.
     +                   NREFA2(ICYCLE(ENS,4,NOEDEP,J-1)).NE.0) THEN
                        IREFAR = 9
                        IR = NREFA2(ICYCLE(ENS,4,NOEDEP,J-1))
                        IF ( LSUP ) NREFAR(HPARPA(J)) = IR
                        IF ( LINF ) NREFAR(HPARBA(J)) = IR
                     ENDIF
   56             CONTINUE
                  IF ( ARREF .AND.
     +                 NREFA2(ICYCLE(ENS,4,NOEDEP,3)) .NE. 0 ) THEN
C                    === ARETE DEGENEREE :
                     IREFAR = 9
                     NREFAR(5)   = NREFA2(ICYCLE(ENS,4,NOEDEP,3))
                  ENDIF
C                 === POINTS :
                  DO 57 J = 1 , 2
                     IF ( POREF .AND.
     +                    NREFP2(ICYCLE(ENS,4,NOEDEP,J)) .NE. 0 ) THEN
C                       === POINTS NON DEGENERES :
                        IREFPO = 6
                        IR = NREFP2(ICYCLE(ENS,4,NOEDEP,J))
                        IF ( LSUP ) NREFPO(HPPOSU(J)) = IR
                        IF ( LINF ) NREFPO(HPPOBA(J)) = IR
                     ENDIF
                     IF (POREF .AND.
     +                   NREFP2(ICYCLE(ENS,4,NOEDEP,J+2)) .NE. 0) THEN
C                       === POINTS DEGENERES ===
                        IREFPO = 6
                        NREFPO(HPPODE(J)) =
     +                                 NREFP2(ICYCLE(ENS,4,NOEDEP,J+2))
                     ENDIF
   57             CONTINUE
C
                  IF ( .NOT. LINT ) GOTO 1
C                 === FACES :
                  DO 54 J = 1 , 3
                     IF ( ARREF .AND.
     +                    NREFA2(ICYCLE(ENS,4,NOEDEP,J-1)) .NE. 0) THEN
                        IREFFA = 5
                        NREFFA(HPFALA(J))=
     +                             NREFA2(ICYCLE(ENS,4,NOEDEP,J-1))
                     ENDIF
   54             CONTINUE
C                 === ARETE VERTICALE:
                  DO 55 J = 1 , 2
                     IF ( POREF .AND.
     +                    NREFP2(ICYCLE(ENS,4,NOEDEP,J)).NE.0) THEN
                        IREFAR = 9
                        NREFAR(HPARNO(J))=NREFP2(ICYCLE(ENS,4,NOEDEP,J))
                     ENDIF
   55             CONTINUE
C
               ENDIF
C
C
            ELSE IF ( NCGE2.EQ.2 .AND. NCGE3.EQ.4 ) THEN
C
C              =========================================================
C              === TRANSFORMATION SEGMENT --> QUADRANGLE   =============
C              =========================================================
               IF ( ITYPE .EQ. 1 .AND. LINT ) THEN
C                 === SOUS DOMAINE / SOUS DOMAINE ===
                  IF ( NDSD2.EQ.IREF1  ) THEN
                     NDSD = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 2 ) THEN
C                 === SOUS DOMAINE / ARETE HORIZONTALE ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
C                    === REFERENCE ARETE SUPERIEURE ===
                     IREFAR = 4
                     IF ( LSUP ) NREFAR(3) = IREF2
                     IF ( LINF ) NREFAR(1) = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 3 .AND. LINT ) THEN
C                 === ARETE / FACE NORMALE: NDSD2 =  REFERENCE! ===
                  IF ( NDSD2.EQ.IREF1  ) THEN
                     NDSD = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 4 ) THEN
C                 === ARETE / ARETE PARALLELE: NDSD2 = REFERENCE ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
C                    === REFERENCE ARETE SUPERIEURE ===
                     IREFAR = 4
                     IF ( LSUP ) NREFAR(3) = IREF2
                     IF ( LINF ) NREFAR(1) = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 5 ) THEN
C                 === ARETE / FACE NORMALE, ARETE PARALLELE ===
C                 === ARETE / FACE NORMALE: NDSD2 =  REFERENCE! ===
                  IF ( NDSD2.EQ.IREF1 .AND. LINT ) THEN
                     NDSD = IREF2
                  ENDIF
C
C                 === ARETE / ARETE PARALLELE: NDSD2 = REFERENCE ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
C                    === REFERENCE ARETE SUPERIEURE ===
                     IREFAR = 4
                     IF ( LSUP ) NREFFA(3) = IREF2
                     IF ( LINF ) NREFFA(1) = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 6 .AND. LINT ) THEN
C                 === POINT / ARETE VERTICALE ====
                  IF ( INING2 .EQ. 0 ) GOTO 1
                  DO 40 J = 1 , 2
                     IF ( NREFP2(J) .EQ. IREF1 ) THEN
                        IREFAR = 4
                        NREFAR(J*2)=IREF2
                     ENDIF
   40             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 7 ) THEN
C                 === POINT / POINT ===
                  IF ( INING2 .EQ. 0 ) GOTO 1
                  DO 41 J = 1 , 2
                     IF ( NREFP2(J) .EQ. IREF1 ) THEN
                        IREFPO = 4
                        IF ( LSUP ) NREFPO(SQPOSU(J)) = IREF2
                        IF ( LINF ) NREFPO(J)         = IREF2
                     ENDIF
   41             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 8 ) THEN
C                 === POINT / ARETE NORMALE , POINT ===
                  IF ( INING2 .EQ. 0 ) GOTO 1
                  DO 42 J = 1 , 4
                     IF ( NREFP2(J) .EQ. IREF1 ) THEN
                        IREFPO = 4
                        IF ( LSUP ) NREFPO(SQPOSU(J)) = IREF2
                        IF ( LINF ) NREFPO(J)         = IREF2
                     ENDIF
   42             CONTINUE
C
                  IF ( .NOT. LINT ) GOTO 1
                  DO 43 J = 1 , 2
                     IF ( NREFP2(J) .EQ. IREF1 ) THEN
                        IREFAR = 4
                        IF ( J .EQ. 1 )THEN
                           INDEX = 4
                        ELSE
                           INDEX = 2
                        ENDIF
                        NREFAR(INDEX)=IREF2
                     ENDIF
   43             CONTINUE
C
               ELSE IF ( ITYPE .EQ. 0 ) THEN
C                 === REFERENCE FACE SUPERIEURE ===
                  IREFAR = 4
                  IF ( LSUP ) NREFAR(3) = IREF2
                  IF ( LINF ) NREFAR(1) = IREF2
C                 === ARETE / ARETE PARALLELE ===
C                 === POINT / POINT ===
                  IREFPO = 4
                  DO 44 J = 1 , 2
                     IF ( LSUP ) THEN
                        NREFPO(SQPOSU(J)) = IREF2
                     ENDIF
                     IF ( LINF ) THEN
                        NREFPO(J) = IREF2
                     ENDIF
   44             CONTINUE
               ENDIF
C
            ELSE IF ( ITYPE .EQ. -1 ) THEN
C                 === TRANMISSION GLOBALE LATERRALE :
C                 === ARETE / FACE NORMALE: NDSD2 =  REFERENCE! ===
                  NDSD = NDSD2
C                 === ARETE / ARETE PARALLELE: NDSD2 = REFERENCE ===
C                 === REFERENCE ARETE SUPERIEURE ===
                  IREFAR = 4
                  IF ( LSUP ) NREFFA(3) = NDSD2
                  IF ( LINF ) NREFFA(1) = NDSD2
C
C                 === POINT / ARETE NORMALE , POINT ===
                  IF ( POREF ) THEN
                     DO 58 J = 1 , 4
                        IF ( NREFP2(J) .NE. 0 ) THEN
                           IREFPO = 4
                           IF ( LSUP ) NREFPO(SQPOSU(J)) = NREFP2(J)
                           IF ( LINF ) NREFPO(J)         = NREFP2(J)
                        ENDIF
   58                CONTINUE
                  ENDIF
C
                  IF ( .NOT. LINT ) GOTO 1
                  IF ( POREF ) THEN
                     DO 59 J = 1 , 2
                        IF ( NREFP2(J) .NE. 0 ) THEN
                           IREFAR = 4
                           NREFAR(J*2)=NREFP2(J)
                        ENDIF
   59                CONTINUE
                  ENDIF
C
               ENDIF
C
            ELSE IF ( NCGE2.EQ.2 .AND. NCGE3.EQ.3 ) THEN
C
C              =========================================================
C              === TRANSFORMATION SEGMENT --> TRIANGLE     =============
C              =========================================================
               IF ( ITYPE .EQ. 1 .AND. LINT ) THEN
C                 === SOUS DOMAINE / SOUS DOMAINE ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
                     NDSD = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 2 ) THEN
C                 === SOUS DOMAINE / ARETE HORIZONTALE ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
C                    === REFERENCE ARETE SUPERIEURE ===
                     IREFAR = 3
                     IF ( LSUP ) NREFAR(NOEDEP+1) = IREF2
                     IF ( LINF ) NREFAR(1) = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 3 .AND. LINT ) THEN
C                 === ARETE / FACE NORMALE: NDSD2 =  REFERENCE! ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
                     NDSD = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 4 ) THEN
C                 === ARETE / ARETE PARALLELE: NDSD2 = REFERENCE ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
C                    === REFERENCE ARETE SUPERIEURE ===
                     IREFAR = 3
                     IF ( LSUP ) NREFAR(NOEDEP+1) = IREF2
                     IF ( LINF ) NREFAR(1) = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 5 ) THEN
C                 === ARETE / FACE NORMALE, ARETE PARALLELE ===
C                 === ARETE / FACE NORMALE: NDSD2 =  REFERENCE! ===
                  IF ( NDSD2.EQ.IREF1 .AND. LINT ) THEN
                     NDSD = IREF2
                  ENDIF
C
C                 === ARETE / ARETE PARALLELE: NDSD2 = REFERENCE ===
                  IF ( NDSD2.EQ.IREF1 ) THEN
C                    === REFERENCE ARETE SUPERIEURE ===
                     IREFAR = 3
                     IF ( LSUP ) NREFFA(NOEDEP+1) = IREF2
                     IF ( LINF ) NREFFA(1) = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 6 .AND. LINT ) THEN
C                 === POINT / ARETE VERTICALE ====
                  IF ( NREFP2(NOEDEP) .EQ. IREF1 ) THEN
                     IREFAR = 3
                     IF ( NOEDEP .EQ. 1 ) THEN
                        NREFAR(3) = IREF2
                     ELSE
                        NREFAR(2) = IREF2
                     ENDIF
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 7 ) THEN
C                 === POINT / POINT ===
                  IF ( NREFP2(NOEDEP) .EQ. IREF1 ) THEN
                     IREFPO = 3
                     IF ( LSUP ) NREFPO(3)      = IREF2
                     IF ( LINF ) NREFPO(NOEDEP) = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 8 ) THEN
C                 === POINT / ARETE NORMALE , POINT ===
C                 === POINT / ARETE VERTICALE ====
                  IF ( NREFP2(NOEDEP) .EQ. IREF1 .AND. LINT ) THEN
                     IREFAR = 3
                     IF ( NOEDEP .EQ. 1 ) THEN
                        NREFAR(3) = IREF2
                     ELSE
                        NREFAR(2) = IREF2
                     ENDIF
                  ENDIF
C
C                 === POINT / POINT ===
                  IF ( NREFP2(NOEDEP) .EQ. IREF1 ) THEN
                     IREFPO = 3
                     IF ( LSUP ) NREFPO(3)      = IREF2
                     IF ( LINF ) NREFPO(NOEDEP) = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. 0 ) THEN
C                 === REFERENCE FACE SUPERIEURE ===
                  IREFAR = 3
                  IF ( LSUP ) NREFAR(NOEDEP+1) = IREF2
                  IF ( LINF ) NREFAR(1)        = IREF2
C                 === ARETE / ARETE PARALLELE ===
C                 === POINT / POINT ===
                  IREFPO = 3
                  IF ( LSUP ) THEN
                     NREFPO(3) = IREF2
                  ENDIF
                  IF ( LINF ) THEN
                     NREFPO(1) = IREF2
                     NREFPO(2) = IREF2
                  ENDIF
C
               ELSE IF ( ITYPE .EQ. -1 ) THEN
C                 === TRANSMISSION GLOBALE LATERALE:
C                 === ARETE / FACE NORMALE: NDSD2 =  REFERENCE! ===
                  NDSD = NDSD2
C
C                 === ARETE / ARETE PARALLELE: NDSD2 = REFERENCE ===
C                    === REFERENCE ARETE SUPERIEURE ===
                  IREFAR = 3
                  IF ( LSUP ) NREFFA(NOEDEP+1) = NDSD2
                  IF ( LINF ) NREFFA(1) = NDSD2
C                 === POINT / ARETE NORMALE , POINT ===
C                 === POINT / ARETE VERTICALE ====
                  IF ( POREF .AND. NREFP2(NOEDEP).NE.0 .AND. LINT ) THEN
                     IREFAR = 3
                     IF ( NOEDEP .EQ. 1 ) THEN
                        NREFAR(3) = NREFP2(NOEDEP)
                     ELSE
                        NREFAR(2) = NREFP2(NOEDEP)
                     ENDIF
                  ENDIF
C
C                 === POINT / POINT ===
                  IF ( POREF .AND. NREFP2(NOEDEP) .NE. 0 ) THEN
                     IREFPO = 3
                     IF ( LSUP ) NREFPO(3)      = NREFP2(NOEDEP)
                     IF ( LINF ) NREFPO(NOEDEP) = NREFP2(NOEDEP)
                  ENDIF
C
            ELSE
               CALL TILT
C
            ENDIF
C
         ENDIF
    1 CONTINUE
C
C === CONSTRUCTION DU TABLEAU DES REFERENCES POUR L'ELEMENT ===
      IF ( IREFFA .NE. 0 ) THEN
         INING = 1
         IREFAR = NBAR(NCGE3 - 2)
         IREFPO = NBPO(NCGE3 - 1)
      ELSE IF ( IREFAR .NE. 0 ) THEN
         INING = 2
         IREFPO = NBPO(NCGE3 - 1)
      ELSE IF ( IREFPO .NE. 0 ) THEN
         INING = 3
      ELSE
         NMAE = 0
         RETURN
      ENDIF
C
      NOPMAE(1) = INING
      NMAE = 1
C
      DO 104 I = 1 , IREFFA
         NMAE = NMAE + 1
         NOPMAE(NMAE) = NREFFA(I)
         MXREF = MAX(MXREF,NREFFA(I))
  104 CONTINUE
C
      DO 102 I = 1 , IREFAR
         NMAE = NMAE + 1
         NOPMAE(NMAE) = NREFAR(I)
         MXREF = MAX(MXREF,NREFAR(I))
  102 CONTINUE
C
      DO 100 I = 1 , IREFPO
         NMAE = NMAE + 1
         NOPMAE(NMAE) = NREFPO(I)
         MXREF = MAX(MXREF,NREFPO(I))
  100 CONTINUE
C
      END
