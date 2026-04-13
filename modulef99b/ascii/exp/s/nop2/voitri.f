      SUBROUTINE VOITRI(NBTET,NDET,NBDEP,NEDEPA,SIMP,VOIS,
     +                  BASE,NPMAX1,FACE,PILE,MARK,IPIN,NBFAC,FACOUT)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : VERIFIER LES VOISINAGES INTERNES (CONNEXITE DE NDET)
C     ---   OUT : NDET ET NBTET  MIS A JOUR
C                 NBFAC ET FACOUT LES FACES EXTERNES (NOMBRE ET SOMMETS)
C           IN  : LES NBDEP ELEMENTS DE DEPART, I.E. TABLEAU NEDEPA(*)
C                 BASE : BASE DE MARQUAGE
C                 FACE(*), PILE(*) : PILES
C                 MARK(*) :  MARQUAGE DES ELEMENTS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL G INRIA 1994  (REMARQUE : DE VOITET)
C     ................................................................. 
      INTEGER NBTET,NBDEP,IPIN,NBFAC,NPMAX1
      INTEGER VOIS(3,*),NDET(*),NEDEPA(*),SIMP(3,*) 
      INTEGER MARK(*),FACE(*),PILE(*)
      INTEGER BASE,T
      INTEGER FACOUT(4,*) 
      INTEGER JJ,IELD,IELV,INDICE,INDBAS,I,J,K,
     +        IND,KKK,LONG,JELV,ICOMP
      INTEGER NFACE(2,3)
      DATA NFACE /3,2, 1,3, 2,1/
C
C     ----------------------------------------------------
C     ------   MARQUAGE COMPOSANTE NUMERO INDICE    ------
C     ----------------------------------------------------
      T = NDET(1)  
      INDICE = 1 
   10 CONTINUE 
C        ------   BOUCLE SUR LA COMPOSANTE INDICE   ------
         INDBAS   = NPMAX1*INDICE + BASE  
         I       = 1 
         MARK(T) = INDBAS
         PILE(I) = T
         FACE(I) = 3 
    4    CONTINUE
         IF ( I .GT. 0 ) THEN  
            IF ( FACE(I) .GT. 0 ) THEN 
               IELV = VOIS(FACE(I),PILE(I)) 
               FACE(I) = FACE(I) - 1 
               IF ( IELV .GT. 0 ) THEN 
                  IF ( MARK(IELV) .EQ. BASE ) THEN
                     MARK(IELV) = INDBAS  
                     I       = I + 1
                     PILE(I) = IELV
                     FACE(I) = 3
                  END IF
               END IF
            ELSE 
               I = I - 1 
            END IF 
         GO TO 4
      END IF 
C     ---   BILAN : 
      DO 5 I=1,NBTET
         T = NDET(I)
         IF ( MARK(T) .EQ. BASE ) THEN 
C     --- L'ELEMENT T N'EST PAS DANS LA COMPOSANTE INDICE
            INDICE = INDICE + 1 
            GO TO 10
         END IF
    5 CONTINUE 
C     ---  TOUS LES ELEMENTS SONT MARQUES :
      IF ( INDICE .EQ. 1 ) THEN  
C        ---   UNE SEULE COMPOSANTE :
         NBFAC = 0
         DO KKK=1,NBTET
             IELV = NDET(KKK) 
             DO JJ=1,3
                JELV = VOIS(JJ,IELV) 
                IF ( JELV .LE. 0 ) THEN
                   NBFAC = NBFAC + 1 
                   FACOUT(1,NBFAC) = SIMP(NFACE(1,JJ),IELV)
                   FACOUT(2,NBFAC) = SIMP(NFACE(2,JJ),IELV)
                   FACOUT(3,NBFAC) = JJ
                   FACOUT(4,NBFAC) = IELV
                ELSE IF ( MARK(JELV) .NE. INDBAS ) THEN
                   NBFAC = NBFAC + 1 
                   FACOUT(1,NBFAC) = SIMP(NFACE(1,JJ),IELV)
                   FACOUT(2,NBFAC) = SIMP(NFACE(2,JJ),IELV)
                   FACOUT(3,NBFAC) = JJ
                   FACOUT(4,NBFAC) = IELV
                END IF
             ENDDO
         ENDDO
         RETURN  
      END IF
C     --- RETENIR LA BONNE COMPOSANTE : 
      ICOMP = 0
      DO 9 I=1,NBTET
         T = NDET(I) 
         DO 8 K=1,NBDEP 
            IELD = NEDEPA(K)
            IF ( T .EQ. IELD ) THEN  
               IF ( ICOMP .EQ. 0 ) THEN
                  ICOMP = MARK(T) 
               ELSE 
                  IF ( ICOMP .NE. MARK(T) ) THEN 
                     PRINT *,' %% VOITRI : DEPART NON CONNEXE'
               PRINT *,' DEPART ',(NEDEPA(J),J=1,NBDEP),' POINT ',IPIN
               PRINT *,' AVANT ',(NDET(J),J=1,NBTET)
               PRINT *,' COMPO ',(MARK(NDET(J)),J=1,NBTET) 
               PRINT *,ICOMP  
               NBFAC = 0
               RETURN
CCCC                     CALL TILT
                  END IF
               END IF
            END IF 
    8    CONTINUE
    9 CONTINUE 
      IF ( ICOMP .EQ. 0 ) THEN
         PRINT *,' %% VOITRI : DEPART NON CONTENU '
         PRINT *,' DEPART ',(NEDEPA(J),J=1,NBDEP),' POINT ',IPIN
         PRINT *,' AVANT ',(NDET(J),J=1,NBTET)
         PRINT *,' COMPO ',(MARK(NDET(J)),J=1,NBTET) 
         PRINT *,ICOMP
         NBFAC = 0
         RETURN
      END IF
CCC      PRINT *,' AVANT ',(NDET(J),J=1,NBTET)
      IND    = 1 
      LONG   = 0 
   11 CONTINUE 
        IF ( MARK(NDET(IND)) .EQ. ICOMP ) THEN
           LONG = LONG + 1
           NDET(LONG) = NDET(IND) 
        END IF 
        IND = IND + 1
        IF ( IND .LE. NBTET ) THEN
            GO TO 11
        END IF
      NBTET = LONG
CCCC      PRINT *,' APRES ',(NDET(J),J=1,NBTET)  
      NBFAC = 0
      DO KKK=1,NBTET
         IELV = NDET(KKK)
         DO JJ=1,3
            JELV = VOIS(JJ,IELV)
            IF ( JELV .LE. 0 ) THEN
               NBFAC = NBFAC + 1 
               FACOUT(1,NBFAC) = SIMP(NFACE(1,JJ),IELV)
               FACOUT(2,NBFAC) = SIMP(NFACE(2,JJ),IELV)
               FACOUT(3,NBFAC) = JJ
               FACOUT(4,NBFAC) = IELV
            ELSE IF ( MARK(JELV) .NE. ICOMP ) THEN
               NBFAC = NBFAC + 1 
               FACOUT(1,NBFAC) = SIMP(NFACE(1,JJ),IELV)
               FACOUT(2,NBFAC) = SIMP(NFACE(2,JJ),IELV)
               FACOUT(3,NBFAC) = JJ
               FACOUT(4,NBFAC) = IELV
            END IF
         ENDDO
      ENDDO
      RETURN
      END
