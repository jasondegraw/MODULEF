      SUBROUTINE COCOFR(NBRNOE,NARET,PARET,VARET,FLAG, COMPAR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DETERMINER LE NOMBRE DE COMPOSANTES CONNEXES DE LA FRONTIERE ET
C ---   POUR CHAQUE COMPOSANTE CONNEXE, SON NOMBRE DE NOEUDS.
C
C IN :
C --
C NBRNOE : NOMBRE DE NOEUDS DU CONTOUR DE LA PARTIE A MAILLER.
C NARET  : NOMBRE D'ARETES DU CONTOUR DE LA PARTIE A MAILLER.
C PARET  : NUMEROS DES 2 EXTREMITES DE CHACUNE DE CES ARETES.
C
C N.B. : A PRIORI, NBRNOE = NARET 
C
C OUT : 
C ---
C VARET  : TABLEAU AUXILIAIRE DONNANT LES 2 VOISINS DE CHAQUE ARETE.
C FLAG   : TABLEAU AUXILIAIRE SERVANT DE MARQUAGE.
C COMPAR : TABLEAU DES "NUMEROS" D'ARETES DES COMPOSANTES CONNEXES :
C          ("NUMEROS" DANS LE SENS DU TABLEAU PARET, CF. MODULE POINFR)
C          DE J = 1 A NTACO(1) :
C             COMPAR(J) : NUMEROS DES ARETES DE LA 1-ERE COMPOSANTE.
C          DE J = NTACO(1)+...+NTACO(I-1)+1 A NTACO(1)+...+NTACO(I) :
C             COMPAR(J) : NUMEROS DES ARETES DE LA I-EME COMPOSANTE.   
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : JF. BOUGEL  -  1993
C ......................................................................

      INTEGER NBRNOE,NARET
      INTEGER PARET(2,NARET),VARET(2,NARET),FLAG(NBRNOE)
      INTEGER NCOMP
      INTEGER COMPAR(NARET)
      INTEGER NEXT(2)
      DATA NEXT/2,1/

C ----------------------------------------------------------------------
C --- PARTIE 1 : DETERMINATION DU TABLEAU DE VOISINS DES ARETES --------
C ----------------------------------------------------------------------

      CALL AZEROI(1,1,NBRNOE,FLAG)
      DO 10 I = 1,NARET
         DO 20 J = 1,2
            NS = PARET(J,I)
            IF ( FLAG(NS) .EQ. 0 )  THEN
               FLAG(NS) = I
            ELSE
               VARET(NEXT(J),I) = FLAG(NS)
               FLAG(NS) = I
            ENDIF
 20      CONTINUE
 10   CONTINUE

C --- 2-EME PASSAGE POUR COMPLETER LES VOISINS NON ENCORE AFFECTES -----

      DO 30 I = 1,NARET
         DO 40 J = 1,2
            NS = PARET(J,I)
            IF ( FLAG(NS) .NE. I ) THEN
               VARET(NEXT(J),I) = FLAG(NS)
            ENDIF
 40      CONTINUE
 30   CONTINUE

C ----------------------------------------------------------------------
C --- PARTIE 2 : DETERMINATION DU NOMBRE DE COMPOSANTES CONNEXES ET DU 
C ---            NOMBRE DE NOEUDS DE CHACUNE DE CES COMPOSANTES.
C ----------------------------------------------------------------------

      CALL AZEROI(1,1,NBRNOE,FLAG)

C ----------------------------------------------------------------------
C --- QUELQUES NOTATIONS :
C ------------------------
C     NCOMP  : NUMERO DE LA COMPOSANTE CONNEXE COURANTE.
C     NADEB  : NUMERO DE L'ARETE DE DEPART DE LA COMPOSANTE COURANTE.
C     NACOUR : NUMERO DE L'ARETE COURANTE DANS LA COMPOSANTE COURANTE.
C     NAPREC : NUMERO DE L'ARETE QUI A PRECEDE L'ARETE COURANTE.
C     INDIC  : COMPTEUR DU NOMBRE D'ARETES FRANCHIES.
C ----------------------------------------------------------------------

C --- INITIALISATIONS --------------------------------------------------

      NCOMP = 1
      NADEB = 1
      FLAG(NADEB) = NCOMP
      NAPREC = NADEB
      NACOUR = VARET(1,NAPREC)
      FLAG(NACOUR) = NCOMP
CPP      NTACO(NCOMP) = 2
      COMPAR(1) = 1
      COMPAR(2) = NACOUR
      INDIC = 2
      K = 1

 50   CONTINUE
      IF ( INDIC .LT. NARET ) THEN

         IF ( VARET(1,NACOUR) .EQ. NAPREC ) THEN
            NAPREC = NACOUR
            NACOUR = VARET(2,NAPREC)
CPP            NTACO(NCOMP) = NTACO(NCOMP) + 1
            FLAG(NACOUR) = NCOMP
            INDIC = INDIC + 1
            COMPAR(INDIC) = NACOUR
         ELSE
            NAPREC = NACOUR
            NACOUR = VARET(1,NAPREC)
CPP            NTACO(NCOMP) = NTACO(NCOMP) + 1
            FLAG(NACOUR) = NCOMP
            INDIC = INDIC + 1
            COMPAR(INDIC) = NACOUR
         ENDIF

         IF ( INDIC .LE. NARET-3 ) THEN
            IF ( VARET(1,NACOUR) .EQ. NADEB .OR.
     +           VARET(2,NACOUR) .EQ. NADEB ) THEN
C --- ON PASSE A LA COMPOSANTE CONNEXE SUIVANTE ------------------------
               NCOMP = NCOMP + 1
C --- ON CHERCHE UNE ARETE QUI N'EST PAS DANS UNE DES COMPOSANTES 
C --- PRECEDENTE -------------------------------------------------------
 60            CONTINUE
               IF ( FLAG(K) .NE. 0 ) THEN
                  K = K + 1
                  GOTO 60
               ENDIF
               NADEB = K
               FLAG(NADEB) = NCOMP
               NAPREC = NADEB
               NACOUR = VARET(1,NAPREC)
               FLAG(NACOUR) = NCOMP
CPP               NTACO(NCOMP) = 2
               COMPAR(INDIC+1) = NADEB
               COMPAR(INDIC+2) = NACOUR
               INDIC  = INDIC + 2
            ENDIF
         ENDIF

         GOTO 50

      ENDIF

      END
