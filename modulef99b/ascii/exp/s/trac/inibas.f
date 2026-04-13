      SUBROUTINE INIBAS(SPECTR,COLIMP,COLBAS,MAXBAS)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : INITIALISER LES COULEURS DE BASE CORRESPONDANT AU SPECTRE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      SPECTR : LE SPECTRE CHOISI
C               = 0  SI SPECTRE RENTRE A LA MAIN
C      COLIMP : COULEURS DE BASE RENTREES A LA MAIN LE CAS ECHEANT
C  SORTIE :
C  ------
C      COLBASE : TABLEAU DE COULEURS DE BASE INITIALISE
C      MAXBAS  : NOMBRE DE COLBAS
C  REMARQUE :
C  --------
C      SORTIE IMPRIMENTE GRAPHIQUE  :
C              ICI REGLE POUR LA VERSATEC COULEUR
C              POUR DES RAISONS DE DEGRADE DE COULEURS CERTAINES
C              COULEURS POUR CETTE IMPRIMENTE ONT ETE SUPPRIMEES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C AUTEUR : ARDESHIR GOLGOLAB   INRIA AOUT-1987
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      INTEGER SPECTR,COLIMP(0:10)
      REAL COLBAS(3,10)
C
      GOTO ( 8,1,2,3,4,5 ) ABS(SPECTR)+1
C --- STANDARD
    1 MAXBAS = 5
C       1IEME COULEUR  (BLEU)
        COLBAS(1,1)=0.
        COLBAS(2,1)=0.
        COLBAS(3,1)=1.
C       2IEME COULEUR  (CYAN)
        COLBAS(1,2)=0.
        COLBAS(2,2)=1.
        COLBAS(3,2)=1.
C       3IEME COULEUR  (VERT)
        COLBAS(1,3)=0.
        COLBAS(2,3)=1.
        COLBAS(3,3)=0.
C       4IEME COULEUR  (JAUN)
        COLBAS(1,4)=1.
        COLBAS(2,4)=1.
        COLBAS(3,4)=0.
C       5IEME COULEUR  (ROUGE)
        COLBAS(1,5)=1.
        COLBAS(2,5)=0.
        COLBAS(3,5)=0.
      GOTO 6
C --- ARC-EN-CIEL
    2 MAXBAS = 6
C       1IEME COULEUR  (VIOLET)
        COLBAS(1,1)=1.
        COLBAS(2,1)=0.
        COLBAS(3,1)=1.
C       2IEME COULEUR  (BLEU)
        COLBAS(1,2)=0.
        COLBAS(2,2)=0.
        COLBAS(3,2)=1.
C       3IEME COULEUR  (CYAN)
        COLBAS(1,3)=0.
        COLBAS(2,3)=1.
        COLBAS(3,3)=1.
C       4IEME COULEUR  (VERT)
        COLBAS(1,4)=0.
        COLBAS(2,4)=1.
        COLBAS(3,4)=0.
C       5IEME COULEUR  (JAUNE)
        COLBAS(1,5)=1.
        COLBAS(2,5)=1.
        COLBAS(3,5)=0.
C       6IEME COULEUR  (ROUGE)
        COLBAS(1,6)=1.
        COLBAS(2,6)=0.
        COLBAS(3,6)=0.
      GOTO 6
C --- THERMIQUE
    3 MAXBAS = 6
C       1IEME COULEUR  (NOIR)
        COLBAS(1,1)=0.1
        COLBAS(2,1)=0.1
        COLBAS(3,1)=0.1
C       2IEME COULEUR  (BLEU)
        COLBAS(1,2)=0.
        COLBAS(2,2)=0.
        COLBAS(3,2)=0.8
C       3IEME COULEUR  (MAGENTA)
        COLBAS(1,3)=0.425
        COLBAS(2,3)=0.
        COLBAS(3,3)=0.425
C       4IEME COULEUR  (ROUGE)
        COLBAS(1,4)=1.
        COLBAS(2,4)=0.
        COLBAS(3,4)=0.
C       5IEME COULEUR  (JAUNE)
        COLBAS(1,5)=1.
        COLBAS(2,5)=1.
        COLBAS(3,5)=0.
C       6IEME COULEUR  (BLANC)
        COLBAS(1,6)=1.
        COLBAS(2,6)=1.
        COLBAS(3,6)=1.
      GOTO 6
C --- MAXIMUM
    4 MAXBAS = 8
C       1IEME COULEUR  (NOIR)
        COLBAS(1,1)=0.1
        COLBAS(2,1)=0.1
        COLBAS(3,1)=0.1
C       2IEME COULEUR  (MAG)
        COLBAS(1,2)=0.3
        COLBAS(2,2)=0.0
        COLBAS(3,2)=0.5
C       3IEME COULEUR  (BLEU)
        COLBAS(1,3)=0.07
        COLBAS(2,3)=0.28
        COLBAS(3,3)=0.8
C       4IEME COULEUR  (CYAN)
        COLBAS(1,4)=0.
        COLBAS(2,4)=0.7
        COLBAS(3,4)=0.9
C       5IEME COULEUR  (VERT)
        COLBAS(1,5)=0.
        COLBAS(2,5)=0.85
        COLBAS(3,5)=0.2
C       6IEME COULEUR  (JAUNE)
        COLBAS(1,6)=1.
        COLBAS(2,6)=1.
        COLBAS(3,6)=0.
C       7IEME COULEUR (ROUGE)
        COLBAS(1,7)=1.
        COLBAS(2,7)=0.1
        COLBAS(3,7)=0.
C       8IEME COULEUR (BLANC)
        COLBAS(1,8)=1.
        COLBAS(2,8)=1.
        COLBAS(3,8)=1.
      GOTO 6
C --- NOIR ET BLANC
    5 MAXBAS =2
C       1IEME COULEUR  (NOIR)
        COLBAS(1,1)=0.1
        COLBAS(2,1)=0.1
        COLBAS(3,1)=0.1
C       2IEME COULEUR  (BLANC)
        COLBAS(1,2)=1.
        COLBAS(2,2)=1.
        COLBAS(3,2)=1.
        GOTO 6
C --- MANUEL
    8 MAXBAS = COLIMP(0)
        DO 9 I=1,MAXBAS
           GOTO ( 111,112,113,114,115,116,117,118 ) COLIMP(I)
C          --- NOIR
  111      COLBAS(1,I)=0.1
           COLBAS(2,I)=0.1
           COLBAS(3,I)=0.1
           GOTO 9
C          --- MAGENTA
  112      COLBAS(1,I)=1.
           COLBAS(2,I)=0.
           COLBAS(3,I)=1.
           GOTO 9
C          --- BLEU
  113      COLBAS(1,I)=0.
           COLBAS(2,I)=0.
           COLBAS(3,I)=1.
           GOTO 9
C          --- CYAN
  114      COLBAS(1,I)=0.
           COLBAS(2,I)=1.
           COLBAS(3,I)=1.
           GOTO 9
C          --- VERT
  115      COLBAS(1,I)=0.
           COLBAS(2,I)=1.
           COLBAS(3,I)=0.
           GOTO 9
C          --- JAUNE
  116      COLBAS(1,I)=1.
           COLBAS(2,I)=1.
           COLBAS(3,I)=0.
           GOTO 9
C          --- ROUGE
  117      COLBAS(1,I)=1.
           COLBAS(2,I)=0.
           COLBAS(3,I)=0.
           GOTO 9
C          --- BLANC
  118      COLBAS(1,I)=1.
           COLBAS(2,I)=1.
           COLBAS(3,I)=1.
           GOTO 9
    9 CONTINUE
      GOTO 6
C ---- INITIALISATION DE LA TABLE DES COULEURS DE VERSATEC
   20 CONTINUE
       GOTO ( 18,11,12,13,14,15 ) ABS(SPECTR)+1
C --- STANDARD
   11 MAXBAS = 5
C       1IEME COULEUR  (BLEU)
        COLBAS(1,1)=0.59531
        COLBAS(2,1)=0.58438
        COLBAS(3,1)=0.71406
C       2IEME COULEUR  (CYAN)
        COLBAS(1,2)=0.35
        COLBAS(2,2)=0.65
        COLBAS(3,2)=0.95
C       3IEME COULEUR  (VERT)
        COLBAS(1,3)=0.361
        COLBAS(2,3)=0.761
        COLBAS(3,3)=0.361
C       4IEME COULEUR  (JAUN)
        COLBAS(1,4)=1.
        COLBAS(2,4)=1.
        COLBAS(3,4)=0.
C       5IEME COULEUR  (ROUGE)
        COLBAS(1,5)=1.
        COLBAS(2,5)=0.5
        COLBAS(3,5)=0.5
      GOTO 6
C --- ARC-EN-CIEL
   12 MAXBAS = 6
C       1IEME COULEUR  (VIOLET)
        COLBAS(1,1)=0.74531
        COLBAS(2,1)=0.51563
        COLBAS(3,1)=0.66328
C       2IEME COULEUR  (BLEU)
        COLBAS(1,2)=0.59531
        COLBAS(2,2)=0.58438
        COLBAS(3,2)=0.71406
C       3IEME COULEUR  (CYAN)
        COLBAS(1,3)=0.35
        COLBAS(2,3)=0.65
        COLBAS(3,3)=0.95
C       4IEME COULEUR  (VERT)
        COLBAS(1,4)=0.361
        COLBAS(2,4)=0.761
        COLBAS(3,4)=0.361
C       5IEME COULEUR  (JAUNE)
        COLBAS(1,5)=1.
        COLBAS(2,5)=1.
        COLBAS(3,5)=0.
C       6IEME COULEUR  (ROUGE)
        COLBAS(1,6)=1.
        COLBAS(2,6)=0.5
        COLBAS(3,6)=0.5
      GOTO 6
C --- THERMIQUE
   13 MAXBAS = 5
C       1IEME COULEUR  (NOIR) ** SUPPRIME POUR
C       COLBAS(1,0)=0.           VERSATEC  ***
C       COLBAS(2,0)=0.
C       COLBAS(3,0)=0.
C       2IEME COULEUR  (BLEU)
        COLBAS(1,1)=0.59531
        COLBAS(2,1)=0.58438
        COLBAS(3,1)=0.71406
C       3IEME COULEUR  (MAGENTA)
        COLBAS(1,2)=0.74531
        COLBAS(2,2)=0.51563
        COLBAS(3,2)=0.66328
C       4IEME COULEUR  (ROUGE)
        COLBAS(1,3)=1.
        COLBAS(2,3)=0.5
        COLBAS(3,3)=0.5
C       5IEME COULEUR  (JAUNE)
        COLBAS(1,4)=1.
        COLBAS(2,4)=1.
        COLBAS(3,4)=0.
C       6IEME COULEUR  (BLANC)
        COLBAS(1,5)=1.
        COLBAS(2,5)=1.
        COLBAS(3,5)=1.
      GOTO 6
C --- MAXIMUM
   14 MAXBAS = 7
C       1IEME COULEUR  (NOIR)  *** ELIMINE POUR
C       COLBAS(1,1)=0. ***         VERSATEC ***
C       COLBAS(2,1)=0. ***
C       COLBAS(3,1)=0. ***
C       2IEME COULEUR  (MAG)
        COLBAS(1,1)=0.74531
        COLBAS(2,1)=0.51563
        COLBAS(3,1)=0.66328
C       3IEME COULEUR  (BLEU)
        COLBAS(1,2)=0.59531
        COLBAS(2,2)=0.58438
        COLBAS(3,2)=0.71406
C       4IEME COULEUR  (CYAN)
        COLBAS(1,3)=0.35
        COLBAS(2,3)=0.65
        COLBAS(3,3)=0.95
C       5IEME COULEUR  (VERT)
        COLBAS(1,4)=0.361
        COLBAS(2,4)=0.761
        COLBAS(3,4)=0.361
C       6IEME COULEUR  (JAUNE)
        COLBAS(1,5)=1.
        COLBAS(2,5)=1.
        COLBAS(3,5)=0.
C       7IEME COULEUR (ROUGE)
        COLBAS(1,6)=1.
        COLBAS(2,6)=0.5
        COLBAS(3,6)=0.5
C       8IEME COULEUR (BLANC)
        COLBAS(1,7)=1.
        COLBAS(2,7)=1.
        COLBAS(3,7)=1.
      GOTO 6
C --- NOIR ET BLANC
   15 MAXBAS =2
C       1IEME COULEUR  (NOIR)
        COLBAS(1,1)=0.
        COLBAS(2,1)=0.
        COLBAS(3,1)=0.
C       2IEME COULEUR  (BLANC)
        COLBAS(1,2)=1.
        COLBAS(2,2)=1.
        COLBAS(3,2)=1.
        GOTO 6
C --- MANUEL
   18 MAXBAS = COLIMP(0)
        DO 19 I=1,MAXBAS
           GOTO ( 211,212,213,214,215,216,217,218 ) COLIMP(I)
C          --- NOIR
  211      COLBAS(1,I)=0.074531
           COLBAS(2,I)=0.051563
           COLBAS(3,I)=0.066328
           GOTO 19
C          --- MAGENTA
  212      COLBAS(1,I)=0.74531
           COLBAS(2,I)=0.51563
           COLBAS(3,I)=0.66328
           GOTO 19
C          --- BLEU
  213      COLBAS(1,I)=0.59531
           COLBAS(2,I)=0.58438
           COLBAS(3,I)=0.71406
           GOTO 19
C          --- CYAN
  214      COLBAS(1,I)=0.35
           COLBAS(2,I)=0.65
           COLBAS(3,I)=0.95
           GOTO 19
C          --- VERT
  215      COLBAS(1,I)=0.361
           COLBAS(2,I)=0.761
           COLBAS(3,I)=0.361
           GOTO 19
C          --- JAUNE
  216      COLBAS(1,I)=1.
           COLBAS(2,I)=1.
           COLBAS(3,I)=0.
           GOTO 19
C          --- ROUGE
  217      COLBAS(1,I)=1.
           COLBAS(2,I)=0.5
           COLBAS(3,I)=0.5
           GOTO 19
C          --- BLANC
  218      COLBAS(1,I)=1.
           COLBAS(2,I)=1.
           COLBAS(3,I)=1.
           GOTO 19
   19 CONTINUE
C ---- INVERSION DU SPECTRE SI L'OPTION EST DEMANDE
    6  IF ( SPECTR .LT. 0 ) THEN
          DO 10 I=1,MAXBAS/2
             DO 100 J=1,3
                CALL SWAPR(COLBAS(J,I),COLBAS(J,MAXBAS+1-I) )
  100        CONTINUE
   10     CONTINUE
       ENDIF
       END
