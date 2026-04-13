      SUBROUTINE DTHELI(NFOUT)
 100  FORMAT('$  ............... PB. ELASTIQUE ..................  $',/,
     &       '$  DONNEES RELATIVES A LA S.D. MILI  $',/,
     &       ' MSD1       5      12               $ NOM TYPE NBREMOT',/,
     &       ' E1F                                $ MSD1(  1)',/,
     &       ' E2F                                $ MSD1(  2)',/,
     &       ' E3F                                $ MSD1(  3)',/,
     &       '  0.                                $ MSD1(  4)',/,
     &       '  0.                                $ MSD1(  5)',/,
     &       ' E6F                                $ MSD1(  6)',/,
     & ' MATRICE_D_ELASTICITE_FIBRE_ORTHOTROPE_CF_FICHES_TECHNIQUES')
 200  FORMAT(' MSD2       5      12               $ NOM TYPE NBREMOT',/,
     &       ' YOUNG                              $ MSD2(  1)',/,
     &       ' POISON                             $ MSD2(  2)',/,
     &       '  0.                                $ MSD2(  3)',/,
     &       '  0.                                $ MSD2(  4)',/,
     &       '  0.                                $ MSD2(  5)',/,
     &       '  0.                                $ MSD2(  6)',/,
     & ' MATRICE_D_ELASTICITE_RESINE_ORTHOTROPE_CF_FICHES_TECHNIQUES')
 300  FORMAT('     0     2     0     0     0     0     0     0',/,
     &       '     1     0    -1     1          $ NOSD 0 NOPT ITRAIT',/,
     &       ' MSD1     1                       $ NTABL IADR',/,
     &       '  2     0     2     1             $ NOSD 0 NOPT ITRAIT',/,
     &       ' MSD2     1                       $ NTABL IADR',/,
     &       ' $  DONNEES RELATIVES A LA S.D. FORC  $',/,
     &       '     4                            $ NDSM',/,
     &       '     0     0     1     0     0     0     0     0',/,
     &       '     NREFIN   0    -1     2       $ NOSD 0 NOPT ITRAIT',/,
     &       '     1     1                      $ LOPT IADR'  )
 400  FORMAT('$  ............... PB. THERMIQUE ..................  $',/,
     &       '$  DONNEES RELATIVES A LA S.D. MILI  $',/,
     &       ' MSD1       2      3              $ NOM TYPE NBREMOT',/,
     &       '  C1313F                          $ MSD1(  1)',/,
     &       '  0.0                             $ MSD1(  2)',/,
     &       '  C2323F                          $ MSD1(  1)',/,
     & ' MATRICE_CONDUCTIVITE_FIBRE_ORTHOTROPE_CF_FICHES_TECHNIQUES')
 500  FORMAT(' MSD2       2       3             $ NOM TYPE NBREMOT',/,
     &       ' C1313R                           $ MSD2(  1)',/,
     &       '  0.0                             $ MSD2(  2)',/,
     &       ' C2323R                           $ MSD2(  1)',/,
     & ' MATRICE_CONDUCTIVITE_RESINE_ORTHOTROPE_CF_FICHES_TECHNIQUES')
 600  FORMAT('     0     2     0     0     0     0     0     0 ',/,
     &       '     1     0    -1     1          $ NOSD 0 NOPT ITRAIT',/,
     &       ' MSD1     1                       $ NTABL IADR',/,
     &       '     2     0    -1     1          $ NOSD 0 NOPT ITRAIT',/,
     &       ' MSD2     1                       $ NTABL IADR',/,
     &       ' $  DONNEES RELATIVES A LA S.D. FORC  $',/,
     &       '     2                            $ NDSM',/,
     &       '     0     0     1     0     0     0     0     0',/,
     &       '     NREFIN   0    -1     2       $ NOSD 0 NOPT ITRAIT',/,
     &       '     1     1                      $ LOPT IADR' )
 700  FORMAT('$ IMPRE= $   0')
C
      WRITE(NFOUT,100)
      WRITE(NFOUT,200)
      WRITE(NFOUT,300)
      WRITE(NFOUT,400)
      WRITE(NFOUT,500)
      WRITE(NFOUT,600)
      WRITE(NFOUT,700)
      RETURN
      END
