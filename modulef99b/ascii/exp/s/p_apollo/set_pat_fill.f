      subroutine set_pat_fill (couleur)
      integer couleur,color
      include '/sys/ins/gpr.ins.ftn'
      integer n_b,coloree,grisee
      parameter(n_b=0,coloree=1,grisee=2)
      integer desc_pat,desc_pat_fill,coul_old,type_bitmap
      common /descipteur_bitmap_pat/desc_pat,desc_pat_fill,coul_old
     &       ,type_bitmap
      integer status,level,desc_old
      integer pnoir(1:256),pcyan(1:256),pmagenta(1:256),pjaune(1:256)
      integer*2 w(2,2),o(2)
 
      integer i_coul(0:9),noir,cyan,magenta,jaune
     +           , cyan_magenta , magenta_jaune , jaune_cyan
     +           , cyan_magenta_jaune
 
      parameter (  noir               = 2**0
     +           , cyan               = 2**1
     +           , magenta            = 2**2
     +           , jaune              = 2**3
     +           , cyan_magenta       = cyan+magenta
     +           , magenta_jaune      = magenta + jaune
     +           , jaune_cyan         = jaune + cyan
     +           , cyan_magenta_jaune = cyan + magenta + jaune )
      data pnoir  /
     +    27, 1, 1, 1, 1, 1, 1, 1, 1,12,15,17,23,26,27, 1
     +   , 1, 1, 1, 1,13,18,21,23, 1, 1, 1, 1,13,18,21, 1
     +   , 1, 1, 1,13,18,21, 1, 1, 1, 1,13,18,21, 1, 1, 1
     +   , 1,13,18,22, 1, 1, 1, 1,13,18,21, 1, 1, 1, 1, 1
     +   ,13,18,21,23, 1, 1, 1, 1,13,18,21, 1, 1, 1, 1,13
     +   ,18,21, 1, 1, 1, 1, 1,13,18,21,23, 1, 1, 1, 1,13
     +   ,18,21, 1, 1, 1, 1,13,18,21, 1, 1, 1, 1,13,18,21
     +   , 1, 1, 1, 1,13,18,22, 1, 1, 1, 1,13,18,21, 1, 1
     +   , 1, 1, 1,13,18,21,23, 1, 1, 1, 1,13,18,21, 1, 1
     +   , 1, 1,13,18,22, 1, 1, 1, 1,13,18,21, 1, 1, 1, 1
     +   ,13,18,21, 1, 1, 1, 1,13,18,21, 1, 1, 1, 1, 1,13
     +   ,18,21,23, 1, 1, 1, 1,13,18,21, 1, 1, 1, 1, 1,13
     +   ,18,21,23, 1, 1, 1, 1,13,18,21, 1, 1, 1, 1,13,18
     +   ,22, 1, 1, 1, 1,13,18,21, 1, 1, 1, 1,13,18,21, 1
     +   , 1, 1, 1,13,18,21, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 8, 1, 8, 5, 9,10,12,14,20,24, 1,12, 3/
      data pcyan  /
     +     1,27, 1, 1,27, 1,27,27, 1, 1, 1, 1, 1, 1, 1,12
     +   ,17,23,26,27,27,27,27,27,17,23,26,27,27,27,27,17
     +   ,23,26,27,27,27,27,17,23,26,27,27,27,27,17,23,26
     +   ,27,27,27,27,17,23,26,27,27,27,27,12,17,23,26,27
     +   ,27,27,27,27,17,23,26,27,27,27,27,17,23,26,27,27
     +   ,27,27,12,17,23,26,27,27,27,27,27,15,20,24,26,26
     +   ,26,26,14,17,20,23,23,23,23,12,15,16,17,17,17,17
     +   ,10,14,14,15,15,15,15, 9,10,11,12,12,12,12, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 9,10,11,12,12,12,12,10,14,14,15,15,15
     +   ,15,12,15,16,17,17,17,17,14,17,20,23,23,23,23,15
     +   ,20,24,26,26,26,26,12,15,17,23,26,27, 8, 8, 6,17
     +   ,17,17,17,17, 3, 3, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1/
      data pmagenta /
     +     1, 1,27, 1,27,27, 1,27, 1, 1, 1, 1, 1, 1, 1,12
     +   ,17,23,26,27,27,27,27,27,15,20,24,26,26,26,26,14
     +   ,17,20,23,23,23,23,12,15,16,17,17,17,17,10,14,14
     +   ,15,15,15,15, 9,10,11,12,12,12,12, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 9,10,11,12,12,12,12,10,14
     +   ,14,15,15,15,15,12,15,16,17,17,17,17,14,17,20,23
     +   ,23,23,23,15,20,24,26,26,26,26,12,17,23,26,27,27
     +   ,27,27,27,17,23,26,27,27,27,27,12,17,23,26,27,27
     +   ,27,27,27,17,23,26,27,27,27,27,17,23,26,27,27,27
     +   ,27,17,23,26,27,27,27,27,17,23,26,27,27,27,27,17
     +   ,23,26,27,27,27,27,12,15,17,23,26,27, 6,17,17,17
     +   , 8, 8,18,18, 4, 4,10,12,13,17,18,26,26,15,20,26/
      data pjaune /
     +     1, 1, 1,27, 1,27,27,27, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1,12,15,16,17,17,17,17,15,19,23,25,25
     +   ,25,25,12,17,23,26,27,27,27,27,27,17,23,26,27,27
     +   ,27,27,17,23,26,27,27,27,27,17,23,26,27,27,27,27
     +   ,17,23,26,27,27,27,27,17,23,26,27,27,27,27,12,17
     +   ,23,26,27,27,27,27,27,17,23,26,27,27,27,27,17,23
     +   ,26,27,27,27,27,17,23,26,27,27,27,27,17,23,26,27
     +   ,27,27,27,17,23,26,27,27,27,27,12,17,23,26,27,27
     +   ,27,27,27,12,15,16,17,17,17,17, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
     +   , 1, 1, 1, 1, 1, 1,12,15,17,23,26,27,17,17, 8, 8
     +   , 6,17, 7, 7, 2, 2,15,14,15,23,23,21, 2,20,26, 2/
      data o/0,0/
      data w/0,0,32,32/
      data i_coul / 0 , noir , cyan , magenta , jaune
     +           , cyan_magenta , magenta_jaune , jaune_cyan
     +           , cyan_magenta_jaune , 0/
      if(couleur.gt.256.or.couleur.lt.0) then
        print *,' couleur filling inconnue',couleur
        coul_old = couleur
        return
      endif
      if(coul_old.eq.couleur) return
c     ------------------------------
      color  = couleur
      if(type_bitmap.eq.n_b) then
        if(color.ne.0) color = 1
        call gpr_$set_fill_value (color,status)
        return
      elseif(type_bitmap.eq.grisee) then
        color =  color + 9
        color = min(15,color)
        if(color.eq.15) color = 1
        if(color.lt.9 ) color = 1
      endif
      if(color.lt.10) then
c------------ couleur uniforme -----------
        level = -1
        call gpr_$set_fill_pattern (gpr_$nil_bitmap_desc,int2(1),status)
        if(status.ne.0) goto 1000
        call gpr_$set_fill_value (i_coul(color),status)
        if(status.ne.0) goto 1000
      else
c------------ couleur pattern -----------
        level = 0
        call gpr_$inq_bitmap(desc_old,status)
        if(status.ne.0) goto 1000
        call gpr_$set_bitmap(desc_pat_fill,status)
        if(status.ne.0) goto 1000
        w(2,1) = 32*(pnoir(color)-1)
        call gpr_$bit_blt(desc_pat,w,int2(0),o,int2(0),status)
        if(status.ne.0) goto 1000
        if(type_bitmap.eq.grisee) goto 500
c       ------- 1 plan seulement-------------------------->
        w(2,1) = 32*(pcyan(color)-1)
        level = level + 1
        call gpr_$bit_blt(desc_pat,w,int2(0),o,int2(1),status)
        if(status.ne.0) goto 1000
        level = level + 1
        w(2,1) = 32*(pmagenta(color)-1)
        call gpr_$bit_blt(desc_pat,w,int2(0),o,int2(2),status)
        if(status.ne.0) goto 1000
        level = level + 1
        w(2,1) = 32*(pjaune(color)-1)
        call gpr_$bit_blt(desc_pat,w,int2(0),o,int2(3),status)
        if(status.ne.0) goto 1000
500     continue
        call gpr_$set_bitmap(desc_old,status)
        if(status.ne.0) goto 1000
        call gpr_$set_fill_pattern (desc_pat_fill,int2(1),status)
        if(status.ne.0) goto 1000
      endif
      return
1000  continue
      print *,' erreur gpr _ level =',level
      call print_error('set_pat_fill',status)
      call tilt
      stop 'fatal erreur'
      end
