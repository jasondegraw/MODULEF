      subroutine afetat
c
c     affiche dans la fenetre reserv (en bas), l'etat du systeme
c
      include 'emc2_commons.ins'
c
      real ym,f(4)
      integer i,j
      character*256 buf,kelem*30,kbgptf*30
c
      ym=(reserv(3)+reserv(4))/2.1
      f(1)=reserv(1)
      f(2)=reserv(2)
      f(3)=reserv(3)
      f(4)=ym
      call noirci(f)
      call fentr2(f(1),f(2),f(3),f(4))
c      call masqu2(f(1),f(2),f(3),f(4))
      call masqu2(0.,1.,0.,1.)
      call ligh3(-1,-1,colore(bas))
      call thick(epais)
      call limits(0)
       
 
c       affichage de l'etat selon l'application
      if(appli.eq.const)then
        write(buf,999)rayon,angle*180./pi,distan,raport,nombre,echel
  999   format('RAYON=',g12.6                                           #FR
     +       ,' ;ANGLE=',g12.6                                          #FR
     +       ,' ;DISTANCE=',g12.6                                       #FR
     +       ,' ;RAPPORT=',g12.6                                        #FR
     +       ,' ;NOMBRE=',i4                                            #FR
     +       ,' ;ECHELLE=',g12.6                                        #FR
     +         )                                                        #FR
C 999   format('RADIUS=',g12.6                                          #GB
C    +       ,' ;ANGLE=',g12.6                                          #GB
C    +       ,' ;DISTANCE=',g12.6                                       #GB
C    +       ,' ;RATIO=',g12.6                                          #GB
C    +       ,' ;NUMBER=',i4                                            #GB
C    +       ,' ;SCALE=',g12.6                                          #GB
C    +         )                                                        #GB

c      elseif(appli.eq.apli1)then
      elseif(appli.eq.apli2)then
        write(buf,997)nureff,nbintr,lgintr,raisoo,echel
  997    format('NUREF=',i4                                             #FR
     +       ,' ;Nb_INTERVALS=',i4                                      #FR
     +       ,' ;Lg_INTERVAL=',g12.6                                    #FR
     +       ,' ;RAISON=',g12.6                                         #FR
     +       ,' ;ECHELLE=',g12.6                                        #FR
     +         )                                                        #FR
C 997    format('NUREF=',i4                                             #GB
C    +       ,' ;Nb_INTERVALS=',i4                                      #GB
C    +       ,' ;Lg_INTERVAL=',g12.6                                    #GB
C    +       ,' ;RATIO=',g12.6                                          #GB
C    +       ,' ;SCALE=',g12.6                                          #GB
C    +         )                                                        #GB
      elseif(appli.eq.apli3)then
       if(mkelem) then
          kelem = 'Mark_bad_elem;'
       else
          kelem = 'No_mark_bad_elem;'
       endif
       if(bgptf) then
         kbgptf = 'Edit_bord;'
       else
         kbgptf = 'No_edit_bord;'
       endif
        write(buf,996) kbgptf(1:index(kbgptf,';')),
     +                 kelem(1:index(kelem,';')),
     +         echel,
     +         acos(cosmnt)*180./pi,acos(cosmxt)*180/pi,
     +         acos(cosmnq)*180./pi,acos(cosmxq)*180/pi
 996    format(a,a,'Echelle=',g12.6,                                    #FR
     +        ' ; ANGLE_MIN_T=',f7.2,                                   #FR
     +        ' ; ANGLE_MAX_T=',f7.2,                                   #FR
     +        ' ; ANGLE_MIN_Q=',f7.2,                                   #FR
     +        ' ; ANGLE_MAX_Q=',f7.2)                                   #FR
C996     format(a,a,'Scale=',g12.6,                                     #GB
C    +        ' ; MIN_ANGLE_T=',f7.2,                                   #GB
C    +        ' ; MAX_ANGLE_T=',f7.2,                                   #GB
C    +        ' ; MIN_ANGLE_Q=',f7.2,                                   #GB
C    +        ' ; MAX_ANGLE_Q=',f7.2)                                   #GB
      else
        buf='APPLICATION_INCONNUE_DANS_AFETAT'
        j=50
      endif
      
c
      call cprim(buf,j)
      if(trace.ne.0) then
         buf(j+1:) = '; Trace sur:'//tracex(1:50)                       #FR
C        buf(j+1:) = '; Log File:'//tracex(1:50)                        #GB
      else
         buf(j+1:) = '; Pas de Trace '                                  #FR
C        buf(j+1:) = '; No Log File '                                   #GB
      endif
      do 99 i = len(buf),1,-1
       if (buf(i:i).ne.' ') then
            j = i
            goto 98
       endif
99    continue
98    continue
      call thick(mince)
      call drw3tx((reserv(2)-reserv(1))/132.,0.,0)
      call txt2d(buf,j,.005,.3)
      call fentr2(fentre(1),fentre(2),fentre(3),fentre(4))
      call masqu2(masque(1),masque(2),masque(3),masque(4))
      return
      end
