      subroutine cohefi
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c     effectue la coherence de fissur sur toute la bd
c
c     fissur peut etre true meme si le numero de ref a gauche et a droit
c                           sont egaux
c     mais fissur ne peut etre false si ils sont differents.
 
      integer i
 
      do 1 i=1,ptbd
       if(   (bd(0,i).eq.segmen.or.bd(0,i).eq.arc.or.bd(0,i).eq.spline)
     +    .and..not.fissur(i))then
          if(   nuref (gauche,i).ne.nuref (droit,i))then
            call scrtch('cohefi:ERREUR fissure nurefg -= nurefd ')
            print*,'cohefi:ERREUR fissure en',i
     +            ,' nuref_g=',nuref(gauche,i)
     +            ,' nuref_d=',nuref(droit ,i)
            nuref(droit,i)=nuref(gauche,i)
          endif
          if(nuref1(gauche,i).ne.nuref1(droit,i))then
            call scrtch('cohefi:ERREUR fissure nuref1g -= nuref1d ')
            print*,'cohefi:ERREUR fissure en',i
     +            ,' nuref1_g=',nuref1(gauche,i)
     +            ,' nuref1_d=',nuref1(droit ,i)
             call coherx(i,1)
          endif
          if(nuref2(gauche,i).ne.nuref2(droit,i))then
            print*,'cohefi:ERREUR fissure en',i
     +            ,' nuref2_g=',nuref2(gauche,i)
     +            ,' nuref2_d=',nuref2(droit ,i)
             call coherx(i,2)
           endif
        endif
1     continue
      return
      end
