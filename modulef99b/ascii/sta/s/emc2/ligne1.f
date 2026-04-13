      integer function ligne1(adress,ptcomp,adres2)
c---   meme que ligne mais si adress = adres2 => 1 elemet
c--   et non tout la composante ---
      include 'ext_flisp.ins'
      integer adress,ptcomp,adres2
      if(adress.eq.adres2) then
       ligne1 = cons(adress,nil)
      else
      ligne1 = ligne(adress,ptcomp,adres2)
      endif
      end
