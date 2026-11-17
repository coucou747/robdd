let sha path =
 let ch=open_in_bin path in Fun.protect ~finally:(fun()->close_in ch) (fun()->Digestif.SHA256.digesti_string (fun feed->let b=Bytes.create 65536 in let rec loop()=let n=input ch b 0 65536 in if n>0 then (feed(Bytes.sub_string b 0 n);loop()) in loop()) |> Digestif.SHA256.to_hex)
