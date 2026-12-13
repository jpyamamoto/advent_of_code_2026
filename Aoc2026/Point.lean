abbrev Point := Nat × Nat
abbrev PointI := Int × Int

instance : HAdd PointI PointI PointI where
  hAdd := fun (x₁,y₁) (x₂,y₂) => (x₁+x₂,y₁+y₂)

instance : HSub PointI PointI PointI where
  hSub := fun (x₁,y₁) (x₂,y₂) => (x₁-x₂,y₁-y₂)

instance : HDiv PointI Int PointI where
  hDiv := fun (x,y) d => (x/d,y/d)

