The size of a plot is (width,height), and must be printed back in
that order.

```futhark
def xys = (map f64.i64 (iota 10), map (\x -> f64.i64 (x * x)) (iota 10))
```

```
> :plot2d xys;
size: (600,400)
```

![](plot2d-img/d8147c71d5b2c5ae4d54e4233a15e890-plot.png)
