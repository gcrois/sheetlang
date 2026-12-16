//! Immutable media blocks. A reference, closure capture, or one-beat delay
//! shares the samples rather than allocating a Value for each pixel/sample.
use crate::ast::Value::{self, *};
use std::f32::consts::TAU;
use std::sync::Arc;

#[derive(Clone, Debug, PartialEq)]
pub struct Signal {
    pub samples: Arc<[f32]>,
    pub rate: u32,
    // The two integrators and cutoff let a filter continue over block boundaries.
    filter: Option<[f32; 3]>,
}

impl Signal {
    pub fn new(samples: &[f32], rate: u32) -> Self {
        Self {
            samples: samples.into(),
            rate,
            filter: None,
        }
    }
    fn rms(&self) -> i64 {
        let power: f32 = self.samples.iter().map(|x| x * x).sum();
        (1000. * (power / self.samples.len() as f32).sqrt()).round() as i64
    }

    // Topology-preserving state variable filter. Interpolate the control
    // signal over the block so moving a worksheet knob doesn't click.
    fn lowpass(&self, prior: &Value, hz: i64, resonance: i64) -> Self {
        let cutoff = (hz as f32).clamp(10., self.rate as f32 * 0.45);
        let history = match prior {
            Sound(block) if block.rate == self.rate => block.filter,
            _ => None,
        };
        let [mut u, mut v, start] = history.unwrap_or([0., 0., cutoff]);
        let k = 2. - resonance.clamp(0, 100) as f32 * 0.019;
        let mut out = Vec::with_capacity(self.samples.len());
        for (i, &x) in self.samples.iter().enumerate() {
            let f = start + (cutoff - start) * (i + 1) as f32 / self.samples.len() as f32;
            let g = (0.5 * TAU * f / self.rate as f32).tan();
            let band = (u + g * (x - v)) / (1. + g * (g + k));
            let low = v + g * band;
            u = 2. * band - u;
            v = 2. * low - v;
            out.push(low.clamp(-1., 1.));
        }
        Self {
            rate: self.rate,
            samples: out.into(),
            filter: Some([u, v, cutoff]),
        }
    }

    // Hann window -> radix-2 FFT -> peak dB in 64 logarithmic bands.
    fn spectrum(&self) -> Value {
        let n = self.samples.len().max(2).next_power_of_two();
        let mut a = vec![(0f32, 0f32); n];
        for (i, x) in self.samples.iter().enumerate() {
            let j = i.reverse_bits() >> (usize::BITS - n.trailing_zeros());
            a[j].0 = x * (0.5 - 0.5 * (TAU * i as f32 / self.samples.len() as f32).cos());
        }
        let mut size = 2;
        while size <= n {
            let (s, c) = (-TAU / size as f32).sin_cos();
            for chunk in a.chunks_exact_mut(size) {
                let (lo, hi) = chunk.split_at_mut(size / 2);
                let (mut r, mut j) = (1., 0.);
                for (left, right) in lo.iter_mut().zip(hi) {
                    let (re, im) = (r * right.0 - j * right.1, r * right.1 + j * right.0);
                    *right = (left.0 - re, left.1 - im);
                    *left = (left.0 + re, left.1 + im);
                    (r, j) = (r * c - j * s, j * c + r * s);
                }
            }
            size *= 2;
        }
        let mut peaks = [0f32; 64];
        for (i, &(r, j)) in a[..n / 2].iter().enumerate().skip(1) {
            let hz = i as f32 * self.rate as f32 / n as f32;
            let band = ((hz / 30.).log2() * 64. / (self.rate as f32 / 60.).log2()) as usize;
            if band < 64 {
                peaks[band] = peaks[band].max(r * r + j * j);
            }
        }
        Array(
            peaks
                .into_iter()
                .map(|p| {
                    let amplitude = 4. * p.sqrt() / self.samples.len() as f32;
                    Int((100. + 25. * amplitude.log10()).clamp(0., 100.) as i64)
                })
                .collect(),
        )
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Frame {
    pub width: usize,
    pub rgba: Arc<[u8]>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Style {
    Canvas(Vec<i32>),
    Surface(Box<Value>),
    Program(Box<[std::string::String; 3]>),
}

/// Each primitive operates on one immutable block. Routing, state, feedback
/// and the rendering convention are ordinary SheetLang programs.
pub fn intrinsic(name: &str, args: &[Value]) -> Value {
    match (name, args) {
        ("__sin", [Int(degrees)]) => {
            Int((1000. * (*degrees as f64).to_radians().sin()).round() as i64)
        }
        ("__paint", [v, Array(params)]) => {
            if let [String(kind), shape @ Closure { .. }] = params.as_slice() {
                if kind == "surface" {
                    return Painted(
                        Box::new(v.plain().clone()),
                        Style::Surface(Box::new(shape.clone())),
                    );
                }
            }
            if let [String(kind), String(source), String(css)] = params.as_slice() {
                if !matches!(kind.as_str(), "shader" | "html" | "react") {
                    return Error(format!("Unknown renderer: {kind}"));
                }
                let program = Box::new([kind.clone(), source.clone(), css.clone()]);
                return Painted(Box::new(v.plain().clone()), Style::Program(program));
            }
            let Some(style) = params
                .iter()
                .map(|v| match v {
                    Int(n) => Some(*n as i32),
                    _ => None,
                })
                .collect::<Option<Vec<_>>>()
            else {
                return Error("Render options must be integers".into());
            };
            Painted(Box::new(v.plain().clone()), Style::Canvas(style))
        }
        ("__shape", [Sound(x)]) => Array(vec![Int(x.samples.len() as i64), Int(x.rate.into())]),
        ("__shape", [Picture(x)]) => Array(vec![
            Int(x.width as i64),
            Int((x.rgba.len() / 4 / x.width) as i64),
        ]),
        ("__sample", [Sound(x), Int(i)]) => x
            .samples
            .get(*i as usize)
            .map(|s| Int((s * 32767.).round() as i64))
            .unwrap_or(Empty),
        ("__pixel", [Picture(x), Int(col), Int(row)]) => {
            if *col < 0
                || *row < 0
                || *col as usize >= x.width
                || *row as usize >= x.rgba.len() / 4 / x.width
            {
                return Empty;
            }
            let i = 4 * (*row as usize * x.width + *col as usize);
            Array(x.rgba[i..i + 4].iter().map(|v| Int((*v).into())).collect())
        }
        ("__rms", [Sound(x)]) => Int(x.rms()),
        ("__fft", [Sound(x)]) => x.spectrum(),
        ("__svf", [Sound(x), prior, Int(hz), Int(res)]) => Sound(x.lowpass(prior, *hz, *res)),
        ("__mix", [Sound(x), other, Int(dry), Int(wet)]) => {
            let (a, b) = (*dry as f32 / 100., *wet as f32 / 100.);
            let y = match other {
                Sound(y) if y.rate == x.rate && y.samples.len() == x.samples.len() => Some(y),
                _ => None,
            };
            let samples = x
                .samples
                .iter()
                .enumerate()
                .map(|(i, v)| (a * v + b * y.map_or(0., |s| s.samples[i])).clamp(-1., 1.))
                .collect();
            Sound(Signal {
                samples,
                rate: x.rate,
                filter: None,
            })
        }
        ("__composite", [Picture(x), Picture(y), Int(mode), Int(amount)])
            if x.width == y.width && x.rgba.len() == y.rgba.len() =>
        {
            let mut out = x.rgba.to_vec();
            let amount = (*amount).clamp(0, 255) as u16;
            for (dst, src) in out.chunks_exact_mut(4).zip(y.rgba.chunks_exact(4)) {
                for c in 0..3 {
                    dst[c] = match mode {
                        0 => (dst[c].abs_diff(src[c]) as u16 * amount).min(255) as u8,
                        _ => dst[c].max((src[c] as u16 * amount / 255) as u8),
                    };
                }
            }
            Picture(Frame {
                width: x.width,
                rgba: out.into(),
            })
        }
        ("__composite", [Picture(x), _, _, _]) => Picture(x.clone()),
        (_, [Empty, ..]) => Empty,
        _ => Error(format!("Invalid arguments for {name}")),
    }
}
