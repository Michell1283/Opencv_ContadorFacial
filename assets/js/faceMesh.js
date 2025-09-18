// =========================
// Contadores de gestos
// =========================
let eyeCount = 0, mouthCount = 0, browCount = 0;

// =========================
// Estados previos (evitan contar repetido mientras el gesto se mantiene)
// =========================
let prevEyesClosed = false, prevMouthOpen = false, prevBrowsRaised = false;

// =========================
// Línea base (baseline) para cejas: referencia de "reposo"
// =========================
let browBaseline = null;

// =========================
// Suavizado de señal de cejas con EMA (Exponential Moving Average)
// Un alpha mayor = más reactivo, menor = más estable
// =========================
let browEMA = null;
const BROW_EMA_ALPHA = 0.38; // sensibilidad del suavizado EMA

// =========================
// Estabilidad de cejas: número mínimo de frames consistentes para confirmar gesto
// =========================
let browStableFrames = 0;
const browMinFrames = 2; // frames mínimos para validar "cejas levantadas"

// =========================
// Cooldown de cejas tras parpadeo (evita falsos positivos por deformaciones rápidas)
// =========================
let browCooldown = 0;
const browCooldownFrames = 5;

// =========================
// Histéresis/umbrales relativos a baseline de cejas
// - UP/DOWN: porcentajes para activar y desactivar el estado
// - BASELINE_ADAPT: cuán rápido se ajusta la baseline cuando no hay gesto
// =========================
const RAISE_DELTA_UP = 0.08;
const RAISE_DELTA_DOWN = 0.05;
const BASELINE_ADAPT = 0.02;

// =========================
// Ventana corta + control de ruido para robustez en cejas
// - BUFFER_SIZE: ventana para mediana/MAD
// - NOISE_K: cuántas desviaciones (MAD) se requieren para considerar señal
// - MIN_ABS_DELTA: incremento mínimo absoluto respecto a baseline
// - WARMUP_FRAMES: frames neutrales antes de fijar baseline
// =========================
const BROW_BUFFER_SIZE   = 7;
const BROW_NOISE_K       = 2.2;
const BROW_MIN_ABS_DELTA = 0.006;
const BASELINE_WARMUP_FRAMES = 6;

// =========================
// Detector de pendiente (slope) para capturar impulsos rápidos de elevación
// - SLOPE_MIN_ABS: cambio mínimo entre frames
// - SLOPE_NOISE_K: factor de ruido aplicado a MAD
// - IMPULSE_OVERRIDE: margen extra para permitir conteo en cooldown si el impulso es claro
// =========================
const SLOPE_MIN_ABS   = 0.0028;
const SLOPE_NOISE_K   = 1.2;
const IMPULSE_OVERRIDE = 0.0035;

let browBuf = [];
let browWarmup = 0;
let prevBrowSmooth = null;
let riseFrames = 0;

// =========================
// Utilidades varias
// =========================
function pushAndTrim(arr, v, max) { arr.push(v); if (arr.length > max) arr.shift(); }
function median(a){ if(!a.length) return 0; const b=[...a].sort((x,y)=>x-y); const m=Math.floor(b.length/2); return b.length%2?b[m]:(b[m-1]+b[m])/2; }
function mad(a){ if(a.length<3) return 0; const m=median(a); const d=a.map(v=>Math.abs(v-m)); return 1.4826*median(d); }
function distance(a, b) { return Math.hypot(a.x - b.x, a.y - b.y); }

// =========================
// Métrica robusta de elevación de cejas:
// Distancia vertical ceja–ojo normalizada por IPD (distancia interpupilar)
// =========================
function browRaiseMetric(lm, ipd) {
  const leftEyeCenter  = { x: (lm[33].x + lm[133].x) / 2, y: (lm[33].y + lm[133].y) / 2 };
  const rightEyeCenter = { x: (lm[362].x + lm[263].x) / 2, y: (lm[362].y + lm[263].y) / 2 };
  const leftBrow  = lm[105];
  const rightBrow = lm[334];
  const leftDy  = (leftEyeCenter.y - leftBrow.y);
  const rightDy = (rightEyeCenter.y - rightBrow.y);
  return ((leftDy / (ipd || 1e-6)) + (rightDy / (ipd || 1e-6))) / 2;
}

// =========================
// Lógica principal de detección (ojos y boca sin cambios de lógica)
// =========================
function detectMovements(landmarks) {
  if (!landmarks || landmarks.length < 400) return;

  // ------- Parpadeo (sin cambios) -------
  const rightEyeDist = distance(landmarks[159], landmarks[145]);
  const leftEyeDist  = distance(landmarks[386], landmarks[374]);
  const eyesClosed   = rightEyeDist < 0.012 && leftEyeDist < 0.012;

  if (!prevEyesClosed && eyesClosed) {
    eyeCount++;
    browCooldown = browCooldownFrames; // activa cooldown para cejas
  }
  prevEyesClosed = eyesClosed;

  // ------- Boca (sin cambios) -------
  const mouthDist = distance(landmarks[13], landmarks[14]);
  const mouthOpen = mouthDist > 0.03;
  if (!prevMouthOpen && mouthOpen) mouthCount++;
  prevMouthOpen = mouthOpen;

  // ------- Cejas (detección robusta) -------
  const ipd = distance(landmarks[33], landmarks[263]); // distancia interpupilar
  const browRaw = browRaiseMetric(landmarks, ipd);    // señal cruda de elevación

  // Suavizado: combinación EMA + mediana para reducir ruido y outliers
  browEMA = (browEMA == null) ? browRaw : (BROW_EMA_ALPHA * browRaw + (1 - BROW_EMA_ALPHA) * browEMA);
  pushAndTrim(browBuf, browRaw, BROW_BUFFER_SIZE);
  const browMed   = median(browBuf);
  const browNoise = mad(browBuf);
  const browSmooth = (browEMA == null) ? browMed : 0.5 * browEMA + 0.5 * browMed;

  // Fijación de baseline durante un rostro “neutro” (sin ojos cerrados ni boca abierta)
  if (browBaseline == null && !eyesClosed && !mouthOpen) {
    browWarmup++;
    if (browWarmup >= BASELINE_WARMUP_FRAMES) {
      browBaseline = browSmooth;
    }
  }

  // Umbrales con histéresis y corrección por ruido + delta absoluto mínimo
  let browsRaisedCandidate = false;
  let upper = NaN, lower = NaN;
  if (browBaseline != null) {
    const upByPct   = browBaseline * (1 + RAISE_DELTA_UP);
    const downByPct = browBaseline * (1 + RAISE_DELTA_DOWN);
    const upByAbs   = browBaseline + BROW_MIN_ABS_DELTA;
    const downByAbs = browBaseline + Math.min(BROW_MIN_ABS_DELTA * 0.6, BROW_MIN_ABS_DELTA);
    const upByNoise   = browBaseline + BROW_NOISE_K * browNoise;
    const downByNoise = browBaseline + Math.max(0.4 * BROW_NOISE_K * browNoise, 0);

    upper = Math.max(upByPct, upByAbs, upByNoise);
    lower = Math.max(downByPct, downByAbs, downByNoise);

    // Si ya está “arriba”, usamos el umbral de desactivación (lower); si no, el de activación (upper)
    browsRaisedCandidate = prevBrowsRaised ? (browSmooth > lower) : (browSmooth > upper);
  }

  // Detector de pendiente: permite capturar impulsos rápidos cerca del umbral
  const slope = (prevBrowSmooth == null) ? 0 : (browSmooth - prevBrowSmooth);
  const slopeGate = Math.max(SLOPE_MIN_ABS, SLOPE_NOISE_K * browNoise);
  const nearUpper = (browBaseline != null && !Number.isNaN(upper)) ? (browSmooth > (upper - 0.002)) : false;
  const strongImpulse = slope > slopeGate;

  if (!prevBrowsRaised && (browsRaisedCandidate || (strongImpulse && nearUpper))) {
    riseFrames++;
  } else if (!browsRaisedCandidate) {
    riseFrames = 0;
  }

  // Cooldown por parpadeo: bloquea conteo salvo que haya impulso muy claro por encima del umbral+override
  let browsRaised = browsRaisedCandidate;
  if (browCooldown > 0) {
    if (!(strongImpulse && (browBaseline != null && !Number.isNaN(upper) && browSmooth > (upper + IMPULSE_OVERRIDE)))) {
      browsRaised = false;
    }
    browCooldown--;
  }

  // Confirmación del gesto: mínima estabilidad o impulso breve suficiente
  const impulseMinFrames = 1;
  const impulseOk = riseFrames >= impulseMinFrames;

  if (!eyesClosed && ((browsRaised && (browStableFrames + 1 >= browMinFrames)) || impulseOk)) {
    if (!prevBrowsRaised) {
      browCount++;
      prevBrowsRaised = true;
      riseFrames = 0;
    }
    browStableFrames = Math.min(browStableFrames + 1, 10);
  } else {
    if (!browsRaised) {
      browStableFrames = 0;
      prevBrowsRaised = false;
    }
  }

  // Adaptación lenta de la baseline cuando no hay gesto ni impulso
  if (!browsRaised && !browsRaisedCandidate && !strongImpulse && browBaseline != null) {
    browBaseline = browBaseline + BASELINE_ADAPT * (browSmooth - browBaseline);
  }

  prevBrowSmooth = browSmooth;

  // -------------------------
  // Actualización de la UI
  // -------------------------
  document.getElementById("eyeCount").innerText = eyeCount;
  document.getElementById("mouthCount").innerText = mouthCount;
  document.getElementById("browCount").innerText = browCount;
}
