
#include <ESP8266WiFi.h>
#include <ESP8266HTTPClient.h>
#include <ESP8266WebServer.h>
#include <WiFiClientSecureBearSSL.h>
#include <time.h>
#include <sys/time.h>

// WiFi and API
const char* ssid = "Sylles - iPhone";
const char* password = "10081008";
const char* apiKey = "12367b493ef02a035848d674557234a39892f0713eb361c2807b8137571cfa2f";

const char publicKey[] = R"KEY(
-----BEGIN PUBLIC KEY-----
MIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8AMIIBCgKCAQEAtzSD1b5oK7uN1BYFYqKd
AJnF0jWE6OqcARefou3ff/vT2KgipwjlZGgZLU1W7AbSQeNT6qQqJvIphSD2snR9
y2WlWPYBgvc0t+WGds8PMYQalddmrzmLlSyb2PrZcBLA3Qhuydxx1WnWsjtsmbHQ
Tuo0o3tomjmz7IvmpFEEdTr7KD6CG4jiT+WQJIQw7Jak79lpsjZY2o0ks4I0rSkC
+IXNGBV/veKZcsu7YYZS2haGsasLCiBdpS/EO8x+EgOK9bQzsvkOvUT6AQGF+IUS
uARGEr7lkCDZHkyoOv/2vvdOXeEd64MrG/Si7Lh49xpD20PgTVL7vd3GDDFGbtjk
FQIDAQAB
-----END PUBLIC KEY-----
)KEY";

// Sensor pins
const int trigPin = D5;
const int echoPin = D6;

// Webserver
ESP8266WebServer server(80);

// Recording
bool recording = false;
unsigned long lastSample = 0;
const unsigned long sampleInterval = 100;

unsigned long measurementCount = 0;
unsigned long failedCount = 0;

float lastDistance = -1;

// Session
String sessionId = "";

// People counter
unsigned long peopleCount = 0;

bool personDetected = false;
bool readyToCount = false;

float threshold = 150.0;
const float hysteresis = 10.0;

// Graph storage
const int maxPoints = 120;

float distances[maxPoints];
unsigned long timestamps[maxPoints];

int pointCount = 0;
int nextPoint = 0;

unsigned long startTime = 0;


// Synchronize clock
void syncClock() {

  configTime(0, 0,
             "pool.ntp.org",
             "time.google.com");

  Serial.println("Synchronizing clock...");

  while (time(nullptr) < 1700000000) {
    delay(500);
    Serial.print(".");
  }

  Serial.println("\nClock synchronized");
}


// Generate Unix timestamp in milliseconds
String getTimestamp() {

  struct timeval tv;
  gettimeofday(&tv, nullptr);

  char buffer[24];

  uint64_t timestamp =
    (uint64_t)tv.tv_sec * 1000
    + tv.tv_usec / 1000;

  snprintf(buffer, sizeof(buffer), "%llu",
           (unsigned long long)timestamp);

  return String(buffer);
}


// Measure distance
float measureDistance() {

  digitalWrite(trigPin, LOW);
  delayMicroseconds(2);

  digitalWrite(trigPin, HIGH);
  delayMicroseconds(10);
  digitalWrite(trigPin, LOW);

  unsigned long duration =
    pulseIn(echoPin, HIGH, 30000);

  if (duration == 0) {
    return -1;
  }

  return duration * 0.0343 / 2.0;
}


// Count people
void countPeople(float distance) {

  // Ignore invalid measurements
  if (distance < 2 || distance > 400) {
    return;
  }

  // Passage is clear
  if (distance >= threshold + hysteresis) {

    personDetected = false;
    readyToCount = true;

  }

  // Person enters detection area
  if (distance < threshold) {

    if (readyToCount && !personDetected) {

      peopleCount++;

      Serial.print("People counted: ");
      Serial.println(peopleCount);

    }

    personDetected = true;
    readyToCount = false;

  }
}


// Send measurement and people count to R API
void sendDistance(float distance, String timestamp) {

  if (WiFi.status() != WL_CONNECTED) {

    failedCount++;
    Serial.println("WiFi disconnected");

    return;
  }

  static BearSSL::PublicKey key(publicKey);

  BearSSL::WiFiClientSecure client;
  client.setKnownKey(&key);

  HTTPClient http;
  http.setTimeout(3000);

  String url = "https://16.16.160.65/measurement";

  url += "?distance_cm=";
  url += String(distance, 2);

  url += "&sensor_id=";
  url += ESP.getChipId();

  url += "&measured_at=";
  url += timestamp;

  url += "&person_detected=";
  url += String(personDetected ? 1 : 0);

  url += "&person_count=";
  url += String(peopleCount);

  url += "&threshold_cm=";
  url += String(threshold, 1);

  url += "&session_id=";
  url += sessionId;

  if (!http.begin(client, url)) {

    failedCount++;
    Serial.println("Connection failed");

    return;
  }

  http.addHeader("X-API-Key", apiKey);

  int response = http.GET();

  Serial.print("HTTP response: ");
  Serial.println(response);

  if (response == 200) {

    measurementCount++;

    Serial.println("Saved to MySQL");

  } else {

    failedCount++;

    Serial.println("Upload failed");

  }

  http.end();
}


// Store measurement for live graph
void saveGraphPoint(float distance) {

  distances[nextPoint] = distance;

  timestamps[nextPoint] =
    millis() - startTime;

  nextPoint = (nextPoint + 1) % maxPoints;

  if (pointCount < maxPoints) {
    pointCount++;
  }
}


// Send live data to browser
void sendLiveData() {

  String json;
  json.reserve(6500);

  json = "{\"recording\":";
  json += recording ? "true" : "false";

  json += ",\"people\":";
  json += String(peopleCount);

  json += ",\"personDetected\":";
  json += personDetected ? "true" : "false";

  json += ",\"count\":";
  json += String(measurementCount);

  json += ",\"failed\":";
  json += String(failedCount);

  json += ",\"lastDistance\":";
  json += String(lastDistance, 2);

  json += ",\"threshold\":";
  json += String(threshold, 1);

  json += ",\"sensorId\":";
  json += String(ESP.getChipId());

  json += ",\"sessionId\":\"";
  json += sessionId;
  json += "\"";

  json += ",\"points\":[";

  int first =
    (nextPoint - pointCount + maxPoints)
    % maxPoints;

  for (int i = 0; i < pointCount; i++) {

    int index = (first + i) % maxPoints;

    if (i > 0) {
      json += ",";
    }

    json += "{\"time\":";
    json += String(timestamps[index] / 1000.0, 3);

    json += ",\"distance\":";
    json += String(distances[index], 2);

    json += "}";
  }

  json += "]}";

  server.sendHeader("Cache-Control", "no-store");

  server.send(200, "application/json", json);
}


// HTML dashboard
const char webpage[] PROGMEM = R"HTML(

<!DOCTYPE html>
<html lang="en">

<head>

<meta charset="UTF-8">

<meta name="viewport"
      content="width=device-width, initial-scale=1">

<title>People Counter</title>

<style>

* {
  box-sizing: border-box;
}

body {
  font-family: Arial, sans-serif;
  background: #f3f5f8;
  color: #172033;
  max-width: 1150px;
  margin: 30px auto;
  padding: 20px;
}

h1 {
  margin-bottom: 5px;
  font-size: 32px;
}

.subtitle {
  color: #64748b;
  margin-bottom: 25px;
}

.panel {
  background: white;
  padding: 24px;
  border-radius: 12px;
  margin-bottom: 20px;
  box-shadow: 0 2px 8px #0000000d;
}

.counter {
  text-align: center;
  padding: 25px;
}

.counter-number {
  font-size: 100px;
  font-weight: bold;
  color: #172033;
  margin: 10px 0;
}

.label {
  color: #64748b;
  font-size: 15px;
}

.metrics {
  display: grid;
  grid-template-columns:
    repeat(auto-fit, minmax(180px, 1fr));
  gap: 15px;
}

.metric {
  background: #f8fafc;
  border: 1px solid #e2e8f0;
  padding: 18px;
  border-radius: 8px;
}

.value {
  font-size: 27px;
  font-weight: bold;
  margin-top: 10px;
}

button {
  padding: 14px 22px;
  margin: 8px 5px 0 0;
  border: none;
  border-radius: 6px;
  color: white;
  font-size: 16px;
  cursor: pointer;
}

.start {
  background: #15803d;
}

.stop {
  background: #b91c1c;
}

.reset {
  background: #475569;
}

.apply {
  background: #2563eb;
}

input[type=range] {
  width: 100%;
  margin: 20px 0;
}

canvas {
  width: 100%;
  height: auto;
}

.status-line {
  display: flex;
  justify-content: space-between;
  flex-wrap: wrap;
  gap: 10px;
}

.legend {
  display: flex;
  flex-wrap: wrap;
  gap: 20px;
  font-size: 14px;
}

.legend-distance {
  color: #2563eb;
}

.legend-threshold {
  color: #d97706;
}

#connection {
  color: #64748b;
  font-size: 14px;
}

.session {
  font-size: 13px;
  color: #64748b;
  overflow-wrap: anywhere;
}

</style>

</head>

<body>

<h1>People Counter</h1>

<p class="subtitle">
  HC-SR04 | ESP8266 | AWS | R API | MySQL
</p>

<div class="panel">

  <div class="status-line">

    <div>
      Status: <strong id="status">Stopped</strong>
    </div>

    <div>
      Sensor ID: <strong id="sensorId">--</strong>
    </div>

  </div>

  <p id="connection">Connecting to sensor...</p>

  <p class="session">
    Session ID: <span id="sessionId">--</span>
  </p>

  <div class="counter">

    <div class="label">
      TOTAL PEOPLE COUNTED
    </div>

    <div class="counter-number" id="people">0</div>

    <div class="label">
      Registered passages
    </div>

  </div>

  <div class="metrics">

    <div class="metric">
      <div class="label">Current distance</div>
      <div class="value" id="distance">--</div>
    </div>

    <div class="metric">
      <div class="label">Saved measurements</div>
      <div class="value" id="count">0</div>
    </div>

    <div class="metric">
      <div class="label">Failed uploads</div>
      <div class="value" id="failed">0</div>
    </div>

    <div class="metric">
      <div class="label">Detection threshold</div>
      <div class="value" id="thresholdValue">150 cm</div>
    </div>

    <div class="metric">
      <div class="label">Person detected</div>
      <div class="value" id="detected">No</div>
    </div>

  </div>

  <br>

  <button class="start" onclick="control('start')">
    Start recording
  </button>

  <button class="stop" onclick="control('stop')">
    Stop recording
  </button>

  <button class="reset" onclick="resetCounter()">
    Reset counter
  </button>

</div>

<div class="panel">

  <h2>Live distance measurements</h2>

  <canvas id="chart" width="1000" height="420">
  </canvas>

  <div class="legend">

    <span class="legend-distance">
      Distance measurements
    </span>

    <span class="legend-threshold">
      Detection threshold
    </span>

  </div>

  <p class="label">
    Latest 120 measurements
  </p>

</div>

<div class="panel">

  <h2>Detection settings</h2>

  <p>
    Adjust the threshold to match
    the width of the passage.
  </p>

  <strong id="sliderValue">150 cm</strong>

  <input
    type="range"
    id="thresholdSlider"
    min="20"
    max="390"
    step="5"
    value="150"
    oninput="showThreshold()"
  >

  <button class="apply" onclick="applyThreshold()">
    Apply threshold
  </button>

  <p class="label">
    Stop recording before changing the threshold
    or resetting the counter.
  </p>

  <p class="label">
    Each recording creates a new session.
    Existing MySQL data is preserved.
  </p>

</div>

<script>

let updating = false;
let settingsLoaded = false;


async function control(action) {

  try {

    const response = await fetch('/' + action, {
      method: 'POST'
    });

    if (!response.ok) {

      alert(await response.text());

      return;
    }

    await update();

  } catch (error) {

    document.getElementById('connection').textContent =
      'Connection failed';

  }

}


function resetCounter() {

  if (confirm('Reset displayed counter?')) {

    control('reset');

  }

}


function showThreshold() {

  const value =
    document.getElementById('thresholdSlider').value;

  document.getElementById('sliderValue').textContent =
    value + ' cm';

}


async function applyThreshold() {

  const value =
    document.getElementById('thresholdSlider').value;

  try {

    const response = await fetch(
      '/threshold?value=' + value,
      {method: 'POST'}
    );

    if (!response.ok) {

      alert(await response.text());

      return;
    }

    await update();

  } catch (error) {

    alert('Connection failed');

  }

}


function drawGraph(points, threshold) {

  const canvas = document.getElementById('chart');
  const ctx = canvas.getContext('2d');

  const w = canvas.width;
  const h = canvas.height;

  const left = 75;
  const right = 25;
  const top = 25;
  const bottom = 65;

  const plotWidth = w - left - right;
  const plotHeight = h - top - bottom;

  ctx.clearRect(0, 0, w, h);

  const maxY = 400;

  const minTime = points.length
    ? points[0].time : 0;

  const maxTime = points.length
    ? Math.max(
        minTime + 1,
        points[points.length - 1].time
      )
    : 60;

  ctx.font = '14px Arial';


  // Horizontal grid
  for (let y = 0; y <= 400; y += 50) {

    const py = top + plotHeight -
      (y / maxY) * plotHeight;

    ctx.strokeStyle = '#e2e8f0';
    ctx.lineWidth = 1;

    ctx.beginPath();
    ctx.moveTo(left, py);
    ctx.lineTo(w - right, py);
    ctx.stroke();

    ctx.fillStyle = '#475569';
    ctx.textAlign = 'right';
    ctx.fillText(y, left - 12, py + 4);

  }


  // X-axis
  for (let i = 0; i <= 5; i++) {

    const t = minTime +
      (maxTime - minTime) * i / 5;

    const px = left + plotWidth * i / 5;

    ctx.fillStyle = '#475569';
    ctx.textAlign = 'center';

    ctx.fillText(
      t.toFixed(1),
      px,
      h - bottom + 22
    );

  }


  // Axis titles
  ctx.fillStyle = '#172033';
  ctx.textAlign = 'center';

  ctx.fillText(
    'Time (seconds)',
    w / 2,
    h - 12
  );

  ctx.save();
  ctx.translate(18, h / 2);
  ctx.rotate(-Math.PI / 2);
  ctx.fillText('Distance (cm)', 0, 0);
  ctx.restore();


  // Threshold line
  const thresholdY = top + plotHeight -
    threshold / maxY * plotHeight;

  ctx.strokeStyle = '#d97706';
  ctx.lineWidth = 2;

  ctx.setLineDash([8, 5]);

  ctx.beginPath();
  ctx.moveTo(left, thresholdY);
  ctx.lineTo(w - right, thresholdY);
  ctx.stroke();

  ctx.setLineDash([]);

  ctx.fillStyle = '#d97706';
  ctx.textAlign = 'right';

  ctx.fillText(
    'Threshold: ' + threshold + ' cm',
    w - right,
    thresholdY - 8
  );


  // Distance line
  ctx.strokeStyle = '#2563eb';
  ctx.lineWidth = 2.5;
  ctx.beginPath();

  let started = false;

  points.forEach(point => {

    if (point.distance < 2 ||
        point.distance > 400) {

      started = false;

      return;
    }

    const x = left +
      (point.time - minTime) /
      (maxTime - minTime) * plotWidth;

    const y = top + plotHeight -
      point.distance / maxY * plotHeight;

    if (!started) {

      ctx.moveTo(x, y);
      started = true;

    } else {

      ctx.lineTo(x, y);

    }

  });

  ctx.stroke();


  // Measurement points
  points.forEach(point => {

    if (point.distance < 2 ||
        point.distance > 400) {

      return;
    }

    const x = left +
      (point.time - minTime) /
      (maxTime - minTime) * plotWidth;

    const y = top + plotHeight -
      point.distance / maxY * plotHeight;

    ctx.fillStyle =
      point.distance < threshold
      ? '#dc2626'
      : '#2563eb';

    ctx.beginPath();

    ctx.arc(x, y, 3.5, 0, Math.PI * 2);

    ctx.fill();

  });

}


// Update dashboard
async function update() {

  if (updating) return;

  updating = true;

  try {

    const response = await fetch('/data', {
      cache: 'no-store'
    });

    if (!response.ok) {
      throw new Error('Request failed');
    }

    const data = await response.json();

    const status =
      document.getElementById('status');

    status.textContent =
      data.recording ? 'Recording' : 'Stopped';

    status.style.color =
      data.recording ? '#15803d' : '#64748b';

    document.getElementById('connection').textContent =
      'Connected to sensor';

    document.getElementById('sensorId').textContent =
      data.sensorId;

    document.getElementById('sessionId').textContent =
      data.sessionId || '--';

    document.getElementById('people').textContent =
      data.people;

    document.getElementById('count').textContent =
      data.count;

    document.getElementById('failed').textContent =
      data.failed;

    document.getElementById('detected').textContent =
      data.personDetected ? 'Yes' : 'No';

    document.getElementById('detected').style.color =
      data.personDetected ? '#dc2626' : '#15803d';

    document.getElementById('thresholdValue').textContent =
      data.threshold + ' cm';

    document.getElementById('distance').textContent =
      data.points.length === 0
      ? '--'
      : data.lastDistance < 2 || data.lastDistance > 400
      ? 'Invalid'
      : data.lastDistance.toFixed(2) + ' cm';

    if (!settingsLoaded) {

      document.getElementById('thresholdSlider').value =
        data.threshold;

      showThreshold();

      settingsLoaded = true;

    }

    drawGraph(data.points, data.threshold);

  } catch (error) {

    document.getElementById('connection').textContent =
      'Connection interrupted';

  } finally {

    updating = false;

  }

}


update();

setInterval(update, 1000);

</script>

</body>
</html>

)HTML";


// Setup
void setup() {

  Serial.begin(115200);

  pinMode(trigPin, OUTPUT);
  pinMode(echoPin, INPUT);

  WiFi.mode(WIFI_STA);
  WiFi.begin(ssid, password);
  WiFi.setAutoReconnect(true);

  while (WiFi.status() != WL_CONNECTED) {

    delay(500);
    Serial.print(".");

  }

  Serial.println("\nConnected!");

  syncClock();


  // Main webpage
  server.on("/", HTTP_GET, []() {

    server.send_P(200, "text/html", webpage);

  });


  // Live JSON data
  server.on("/data", HTTP_GET, sendLiveData);


  // Start recording
  server.on("/start", HTTP_POST, []() {

    if (!recording) {

      sessionId = getTimestamp();

      peopleCount = 0;
      measurementCount = 0;
      failedCount = 0;

      personDetected = false;
      readyToCount = false;

      pointCount = 0;
      nextPoint = 0;

      lastDistance = -1;

      startTime = millis();
      lastSample = millis();

      recording = true;

      Serial.println("Recording started");

      Serial.print("Session ID: ");
      Serial.println(sessionId);

    }

    server.send(200, "text/plain", "OK");

  });


  // Stop recording
  server.on("/stop", HTTP_POST, []() {

    recording = false;

    Serial.println("Recording stopped");

    Serial.print("Session ID: ");
    Serial.println(sessionId);

    Serial.print("Total people counted: ");
    Serial.println(peopleCount);

    Serial.print("Saved measurements: ");
    Serial.println(measurementCount);

    Serial.print("Failed uploads: ");
    Serial.println(failedCount);

    server.send(200, "text/plain", "OK");

  });


  // Reset people counter
  server.on("/reset", HTTP_POST, []() {

    if (recording) {

      server.send(
        409,
        "text/plain",
        "Stop recording before resetting the counter"
      );

      return;

    }

    peopleCount = 0;

    personDetected = false;
    readyToCount = false;

    Serial.println("Counter reset");

    server.send(200, "text/plain", "OK");

  });


  // Adjust detection threshold
  server.on("/threshold", HTTP_POST, []() {

    if (recording) {

      server.send(
        409,
        "text/plain",
        "Stop recording before changing threshold"
      );

      return;

    }

    if (server.hasArg("value")) {

      float value =
        server.arg("value").toFloat();

      if (value >= 20 && value <= 390) {

        threshold = value;

        personDetected = false;
        readyToCount = false;

        Serial.print("Threshold: ");
        Serial.println(threshold);

        server.send(200, "text/plain", "OK");

        return;

      }

    }

    server.send(
      400,
      "text/plain",
      "Invalid threshold"
    );

  });


  server.begin();

  Serial.print("Open in browser: http://");
  Serial.println(WiFi.localIP());

  Serial.println("Ready. Waiting for Start.");

}


// Main loop
void loop() {

  server.handleClient();

  if (recording &&
      millis() - lastSample >= sampleInterval) {

    lastSample = millis();

    float distance = measureDistance();

    lastDistance = distance;

    String timestamp = getTimestamp();

    countPeople(distance);

    saveGraphPoint(distance);

    Serial.print("Distance: ");
    Serial.println(distance);

    Serial.print("Person detected: ");
    Serial.println(personDetected ? 1 : 0);

    Serial.print("People count: ");
    Serial.println(peopleCount);

    sendDistance(distance, timestamp);

  }

}
