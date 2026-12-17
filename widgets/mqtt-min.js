/* Cliente MQTT 3.1.1 mínimo sobre WebSocket — só o que a votação precisa:
   CONNECT, SUBSCRIBE (QoS 0), PUBLISH (QoS 0, com retain) e PINGREQ.
   Sem dependências externas. Publica em brokers públicos (sem login), então
   NÃO use para nada sensível: o tópico é a única "senha".
   Uso:
     var c = MQTTMini.connect({
       brokers: ['wss://broker.emqx.io:8084/mqtt', ...],
       clientId: 'bcds-abc123',
       onConnect: function () {},
       onMessage: function (topic, texto) {},
       onDown: function (url) {}
     });
     c.publish('bcds05/prob/xyz/sessao', '{"r":1}', true);
*/
(function (global) {
  'use strict';
  var enc = new TextEncoder(), dec = new TextDecoder();

  function varint(n) {
    var a = [];
    do { var b = n % 128; n = Math.floor(n / 128); if (n > 0) b |= 128; a.push(b); } while (n > 0);
    return new Uint8Array(a);
  }
  function str(s) {
    var b = enc.encode(s), o = new Uint8Array(2 + b.length);
    o[0] = b.length >> 8; o[1] = b.length & 255; o.set(b, 2); return o;
  }
  function cat(parts) {
    var t = 0, i; for (i = 0; i < parts.length; i++) t += parts[i].length;
    var o = new Uint8Array(t), p = 0;
    for (i = 0; i < parts.length; i++) { o.set(parts[i], p); p += parts[i].length; }
    return o;
  }

  function connect(opts) {
    var brokers = opts.brokers || [], idx = 0, ws = null, buf = new Uint8Array(0);
    var aberto = false, morto = false, queue = [], ping = null, retry = null;
    var cid = opts.clientId || ('bcds' + Math.random().toString(36).slice(2, 12));
    var ultimo = Date.now();

    function envia(tipo, corpo) {
      try { ws.send(cat([new Uint8Array([tipo]), varint(corpo.length), corpo])); } catch (e) {}
    }
    function agendar() {
      clearInterval(ping); clearTimeout(retry);
      if (morto) return;
      retry = setTimeout(tentar, 1200);
    }
    function tentar() {
      if (morto) return;
      var url = brokers[idx % brokers.length]; idx++;
      try { ws = new WebSocket(url, 'mqtt'); ws.binaryType = 'arraybuffer'; } catch (e) { agendar(); return; }
      ws.onopen = function () {
        var corpo = cat([str('MQTT'), new Uint8Array([4, 2, 0, 45]), str(cid)]);
        envia(0x10, corpo);
        buf = new Uint8Array(0);
      };
      ws.onmessage = function (ev) { recebe(new Uint8Array(ev.data)); };
      ws.onerror = function () {};
      ws.onclose = function () { aberto = false; if (opts.onDown) opts.onDown(url); agendar(); };
    }
    function recebe(dado) {
      ultimo = Date.now();
      var novo = new Uint8Array(buf.length + dado.length);
      novo.set(buf); novo.set(dado, buf.length); buf = novo;
      for (;;) {
        if (buf.length < 2) return;
        var mult = 1, rem = 0, i = 1, byte;
        do {
          if (i >= buf.length) return;
          byte = buf[i++]; rem += (byte & 127) * mult; mult *= 128;
          if (i > 5) { buf = new Uint8Array(0); return; }
        } while (byte & 128);
        if (buf.length < i + rem) return;
        var pkt = buf.subarray(0, i + rem);
        buf = buf.subarray(i + rem);
        trata(pkt, i);
      }
    }
    function trata(pkt, h) {
      var tipo = pkt[0] >> 4;
      if (tipo === 2) { // CONNACK
        if (pkt[h + 1] !== 0) { try { ws.close(); } catch (e) {} return; }
        aberto = true;
        var sub = cat([new Uint8Array([0, 1]), str(opts.topic), new Uint8Array([0])]);
        envia(0x82, sub);
        var pend = queue; queue = [];
        for (var k = 0; k < pend.length; k++) publica(pend[k]);
        clearInterval(ping);
        ping = setInterval(function () {
          envia(0xC0, new Uint8Array(0));
          if (Date.now() - ultimo > 90000) { try { ws.close(); } catch (e) {} }
        }, 25000);
        if (opts.onConnect) opts.onConnect();
      } else if (tipo === 3) { // PUBLISH QoS 0
        var n = (pkt[h] << 8) | pkt[h + 1];
        var topico = dec.decode(pkt.subarray(h + 2, h + 2 + n));
        var texto = dec.decode(pkt.subarray(h + 2 + n));
        if (opts.onMessage) opts.onMessage(topico, texto);
      }
    }
    function publica(p) {
      envia(p.retain ? 0x31 : 0x30, cat([str(p.topic), enc.encode(p.payload)]));
    }
    function publish(topic, payload, retain) {
      var p = { topic: topic, payload: payload, retain: !!retain };
      if (aberto) publica(p); else { if (queue.length < 200) queue.push(p); }
    }
    tentar();
    return {
      publish: publish,
      close: function () { morto = true; clearInterval(ping); clearTimeout(retry); try { ws.close(); } catch (e) {} },
      isOpen: function () { return aberto; }
    };
  }

  global.MQTTMini = { connect: connect };
})(typeof window !== 'undefined' ? window : globalThis);
