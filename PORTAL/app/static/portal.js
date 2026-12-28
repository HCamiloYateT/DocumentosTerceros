(() => {
  'use strict';

  const MAX_FILE_SIZE = 15 * 1024 * 1024;
  const REQUEST_PATTERN = /^SOL-[0-9]{4}-[0-9]{6}$/;
  const $ = id => document.getElementById(id);
  const params = new URLSearchParams(window.location.search);
  const requestCode = (params.get('solicitud') || '').trim().toUpperCase();
  const previewMode = params.get('vista') === 'previa';
  let sessionToken = sessionStorage.getItem(`documentos:${requestCode}`) || '';
  let requestData = null;
  let activeFormCode = '';
  let resendTimer = null;
  const selectedFiles = new Map();
  const signatureStrokes = [];
  let signatureContext = null;
  let activeSignatureStroke = null;
  let activePdfUrl = '';
  let notificationTimer = null;

  class ApiError extends Error {
    constructor(message, status) {
      super(message);
      this.status = status;
    }
  }

  const setStatus = (id, message, state = '') => {
    const element = $(id);
    element.textContent = message;
    if (state) element.dataset.state = state;
    else delete element.dataset.state;
  };

  const notify = (title, message, state = 'error') => {
    const notification = $('portal-notification');
    clearTimeout(notificationTimer);
    $('portal-notification-title').textContent = title;
    $('portal-notification-message').textContent = message;
    notification.dataset.state = state;
    $('portal-notification-list').hidden = true;
    notification.hidden = false;
    notificationTimer = window.setTimeout(() => {
      notification.hidden = true;
    }, 7000);
  };

  const pendingItems = () => [
    ...(requestData ? requestData.requisitos : []).map(item => [item.nombre, item.estado === 'COMPLETADO']),
    ['Firma del representante', signatureStrokes.length > 0],
    ['Declaración de veracidad', $('signature-acceptance').checked]
  ];

  const showChecklist = () => {
    const items = pendingItems();
    notify('Solicitud incompleta', 'Complete los puntos pendientes antes de guardar:');
    // El checklist permanece abierto hasta que se complete o se cierre
    clearTimeout(notificationTimer);
    $('portal-notification-list').replaceChildren(...items.map(([name, done]) => {
      const item = document.createElement('li');
      item.dataset.done = done;
      item.textContent = name;
      const state = document.createElement('span');
      state.className = 'sr-only';
      state.textContent = done ? ' (completo)' : ' (pendiente)';
      item.append(state);
      return item;
    }));
    $('portal-notification-list').hidden = false;
  };

  const refreshChecklist = () => {
    if ($('portal-notification').hidden || $('portal-notification-list').hidden) return;
    if (pendingItems().every(([, done]) => done)) $('portal-notification').hidden = true;
    else showChecklist();
  };

  const showCompletion = () => {
    sessionToken = '';
    sessionStorage.removeItem(`documentos:${requestCode}`);
    localStorage.setItem(`documentos:finalizada:${requestCode}`, '1');
    $('access-panel').hidden = true;
    $('request-panel').hidden = true;
    $('completion-code').textContent = requestCode;
    $('completion-panel').hidden = false;
  };

  const api = async (path, options = {}) => {
    const headers = new Headers(options.headers || {});
    if (sessionToken) headers.set('Authorization', `Bearer ${sessionToken}`);
    if (options.body && !(options.body instanceof FormData)) headers.set('Content-Type', 'application/json');
    const response = await fetch(`./api/${path}`, {...options, headers, credentials: 'same-origin'});
    const data = await response.json().catch(() => ({}));
    if (!response.ok) throw new ApiError(data.detail || 'No fue posible completar la operación.', response.status);
    return data;
  };

  const startResendTimer = seconds => {
    let remaining = seconds;
    const button = $('resend-otp');
    clearInterval(resendTimer);
    button.disabled = true;
    button.textContent = `Reenviar código (${remaining}s)`;
    resendTimer = window.setInterval(() => {
      remaining -= 1;
      button.textContent = remaining > 0 ? `Reenviar código (${remaining}s)` : 'Reenviar código';
      if (remaining <= 0) {
        clearInterval(resendTimer);
        button.disabled = false;
      }
    }, 1000);
  };

  const requestOtp = async () => {
    if (!REQUEST_PATTERN.test(requestCode)) return;
    $('request-otp').disabled = true;
    setStatus('access-status', 'Enviando código de verificación…');
    try {
      const result = await api('acceso/otp/solicitar', {
        method: 'POST', body: JSON.stringify({solicitud: requestCode})
      });
      $('otp-form').hidden = false;
      $('otp-code').focus();
      setStatus('access-status', result.message || 'Código enviado al correo registrado.', 'success');
      startResendTimer(result.retry_after_seconds || 60);
    } catch (error) {
      if (error.status === 410) {
        showCompletion();
        return;
      }
      setStatus('access-status', error.message, 'error');
    } finally {
      $('request-otp').disabled = false;
    }
  };

  const verifyOtp = async event => {
    event.preventDefault();
    const code = $('otp-code').value.replace(/\D/g, '');
    if (code.length !== 6) {
      setStatus('access-status', 'Ingrese el código de seis dígitos.', 'error');
      return;
    }
    setStatus('access-status', 'Validando código…');
    try {
      const result = await api('acceso/otp/verificar', {
        method: 'POST', body: JSON.stringify({solicitud: requestCode, codigo: code})
      });
      sessionToken = result.session_token;
      sessionStorage.setItem(`documentos:${requestCode}`, sessionToken);
      await loadRequest();
    } catch (error) {
      if (error.status === 410) {
        showCompletion();
        return;
      }
      setStatus('access-status', error.message, 'error');
    }
  };

  const formatDate = value => {
    if (!value) return '—';
    return new Intl.DateTimeFormat('es-CO', {
      timeZone: 'America/Bogota', day: '2-digit', month: '2-digit', year: 'numeric',
      hour: '2-digit', minute: '2-digit', second: '2-digit', hour12: false
    }).format(new Date(value));
  };

  const renderFormRequirements = requirements => {
    const list = $('form-list');
    list.textContent = '';
    requirements.forEach((requirement, index) => {
      if (requirement.tipo !== 'FORMULARIO' && !requirement.codigo.startsWith('FORM_')) return;
      const article = document.createElement('article');
      article.className = 'form-item';
      article.dataset.requirement = requirement.codigo;

      const number = document.createElement('div');
      number.className = 'step-number';
      number.setAttribute('aria-hidden', 'true');
      number.textContent = String(index + 1).padStart(2, '0');

      const copy = document.createElement('div');
      copy.className = 'form-copy';
      const titleLine = document.createElement('div');
      titleLine.className = 'form-title-line';
      const title = document.createElement('h3');
      title.textContent = requirement.nombre || requirement.codigo;
      const badge = document.createElement('span');
      badge.className = 'badge';
      titleLine.append(title, badge);
      const description = document.createElement('p');
      description.textContent = 'Revise la información solicitada y guarde el formulario.';
      copy.append(titleLine, description);

      const button = document.createElement('button');
      button.className = 'button button-primary';
      button.type = 'button';
      button.dataset.openForm = requirement.codigo;
      button.textContent = requirement.estado === 'COMPLETADO' ? 'Revisar formulario' : 'Diligenciar formulario';

      article.append(number, copy, button);
      list.append(article);
    });
  };

  const updateRequirement = requirement => {
    const card = document.querySelector(`[data-requirement="${requirement.codigo}"]`);
    if (!card) return;
    const badge = card.querySelector('.badge');
    const complete = requirement.estado === 'COMPLETADO';
    badge.textContent = complete ? 'Completo' : 'Pendiente';
    badge.dataset.state = complete ? 'complete' : 'pending';
    const validity = card.querySelector('[data-document-validity]');
    if (validity) {
      validity.textContent = requirement.vigencia_dias
        ? `Se acepta con máximo ${requirement.vigencia_dias} días de expedido.`
        : '';
    }
    // Un archivo en proceso conserva su propio mensaje de validación
    if (requirement.tipo === 'DOCUMENTO' && !selectedFiles.has(requirement.codigo)) {
      const hasCount = requirement.administradores !== null && requirement.administradores !== undefined &&
        requirement.administradores !== '';
      const count = hasCount ? Number(requirement.administradores) : NaN;
      const message = complete
        ? `Cargado correctamente${Number.isFinite(count) ? ` · ${readingSummary(count)}` : '.'}`
        : '';
      setDocumentStatus(requirement.codigo, message, complete ? 'success' : '');
    }
  };

  const readingSummary = count => count
    ? `${count} administrador(es) detectado(s).`
    : 'Persona natural sin representantes.';

  const setDocumentStatus = (code, message, state = '') => {
    const status = document.querySelector(`[data-document-status="${code}"]`);
    if (!status) return;
    status.textContent = message;
    if (state) status.dataset.state = state;
    else delete status.dataset.state;
  };

  const renderRequest = data => {
    requestData = data;
    $('request-code').textContent = data.codigo_solicitud;
    $('header-request').textContent = data.codigo_solicitud;
    $('header-user').textContent = data.tercero.nombre_razon_social;
    $('third-party-name').textContent = data.tercero.nombre_razon_social;
    $('third-party-id').textContent = `${data.tercero.tipo_identificacion} ${data.tercero.numero_identificacion}`;
    $('request-expiry').textContent = formatDate(data.vence_en);
    const requestedCodes = new Set(data.requisitos.map(item => item.codigo));
    renderFormRequirements(data.requisitos);
    document.querySelectorAll('[data-requirement]').forEach(card => {
      card.hidden = !requestedCodes.has(card.dataset.requirement);
    });
    data.requisitos.forEach(updateRequirement);
    const total = data.requisitos.length;
    const complete = data.requisitos.filter(item => item.estado === 'COMPLETADO').length;
    const percentage = total ? Math.round(100 * complete / total) : 0;
    $('progress-label').textContent = `${complete} de ${total} completos`;
    $('progress-bar').value = percentage;
    $('progress-bar').textContent = `${percentage}%`;
    $('submit-request').disabled = !total;
    $('access-panel').hidden = true;
    $('request-panel').hidden = false;
    window.requestAnimationFrame(resizeSignatureCanvas);
    refreshChecklist();
  };

  const loadRequest = async () => {
    try {
      const data = await api(`solicitudes/${encodeURIComponent(requestCode)}`);
      renderRequest(data);
    } catch (error) {
      if (error.status === 410) {
        showCompletion();
        return;
      }
      sessionToken = '';
      sessionStorage.removeItem(`documentos:${requestCode}`);
      $('access-panel').hidden = false;
      $('request-panel').hidden = true;
      setStatus('access-status', error.message, 'error');
    }
  };

  const setSelectedFile = (code, file) => {
    const input = document.querySelector(`[data-file="${code}"]`);
    const label = document.querySelector(`[data-file-name="${code}"]`);
    const button = document.querySelector(`[data-upload="${code}"]`);
    const clear = document.querySelector(`[data-clear-file="${code}"]`);
    button.disabled = true;
    selectedFiles.delete(code);
    // Permite volver a elegir el mismo archivo después de un error
    input.value = '';
    if (!file) {
      label.textContent = 'Ningún archivo seleccionado';
      clear.hidden = true;
      setDocumentStatus(code, '');
      return;
    }
    if (file.type !== 'application/pdf' || !file.name.toLowerCase().endsWith('.pdf')) {
      label.textContent = 'Seleccione un archivo PDF válido.';
      clear.hidden = true;
      setDocumentStatus(code, 'El archivo seleccionado no es un PDF válido.', 'error');
      return;
    }
    if (file.size > MAX_FILE_SIZE) {
      label.textContent = 'El archivo supera el límite de 15 MB.';
      clear.hidden = true;
      setDocumentStatus(code, 'El archivo supera el límite permitido.', 'error');
      return;
    }
    selectedFiles.set(code, file);
    label.textContent = file.name;
    clear.hidden = false;
    validateFile(code, file);
  };

  const documentBody = file => {
    const body = new FormData();
    body.append('archivo', file, file.name);
    return body;
  };

  const validateFile = async (code, file) => {
    const button = document.querySelector(`[data-upload="${code}"]`);
    if (previewMode) {
      button.disabled = false;
      setDocumentStatus(code, 'Vista previa: el documento no fue enviado a validación.');
      return;
    }
    setDocumentStatus(code, 'Validando documento…');
    try {
      const result = await api(`solicitudes/${encodeURIComponent(requestCode)}/requisitos/${code}/validar`, {
        method: 'POST', body: documentBody(file)
      });
      // Se ignora la respuesta si el archivo se cambió o se quitó durante la validación
      if (selectedFiles.get(code) !== file) return;
      button.disabled = false;
      const count = Number(result.administradores || 0);
      setDocumentStatus(code, `Documento válido · ${readingSummary(count)} Pulse Adjuntar.`, 'success');
    } catch (error) {
      if (selectedFiles.get(code) === file) setDocumentStatus(code, error.message, 'error');
    }
  };

  const selectFile = event => {
    const input = event.currentTarget;
    setSelectedFile(input.dataset.file, input.files[0]);
  };

  const dropFile = event => {
    event.preventDefault();
    const dropzone = event.currentTarget;
    delete dropzone.dataset.dragging;
    setSelectedFile(dropzone.dataset.dropzone, event.dataTransfer.files[0]);
  };

  const uploadFile = async event => {
    const button = event.currentTarget;
    const code = button.dataset.upload;
    const file = selectedFiles.get(code);
    if (!file) return;
    if (previewMode) {
      setStatus('request-status', 'Vista previa: el archivo seleccionado no fue enviado ni almacenado.', 'success');
      return;
    }
    button.disabled = true;
    setStatus('request-status', '');
    setDocumentStatus(code, `Adjuntando ${file.name}…`);
    try {
      const result = await api(`solicitudes/${encodeURIComponent(requestCode)}/requisitos/${code}/archivo`, {
        method: 'POST', body: documentBody(file)
      });
      if (selectedFiles.get(code) === file) selectedFiles.delete(code);
      const count = Number(result.administradores || 0);
      const message = `Cargado correctamente · ${readingSummary(count)}`;
      setDocumentStatus(code, message, 'success');
      setStatus('request-status', '');
      await loadRequest();
    } catch (error) {
      if (selectedFiles.get(code) !== file) return;
      button.disabled = false;
      setDocumentStatus(code, error.message, 'error');
    }
  };

  const drawSignatureStroke = (stroke, startIndex = 0) => {
    if (!signatureContext || !stroke.length) return;
    const canvas = $('signature-canvas');
    const width = canvas.clientWidth;
    const height = canvas.clientHeight;
    const first = stroke[startIndex];
    signatureContext.beginPath();
    signatureContext.moveTo(first.x * width, first.y * height);
    if (stroke.length - startIndex === 1) {
      signatureContext.lineTo(first.x * width + .01, first.y * height + .01);
    } else {
      stroke.slice(startIndex + 1).forEach(point => {
        signatureContext.lineTo(point.x * width, point.y * height);
      });
    }
    signatureContext.stroke();
  };

  const redrawSignature = () => {
    if (!signatureContext) return;
    const canvas = $('signature-canvas');
    signatureContext.clearRect(0, 0, canvas.clientWidth, canvas.clientHeight);
    signatureStrokes.forEach(stroke => drawSignatureStroke(stroke));
  };

  const resizeSignatureCanvas = () => {
    const canvas = $('signature-canvas');
    const rect = canvas.getBoundingClientRect();
    if (!rect.width || !rect.height) return;
    const ratio = Math.max(window.devicePixelRatio || 1, 1);
    canvas.width = Math.round(rect.width * ratio);
    canvas.height = Math.round(rect.height * ratio);
    signatureContext = canvas.getContext('2d');
    signatureContext.setTransform(ratio, 0, 0, ratio, 0, 0);
    signatureContext.lineWidth = 2;
    signatureContext.lineCap = 'round';
    signatureContext.lineJoin = 'round';
    signatureContext.strokeStyle = '#17202a';
    redrawSignature();
  };

  const signaturePoint = event => {
    const rect = $('signature-canvas').getBoundingClientRect();
    return {
      x: Math.min(Math.max((event.clientX - rect.left) / rect.width, 0), 1),
      y: Math.min(Math.max((event.clientY - rect.top) / rect.height, 0), 1)
    };
  };

  const beginSignature = event => {
    if (event.pointerType === 'mouse' && event.button !== 0) return;
    event.preventDefault();
    const canvas = $('signature-canvas');
    canvas.setPointerCapture(event.pointerId);
    activeSignatureStroke = [signaturePoint(event)];
    signatureStrokes.push(activeSignatureStroke);
    drawSignatureStroke(activeSignatureStroke);
    $('signature-placeholder').hidden = true;
  };

  const continueSignature = event => {
    if (!activeSignatureStroke) return;
    event.preventDefault();
    activeSignatureStroke.push(signaturePoint(event));
    drawSignatureStroke(activeSignatureStroke, Math.max(activeSignatureStroke.length - 2, 0));
  };

  const endSignature = event => {
    if (!activeSignatureStroke) return;
    event.preventDefault();
    const canvas = $('signature-canvas');
    if (canvas.hasPointerCapture(event.pointerId)) canvas.releasePointerCapture(event.pointerId);
    activeSignatureStroke = null;
    $('clear-signature').disabled = false;
    $('signature-status').textContent = 'Firma registrada';
    $('signature-status').dataset.state = 'complete';
    refreshChecklist();
  };

  const clearSignature = () => {
    signatureStrokes.length = 0;
    activeSignatureStroke = null;
    redrawSignature();
    $('signature-placeholder').hidden = false;
    $('clear-signature').disabled = true;
    $('signature-status').textContent = 'Firma pendiente';
    delete $('signature-status').dataset.state;
    refreshChecklist();
  };

  const initializeSignature = () => {
    const canvas = $('signature-canvas');
    canvas.addEventListener('pointerdown', beginSignature);
    canvas.addEventListener('pointermove', continueSignature);
    canvas.addEventListener('pointerup', endSignature);
    canvas.addEventListener('pointercancel', endSignature);
    $('clear-signature').addEventListener('click', clearSignature);
    if ('ResizeObserver' in window) {
      new ResizeObserver(resizeSignatureCanvas).observe(canvas);
    } else {
      window.addEventListener('resize', resizeSignatureCanvas);
    }
  };

  const previewPurposes = [
    'Efectuar las gestiones pertinentes para cumplir el contrato y gestionar trámites de PQR.',
    'Realizar verificación y reporte en centrales de riesgo y usos estadísticos, tributarios, contables, financieros y legales.',
    'Publicar su imagen en medios físicos o digitales, sitios web, redes sociales y publicaciones corporativas.',
    'Personalizar productos y extender ofertas por medios electrónicos, página web, WhatsApp y redes sociales.',
    'Personalizar productos y extender ofertas mediante llamadas, correo electrónico y mensajes de texto.',
    'Efectuar encuestas de satisfacción y extender ofertas directamente o mediante mercadeo relacional.',
    'Transferir o transmitir datos para fines estadísticos, comerciales, informativos, de seguimiento y contacto.',
    'Transferir información de la actividad desarrollada para cumplir estándares de sostenibilidad e internacionales.',
    'Transferir información personal, comercial y financiera a entidades financieras y aliados estratégicos.',
    'Grabar llamadas de la relación comercial para control de calidad, análisis y mejora de procesos.'
  ];

  const fixedAuthorizationFields = previewPurposes.map((etiqueta, index) => ({
    orden: index + 1,
    codigo: `FINALIDAD_${String(index + 1).padStart(2, '0')}`,
    etiqueta,
    tipo: 'SI_NO',
    obligatorio: true,
    valor_requerido: index < 2 ? 'SI' : ''
  }));

  const previewForm = code => ({
    formulario: {
      codigo: code,
      codigo_documento: 'FT-GN-05',
      nombre: 'Autorización tratamiento de datos personales proveedores – clientes',
      descripcion: 'Seleccione SI o NO para cada finalidad indicada en el formato oficial.',
      version: 7,
      campos: fixedAuthorizationFields,
      finalidades: previewPurposes.map((label, index) => ({
        numero: index + 1, codigo: `FINALIDAD_${String(index + 1).padStart(2, '0')}`, etiqueta: label
      }))
    },
    respuestas: null
  });

  const renderAuthorization = payload => {
    const form = payload.formulario;
    const saved = payload.respuestas && payload.respuestas.respuestas ? payload.respuestas.respuestas : {};
    activeFormCode = form.codigo;
    $('authorization-title').textContent = 'AUTORIZACIÓN DE TRATAMIENTO DE DATOS PERSONALES PROVEEDORES – CLIENTES';
    $('authorization-description').textContent =
      'Seleccione Sí o No para cada finalidad. Los ítems indispensables deben permanecer en Sí.';
    $('authorization-document-code').textContent = form.codigo_documento;
    $('authorization-version').textContent = `Versión ${form.version}`;
    $('authorization-name').textContent = requestData.tercero.nombre_razon_social;
    $('authorization-identification').textContent =
      `${requestData.tercero.tipo_identificacion} ${requestData.tercero.numero_identificacion}`;
    $('open-form-pdf').disabled = true;
    setStatus('authorization-status', '');

    const container = $('authorization-fields');
    container.querySelectorAll('.purpose-row').forEach(element => element.remove());
    fixedAuthorizationFields.forEach(field => {
      const row = document.createElement('div');
      row.className = 'purpose-row';

      const number = document.createElement('span');
      number.className = 'purpose-number';
      number.textContent = String(field.orden).padStart(2, '0');

      const copy = document.createElement('div');
      copy.className = 'purpose-copy';
      const label = document.createElement('p');
      label.textContent = field.etiqueta;
      copy.append(label);
      if (field.valor_requerido === 'SI') {
        const required = document.createElement('small');
        required.className = 'purpose-required';
        required.textContent = 'Requerido en Sí';
        copy.append(required);
      }

      const switchLabel = document.createElement('label');
      switchLabel.className = 'purpose-switch';
      const noLabel = document.createElement('span');
      noLabel.textContent = 'No';
      const input = document.createElement('input');
      input.type = 'checkbox';
      input.dataset.formField = field.codigo;
      input.dataset.answerSwitch = 'true';
      input.dataset.requiredYes = field.valor_requerido === 'SI' ? 'true' : 'false';
      input.required = field.valor_requerido === 'SI';
      input.checked = String(saved[field.codigo] || '').toUpperCase() === 'SI';
      input.setAttribute('aria-label', field.etiqueta);
      const control = document.createElement('span');
      control.className = 'purpose-switch-control';
      control.setAttribute('aria-hidden', 'true');
      const yesLabel = document.createElement('span');
      yesLabel.textContent = 'Sí';
      switchLabel.append(noLabel, input, control, yesLabel);

      row.append(number, copy, switchLabel);
      container.append(row);
    });
  };

  const loadFormPdf = async formCode => {
    if (activePdfUrl) {
      URL.revokeObjectURL(activePdfUrl);
      activePdfUrl = '';
    }
    if (previewMode) return;
    const headers = new Headers({Authorization: `Bearer ${sessionToken}`});
    const response = await fetch(
      `./api/solicitudes/${encodeURIComponent(requestCode)}/formularios/${encodeURIComponent(formCode)}/plantilla`,
      {headers, credentials: 'same-origin'}
    );
    if (!response.ok) throw new Error('No fue posible cargar el PDF oficial.');
    activePdfUrl = URL.createObjectURL(await response.blob());
    $('open-form-pdf').disabled = false;
  };

  const openAuthorization = async formCode => {
    try {
      const payload = previewMode
        ? previewForm(formCode)
        : await api(`solicitudes/${encodeURIComponent(requestCode)}/formularios/${encodeURIComponent(formCode)}`);
      renderAuthorization(payload);
      $('authorization-dialog').showModal();
      loadFormPdf(formCode).catch(error => {
        setStatus('authorization-status', error.message, 'error');
      });
    } catch (error) {
      setStatus('request-status', error.message, 'error');
    }
  };

  const formAnswers = () => {
    const answers = {};
    document.querySelectorAll('[data-form-field]').forEach(control => {
      if (control.type === 'radio' && control.checked) answers[control.dataset.formField] = control.value;
      if (control.type === 'text' || control.tagName === 'SELECT') {
        answers[control.dataset.formField] = control.value.trim();
      }
      if (control.dataset.answerSwitch === 'true') {
        answers[control.dataset.formField] = control.checked ? 'SI' : 'NO';
      } else if (control.type === 'checkbox') {
        answers[control.dataset.formField] = control.checked;
      }
    });
    return answers;
  };

  const setAllPurposes = checked => {
    document.querySelectorAll('[data-answer-switch="true"]').forEach(control => {
      control.checked = checked;
    });
    setStatus('authorization-status', '');
  };

  const requestSaveConfirmation = () => {
    if (pendingItems().some(([, done]) => !done)) {
      showChecklist();
      return;
    }
    $('save-confirmation-dialog').showModal();
  };

  const submitRequest = async () => {
    if (previewMode) {
      $('save-confirmation-dialog').close();
      setStatus('request-status', 'Vista previa: la solicitud no fue guardada.', 'success');
      return;
    }
    if (!signatureStrokes.length) {
      setStatus('request-status', 'Registre la firma antes de guardar la solicitud.', 'error');
      return;
    }
    if (!$('signature-acceptance').checked) {
      setStatus('request-status', 'Confirme la declaración antes de guardar la solicitud.', 'error');
      return;
    }
    $('submit-request').disabled = true;
    $('save-confirmation-dialog').close();
    setStatus('request-status', 'Guardando y enviando el expediente…');
    try {
      await api(`solicitudes/${encodeURIComponent(requestCode)}/finalizar`, {
        method: 'POST',
        headers: {'Content-Type': 'application/json'},
        body: JSON.stringify({firma: signatureStrokes, aceptacion: $('signature-acceptance').checked})
      });
      showCompletion();
    } catch (error) {
      $('submit-request').disabled = false;
      setStatus('request-status', error.message, 'error');
      notify('No fue posible guardar', error.message);
    }
  };

  const initialize = () => {
    $('request-otp').addEventListener('click', requestOtp);
    $('resend-otp').addEventListener('click', requestOtp);
    $('otp-form').addEventListener('submit', verifyOtp);
    document.querySelectorAll('[data-file]').forEach(input => input.addEventListener('change', selectFile));
    document.querySelectorAll('[data-dropzone]').forEach(dropzone => {
      dropzone.addEventListener('dragenter', event => {
        event.preventDefault();
        dropzone.dataset.dragging = 'true';
      });
      dropzone.addEventListener('dragover', event => event.preventDefault());
      dropzone.addEventListener('dragleave', () => delete dropzone.dataset.dragging);
      dropzone.addEventListener('drop', dropFile);
    });
    document.querySelectorAll('[data-clear-file]').forEach(button => {
      button.addEventListener('click', () => setSelectedFile(button.dataset.clearFile, null));
    });
    document.querySelectorAll('[data-upload]').forEach(button => button.addEventListener('click', uploadFile));
    $('form-list').addEventListener('click', event => {
      const button = event.target.closest('[data-open-form]');
      if (button) openAuthorization(button.dataset.openForm);
    });
    $('submit-request').addEventListener('click', requestSaveConfirmation);
    $('signature-acceptance').addEventListener('change', refreshChecklist);
    $('accept-all-purposes').addEventListener('click', () => setAllPurposes(true));
    $('reject-all-purposes').addEventListener('click', () => setAllPurposes(false));
    $('cancel-save').addEventListener('click', () => $('save-confirmation-dialog').close());
    $('confirm-save').addEventListener('click', submitRequest);
    $('close-notification').addEventListener('click', () => {
      clearTimeout(notificationTimer);
      $('portal-notification').hidden = true;
    });
    $('close-authorization').addEventListener('click', () => $('authorization-dialog').close());
    $('cancel-authorization').addEventListener('click', () => $('authorization-dialog').close());
    $('open-form-pdf').addEventListener('click', () => {
      if (activePdfUrl) window.open(activePdfUrl, '_blank', 'noopener');
    });
    $('authorization-form').addEventListener('submit', async event => {
      event.preventDefault();
      const pendientes = [...document.querySelectorAll('[data-required-yes="true"]')]
        .filter(control => !control.checked);
      if (pendientes.length) {
        const message = 'Los ítems marcados como indispensables deben permanecer en Sí.';
        setStatus('authorization-status', message, 'error');
        notify('Formulario incompleto', message);
        pendientes[0].focus();
        return;
      }
      setStatus('authorization-status', '');
      if (!$('authorization-form').reportValidity()) return;
      if (previewMode) {
        $('authorization-dialog').close();
        setStatus('request-status', 'Vista previa: el formulario fue diligenciado, pero no se guardó.', 'success');
        return;
      }
      setStatus('request-status', 'Guardando formulario…');
      try {
        await api(
          `solicitudes/${encodeURIComponent(requestCode)}/formularios/${encodeURIComponent(activeFormCode)}`,
          {method: 'POST', body: JSON.stringify({respuestas: formAnswers()})}
        );
        $('authorization-dialog').close();
        setStatus('request-status', 'Formulario guardado correctamente.', 'success');
        await loadRequest();
      } catch (error) {
        setStatus('request-status', error.message, 'error');
      }
    });
    initializeSignature();

    if (previewMode) {
      document.body.classList.add('preview-mode');
      $('preview-notice').hidden = false;
      renderRequest({
        codigo_solicitud: 'SOL-2026-000000',
        vence_en: new Date(Date.now() + 7 * 24 * 60 * 60 * 1000).toISOString(),
        tercero: {
          nombre_razon_social: 'Empresa de ejemplo S.A.S.',
          tipo_identificacion: 'NIT',
          numero_identificacion: '900123456'
        },
        requisitos: [
          {codigo: 'DOC_RUT', tipo: 'DOCUMENTO', nombre: 'RUT', estado: 'COMPLETADO'},
          {
            codigo: 'DOC_CERL', tipo: 'DOCUMENTO',
            nombre: 'Certificado de existencia y representación legal', estado: 'PENDIENTE'
          },
          {
            codigo: 'FORM_HABEAS', tipo: 'FORMULARIO',
            nombre: 'Autorización de tratamiento de datos personales', estado: 'PENDIENTE'
          }
        ]
      });
      return;
    }

    if (!REQUEST_PATTERN.test(requestCode)) {
      $('request-otp').disabled = true;
      setStatus('access-status', 'El enlace no contiene una solicitud válida.', 'error');
      return;
    }
    $('request-reference').textContent = `Solicitud ${requestCode}`;
    $('header-request').textContent = requestCode;
    if (localStorage.getItem(`documentos:finalizada:${requestCode}`) === '1') {
      showCompletion();
      return;
    }
    if (sessionToken) loadRequest();
  };

  initialize();
})();


