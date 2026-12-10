const assert = require('node:assert/strict');
const { test } = require('node:test');
const { messageIdFor } = require('../dist/message-id.js');

test('message identity is a stable SHA-256 of exact broker body bytes', () => {
  const rawMessage = '{"encryptedDeltas":"opaque"}';

  assert.equal(
    messageIdFor(rawMessage),
    '2b26adc204b2a82e883d5d20a6b162a16e09fe6d1c8ccbe933585175fa0bd826',
  );
  assert.equal(messageIdFor(rawMessage), messageIdFor(rawMessage));
  assert.notEqual(messageIdFor(rawMessage), messageIdFor(`${rawMessage} `));
});
