import * as React from 'react';
import { useEffect, useState } from 'react';
import { Alert, Button, Card, Spinner, Table } from 'react-bootstrap';
import { SharedWorkerChannelPromise as PDRHandler, PendingTransactionSummary } from 'perspectives-proxy';

const PendingTransactions: React.FC = () => {
  const [records, setRecords] = useState<PendingTransactionSummary[]>([]);
  const [loading, setLoading] = useState(true);
  const [error, setError] = useState<string>();

  const refresh = async () => {
    try {
      const proxy = await PDRHandler;
      setRecords(await proxy.getPendingTransactions());
      setError(undefined);
    } catch (err) {
      setError(err instanceof Error ? err.message : String(err));
    } finally {
      setLoading(false);
    }
  };

  useEffect(() => {
    void refresh();
    const interval = window.setInterval(() => void refresh(), 10000);
    return () => window.clearInterval(interval);
  }, []);

  const retry = async (id: string) => {
    const proxy = await PDRHandler;
    await proxy.retryPendingTransaction(id);
    await refresh();
  };

  const discard = async (id: string) => {
    if (!window.confirm('Discard this pending transaction and accept the loss of its changes?')) {
      return;
    }
    const proxy = await PDRHandler;
    await proxy.discardPendingTransaction(id);
    await refresh();
  };

  if (loading) {
    return <Spinner animation="border" role="status" aria-label="Loading pending transactions" />;
  }

  return (
    <Card className="mb-4">
      <Card.Header>Pending synchronizations</Card.Header>
      <Card.Body>
        {error && <Alert variant="danger">{error}</Alert>}
        {records.length === 0 ? (
          <Alert variant="success">No pending synchronizations.</Alert>
        ) : (
          <Table responsive>
            <thead>
              <tr>
                <th>Status</th>
                <th>Author</th>
                <th>Missing data</th>
                <th>Attempts</th>
                <th>Last error</th>
                <th>Actions</th>
              </tr>
            </thead>
            <tbody>
              {records.map(record => (
                <tr key={record.id}>
                  <td>
                    {record.status}
                    {record.escalated && <Alert variant="warning" className="mt-2 mb-0 py-1">Needs attention</Alert>}
                  </td>
                  <td>{record.author}</td>
                  <td>
                    {record.resourceKeys.length
                      ? record.resourceKeys.join(', ')
                      : record.missingDeltas.map(delta =>
                          `${delta.resourceKey} (version ${delta.expectedVersion})`
                        ).join(', ')}
                  </td>
                  <td>{record.attempts}{record.historyRequests ? `; ${record.historyRequests} history requests` : ''}</td>
                  <td>{record.lastError ?? '-'}</td>
                  <td>
                    <div className="d-flex gap-2">
                      <Button size="sm" onClick={() => void retry(record.id)}>Retry</Button>
                      <Button size="sm" variant="outline-danger" onClick={() => void discard(record.id)}>Discard</Button>
                    </div>
                  </td>
                </tr>
              ))}
            </tbody>
          </Table>
        )}
      </Card.Body>
    </Card>
  );
};

export default PendingTransactions;
