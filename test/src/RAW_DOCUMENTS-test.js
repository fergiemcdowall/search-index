import test from 'tape'
import { EntryStream } from 'level-read-stream'
import { SearchIndex } from 'search-index'

const sandbox = 'test/sandbox/'
const indexName = sandbox + 'PUT_RAW_DOCUMENTS'

const carData = [
  {
    _id: 0,
    make: 'Tesla',
    manufacturer: 'Volvo',
    brand: 'Volvo'
  },
  {
    _id: 1,
    make: 'BMW',
    manufacturer: 'Volvo',
    brand: 'Volvo'
  },
  {
    _id: 2,
    make: 'Tesla',
    manufacturer: 'Tesla',
    brand: 'Volvo'
  }
]

const global = {}

test('create a search index', t => {
  t.plan(1)
  try {
    global[indexName] = new SearchIndex({ name: indexName })
    t.ok(global[indexName])
  } catch (e) {
    t.error(e)
  }
})

test('can add data', t => {
  t.plan(1)
  global[indexName].PUT(carData).then(response =>
    t.deepEquals(response, [
      { _id: 0, status: 'CREATED', operation: 'PUT' },
      { _id: 1, status: 'CREATED', operation: 'PUT' },
      { _id: 2, status: 'CREATED', operation: 'PUT' }
    ])
  )
})

test('DOC_RAWs are inserted as expected', t => {
  const indexEntries = [
    {
      key: ['DOC_RAW', 0],
      value: { _id: 0, make: 'Tesla', manufacturer: 'Volvo', brand: 'Volvo' }
    },
    {
      key: ['DOC_RAW', 1],
      value: { _id: 1, make: 'BMW', manufacturer: 'Volvo', brand: 'Volvo' }
    },
    {
      key: ['DOC_RAW', 2],
      value: { _id: 2, make: 'Tesla', manufacturer: 'Tesla', brand: 'Volvo' }
    }
  ]
  t.plan(indexEntries.length)
  new EntryStream(global[indexName].INDEX.STORE, {
    gte: ['DOC_RAW', null],
    lte: ['DOC_RAW', undefined]
  }).on('data', d => {
    t.deepEquals(d, indexEntries.shift())
  })
})

test('can add raw document', t => {
  t.plan(1)
  global[indexName]
    .PUT_RAW(
      [
        {
          text: 'this is an altered raw doc'
        }
      ],
      [1]
    )
    .then(response =>
      t.deepEquals(response, [{ _id: 1, status: 'OK', operation: '_PUT_RAW' }])
    )
})

test('Verify that PUT_RAW has updated the raw document', t => {
  const indexEntries = [
    {
      key: ['DOC_RAW', 0],
      value: { _id: 0, make: 'Tesla', manufacturer: 'Volvo', brand: 'Volvo' }
    },
    {
      key: ['DOC_RAW', 1],
      value: { text: 'this is an altered raw doc' }
    },
    {
      key: ['DOC_RAW', 2],
      value: { _id: 2, make: 'Tesla', manufacturer: 'Tesla', brand: 'Volvo' }
    }
  ]
  t.plan(indexEntries.length)
  new EntryStream(global[indexName].INDEX.STORE, {
    gte: ['DOC_RAW', null],
    lte: ['DOC_RAW', undefined]
  }).on('data', d => {
    t.deepEquals(d, indexEntries.shift())
  })
})

test('can add raw document with external API (no underscore)', t => {
  t.plan(1)
  global[indexName]
    .PUT_RAW(
      [
        {
          text: 'this is an altered raw doc for 2'
        }
      ],
      [2]
    )
    .then(response =>
      t.deepEquals(response, [{ _id: 2, status: 'OK', operation: '_PUT_RAW' }])
    )
})

test('Verify that PUT_RAW has created an appropriate index', t => {
  const indexEntries = [
    {
      key: ['DOC_RAW', 0],
      value: { _id: 0, make: 'Tesla', manufacturer: 'Volvo', brand: 'Volvo' }
    },
    {
      key: ['DOC_RAW', 1],
      value: { text: 'this is an altered raw doc' }
    },
    {
      key: ['DOC_RAW', 2],
      value: { text: 'this is an altered raw doc for 2' }
    }
  ]
  t.plan(indexEntries.length)
  new EntryStream(global[indexName].INDEX.STORE, {
    gte: ['DOC_RAW', null],
    lte: ['DOC_RAW', undefined]
  }).on('data', d => {
    t.deepEquals(d, indexEntries.shift())
  })
})

test('enumerating replaced raw documents retains their indexed IDs', async t => {
  const index = global[indexName]
  const expected = [
    { _id: 0, _doc: carData[0] },
    { _id: 1, _doc: { text: 'this is an altered raw doc' } },
    { _id: 2, _doc: { text: 'this is an altered raw doc for 2' } }
  ]
  t.deepEquals(await index.ALL_DOCUMENTS(), expected)
  t.deepEquals(await index.DOCUMENTS(), expected)
  t.deepEquals((await index.QUERY({ ALL_DOCUMENTS: -1 })).RESULT, expected)
  t.deepEquals(
    (await index.QUERY({ ALL_DOCUMENTS: -1 }, { PAGE: { SIZE: 1, NUMBER: 1 } }))
      .RESULT,
    expected.slice(1, 2)
  )

  // PUT_RAW's target ID is independent of the payload being stored.
  const raw = { _id: 'display-only', text: 'another replacement' }
  await index.PUT_RAW([raw], [1])
  expected[1] = { _id: 1, _doc: raw }
  t.deepEquals(await index.ALL_DOCUMENTS(), expected)
  t.deepEquals((await index.QUERY({ ALL_DOCUMENTS: -1 })).RESULT, expected)
  t.end()
})
