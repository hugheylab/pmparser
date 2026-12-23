foreach::registerDoSEQ()

refDir = 'pubmed_sample'
subDir = 'updatefiles'
fileBase = gsub(
  '\\.xml\\.gz$', '', dir(file.path(refDir, subDir), '\\.xml\\.gz$'))[1L]

parsedExp = readRDS(file.path(refDir, glue('{fileBase}.rds')))
xmlPath = file.path(refDir, subDir, glue('{fileBase}.xml.gz'))
rawXml = xml2::read_xml(xmlPath)

pmidStatus = parsePmidStatus(rawXml, 'sorry for the convenience')
pmXml = pmidStatus[[1L]]
dPmid = pmidStatus[[2L]][status != 'Deleted', !'status']

test_that('parsePmidStatus', {
  expect_equal(pmidStatus[[2L]], parsedExp$pmid_status)
})

test_that('parseArticleId', {
  parsedObs = parseArticleId(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$article_id)
})

test_that('parseArticle', {
  parsedObs = parseArticle(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$article)
})

test_that('parsePubHistory', {
  parsedObs = parsePubHistory(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$pub_history)
})

test_that('parseJournal', {
  parsedObs = parseJournal(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$journal)
})

test_that('parsePubType', {
  parsedObs = parsePubType(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$pub_type)
})

test_that('parseMesh', {
  parsedObs = parseMesh(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$mesh)
})

test_that('parseKeyword', {
  parsedObs = parseKeyword(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$keyword)
})

test_that('parseGrant', {
  parsedObs = parseGrant(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$grant)
})

test_that('parseChemical', {
  parsedObs = parseChemical(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$chemical)
})

test_that('parseDataBank', {
  parsedObs = parseDataBank(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$data_bank)
})

test_that('parseComment', {
  parsedObs = parseComment(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$comment)
})

test_that('parseAbstract', {
  parsedObs = parseAbstract(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$abstract)
})

test_that('parseAuthor', {
  parsedObs = parseAuthor(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$author)
})

test_that('parseInvestigator', {
  parsedObs = parseInvestigator(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$investigator)
})

test_that('parseOther', {
  parsedObs = parseOther(pmXml, dPmid)
  expect_equal(parsedObs, parsedExp$other)
})

test_that('parseInvestigator handles multiple InvestigatorList elements', {
  xmlStr = paste0(
    '<PubmedArticleSet>',
    '<PubmedArticle><MedlineCitation Status="MEDLINE">',
    '<PMID Version="1">1001</PMID>',
    '<Article><Journal><Title>J1</Title></Journal>',
    '<ArticleTitle>T1</ArticleTitle></Article>',
    '<InvestigatorList>',
    '<Investigator ValidYN="Y"><LastName>A1</LastName>',
    '<ForeName>F1</ForeName><Initials>F</Initials>',
    '<Identifier Source="ORCID">0000-0001</Identifier>',
    '<AffiliationInfo><Affiliation>Aff1</Affiliation>',
    '<Identifier Source="ROR">ror1</Identifier></AffiliationInfo>',
    '</Investigator></InvestigatorList>',
    '<InvestigatorList>',
    '<Investigator ValidYN="Y"><LastName>A2</LastName>',
    '<ForeName>F2</ForeName><Initials>F</Initials>',
    '<AffiliationInfo><Affiliation>Aff2</Affiliation></AffiliationInfo>',
    '</Investigator>',
    '<Investigator ValidYN="N"><LastName>A3</LastName>',
    '<ForeName>F3</ForeName><Initials>F</Initials>',
    '<Identifier Source="ORCID">0000-0003</Identifier>',
    '</Investigator></InvestigatorList>',
    '</MedlineCitation></PubmedArticle>',
    '<PubmedArticle><MedlineCitation Status="MEDLINE">',
    '<PMID Version="1">1002</PMID>',
    '<Article><Journal><Title>J2</Title></Journal>',
    '<ArticleTitle>T2</ArticleTitle></Article>',
    '<InvestigatorList>',
    '<Investigator ValidYN="Y"><LastName>B1</LastName>',
    '<ForeName>G1</ForeName><Initials>G</Initials>',
    '<AffiliationInfo><Affiliation>AffB</Affiliation></AffiliationInfo>',
    '</Investigator></InvestigatorList>',
    '</MedlineCitation></PubmedArticle>',
    '</PubmedArticleSet>')

  rawMulti = xml2::read_xml(xmlStr)
  pmidStatusMulti = parsePmidStatus(rawMulti, 'multi_inv.xml')
  pmXmlMulti = pmidStatusMulti[[1L]]
  dPmidMulti = pmidStatusMulti[[2L]][status != 'Deleted', !'status']

  obs = parseInvestigator(pmXmlMulti, dPmidMulti)
  expect_equal(obs$investigator$pmid, c(1001L, 1001L, 1001L, 1002L))
  expect_equal(obs$investigator$investigator_pos, c(1L, 2L, 3L, 1L))
  expect_equal(obs$investigator$last_name, c('A1', 'A2', 'A3', 'B1'))
  expect_equal(obs$investigator_affiliation$pmid, c(1001L, 1001L, 1002L))
  expect_equal(obs$investigator_affiliation$investigator_pos, c(1L, 2L, 1L))
  expect_equal(
    obs$investigator_affiliation$affiliation, c('Aff1', 'Aff2', 'AffB'))
  expect_equal(obs$investigator_identifier$pmid, c(1001L, 1001L))
  expect_equal(obs$investigator_identifier$investigator_pos, c(1L, 3L))
  expect_equal(
    obs$investigator_identifier$identifier, c('0000-0001', '0000-0003'))
  expect_equal(obs$investigator_affiliation_identifier$pmid, 1001L)
  expect_equal(obs$investigator_affiliation_identifier$investigator_pos, 1L)
  expect_equal(obs$investigator_affiliation_identifier$identifier, 'ror1')
})
