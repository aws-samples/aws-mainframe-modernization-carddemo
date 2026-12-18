package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTransactionServiceRequest;
import com.client.core.dto.GeneratedServiceTransactionServiceResponse;
import com.client.core.service.GeneratedServiceTransactionServiceService;
import com.client.core.service.GeneratedServiceTransactionServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTransactionServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TRANSACTION-SERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_transaction_service")
@Tag(name = "GeneratedServiceTransactionServiceController", description = "REST API Controller for generated_service:TRANSACTION-SERVICE")
public class GeneratedServiceTransactionServiceController {

    private final GeneratedServiceTransactionServiceService service;

    public GeneratedServiceTransactionServiceController(GeneratedServiceTransactionServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTransactionServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetransactionservice001")
    @Operation(summary = "Execute generated_service:TRANSACTION-SERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTransactionServiceService#executeGeneratedServiceTransactionService001 (Rule BR-GENERATED_SERVICE:TRANSACTION-SERVICE-001)")
    public ResponseEntity<GeneratedServiceTransactionServiceResponse> handleGeneratedServiceTransactionService001(@Valid @RequestBody(required = false) GeneratedServiceTransactionServiceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_transaction_service/generatedservicetransactionservice001 invoked");
        GeneratedServiceTransactionServiceResponse result = service.executeGeneratedServiceTransactionService001(request);
        return ResponseEntity.ok(result);
    }
}
